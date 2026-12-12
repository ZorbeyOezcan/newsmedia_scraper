# Tests for outlet-specific date formats in sitemap URLs (LINKS-15, pipeline/1_links/url_dates.R):
# watson.de's ISO-week sitemap files. Pure functions; no database.

test_that("ISO weeks map to Monday..Sunday and impossible weeks give NA", {
  expect_equal(links_iso_week_range(2025, 3), as.Date(c("2025-01-13", "2025-01-19")))
  expect_equal(links_iso_week_range(2025, 1), as.Date(c("2024-12-30", "2025-01-05")))   # week 1 starts in the old year
  expect_equal(links_iso_week_range(2020, 53), as.Date(c("2020-12-28", "2021-01-03")))  # 2020 has 53 weeks
  expect_equal(links_iso_week_range(2026, 50), as.Date(c("2026-12-07", "2026-12-13")))
  expect_true(all(is.na(links_iso_week_range(2025, 53))))                                # 2025 has 52 weeks
  expect_true(all(is.na(links_iso_week_range(2025, 0))))
})

test_that("the rule file is read and checked", {
  rules <- links_url_date_rules()
  expect_true("watson.de" %in% names(rules))
  expect_equal(rules[["watson.de"]][[1]]$unit, "iso_week")
  bad <- tempfile(fileext = ".yaml")
  writeLines(c("outlets:", "  a.de:", "    - pattern: 'x(\\d{4})(\\d{2})'", "      unit: fortnight"), bad)
  expect_error(links_url_date_rules(bad), "unit")
  writeLines(c("outlets:", "  a.de:", "    - pattern: 'x(\\d{4})'", "      unit: iso_week"), bad)
  expect_error(links_url_date_rules(bad), "two capture groups")
})

test_that("watson.de week files are dated by week; other outlets and other URLs keep the general check", {
  pats <- links_url_date_patterns()
  pats$outlet_rules <- links_url_date_rules()
  thesis <- as.Date(c("2025-01-01", "2025-02-23"))
  chk <- function(url, domain = "watson.de", w = thesis) links_date_check_url_outlet(url, domain, w[1], w[2], pats)

  wk3 <- chk("https://www.watson.de/sitemap.xml?date=202503")                 # 13-19 Jan 2025
  expect_equal(wk3$reason, "in_range")
  expect_equal(c(wk3$start_date, wk3$end_date), as.Date(c("2025-01-13", "2025-01-19")))
  expect_equal(wk3$matched_pattern, "outlet_iso_week")
  # before the fix: read as March 2025, so skipped for the thesis window without being fetched
  expect_equal(links_date_check_url("https://www.watson.de/sitemap.xml?date=202503", thesis[1], thesis[2], pats)$reason,
               "out_of_range")
  expect_equal(chk("https://www.watson.de/sitemap.xml?date=202509")$reason, "out_of_range")   # 24 Feb - 2 Mar 2025
  expect_equal(chk("https://www.watson.de/sitemap.xml?date=202509", w = as.Date(c("2025-03-01", "2025-12-31")))$reason,
               "in_range")                                                               # overlaps the window by 2 days
  expect_equal(chk("https://www.watson.de/sitemap.xml?date=202650")$reason, "out_of_range")   # week 50 of 2026: dated now
  expect_equal(chk("https://www.watson.de/sitemap.xml?date=202553")$reason, "no_date")        # no such week: fetched
  expect_equal(chk("https://www.watson.de/sitemap.xml")$reason, "no_date")                    # no rule matches: general
  expect_equal(chk("https://www.watson.de/sitemap-2024-05.xml")$reason, "out_of_range")       # general patterns still apply
  other <- chk("https://www.example.de/sitemap.xml?date=202503", domain = "example.de")       # another outlet: unchanged
  expect_equal(c(other$start_date, other$end_date), as.Date(c("2025-03-01", "2025-03-31")))
  expect_equal(chk("https://www.watson.de/sitemap.xml?date=202503", domain = NA)$start_date, as.Date("2025-03-01"))
  # without attached rules (the default patterns) nothing changes
  expect_equal(links_date_check_url_outlet("https://www.watson.de/sitemap.xml?date=202503", "watson.de", thesis[1], thesis[2])$start_date,
               as.Date("2025-03-01"))
})

test_that("the sort of a sitemapindex and the input exclusions use the outlet's rules", {
  pats <- links_url_date_patterns()
  pats$outlet_rules <- links_url_date_rules()
  sm <- data.frame(sitemap_id = 1, outlet_id = 1, domain = "watson.de", url = "https://watson.de/sitemap.xml", stringsAsFactors = FALSE)
  st <- links_crawl_state(sm)
  kids <- sprintf("https://www.watson.de/sitemap.xml?date=2025%02d", 1:12)
  tab <- links_sort_children(st, 1L, kids, "image|video", as.Date("2025-01-01"), as.Date("2025-02-23"), pats)
  # weeks 1-8 overlap 1 Jan - 23 Feb; weeks 9-12 lie after it
  expect_equal(tab$excluded, c(rep("no", 8), rep("by_date", 4)))
  expect_equal(tab$url_date_from[3], as.Date("2025-01-13"))
  expect_equal(st$nodes$processing_status[st$nodes$url == kids[12]], "excluded_by_date")

  top <- data.frame(domain = c("watson.de", "example.de"),
                    url = c("https://www.watson.de/sitemap.xml?date=202503", "https://www.example.de/sitemap.xml?date=202503"),
                    stringsAsFactors = FALSE)
  ex <- links_input_exclusions(top, "image|video", as.Date("2025-01-01"), as.Date("2025-02-23"), pats)
  expect_equal(ex$excluded, c(NA, "input_url_date"))             # watson: week 3 in the window; example.de: March
})
