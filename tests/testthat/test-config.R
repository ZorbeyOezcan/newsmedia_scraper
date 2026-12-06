# Tests for the outlet registry: config/outlets.yaml, config/sitemaps.yaml and
# the sync into config.* (core/config.R). Database part: TEST database only.

source(here::here("core", "config.R"))

test_that("config/outlets.yaml is valid and follows the Phase 1 facts", {
  skip_if_not(file.exists(here::here("config", "outlets.yaml")), "no config/outlets.yaml")
  o <- config_read_outlets()
  expect_false(anyDuplicated(o$domain) > 0)
  expect_true(all(o$available_for_scraping[o$status == "active"]))
  expect_true(all(!is.na(o$unavailable_reason[!o$available_for_scraping])))
  expect_equal(sum(o$in_thesis), 45)
  expect_true(all(o$status[o$in_thesis] == "active"))
  # the 17 outlets the Phase 1 code excluded as dynamic websites
  dynamic <- c("dnn.de", "express.de", "focus.de", "haz.de", "ksta.de", "lvz.de", "maz-online.de",
               "ostsee-zeitung.de", "rbb24.de", "rnd.de", "ruhrnachrichten.de", "saechsische.de",
               "deutschlandfunk.de", "deutschlandfunkkultur.de", "kabeleins.de", "prosieben.de", "vox.de")
  expect_setequal(o$domain[o$unavailable_category %in% "dynamic_website"], dynamic)
  expect_true(all(o$status[o$domain %in% dynamic] == "excluded"))
  s <- config_read_sitemaps(o)
  expect_false(anyDuplicated(s$url) > 0)
  expect_true(all(s$domain[s$status == "active"] %in% o$domain[o$available_for_scraping]))
})

test_that("the validator rejects inconsistent outlets with a readable message", {
  bad <- data.frame(domain = "example.de", status = "active", status_reason = NA, scrape_links = TRUE,
                    scrape_articles = TRUE, available_for_scraping = FALSE, unavailable_category = "not_checked",
                    unavailable_reason = "test", parser_choice = "none", paperboy_file = NA, thesis_rule = NA,
                    political_spectrum = NA, quality = NA, stringsAsFactors = FALSE)
  expect_error(config_validate_outlets(bad), "active but not available")
  expect_error(config_validate_outlets(bad), "active without a parser")
})

test_that("syncing config/ into the database is complete and idempotent", {
  skip_if_no_test_db()
  skip_if_not(file.exists(here::here("config", "outlets.yaml")), "no config/outlets.yaml")
  test_db_fresh()
  con <- db_connect("writer", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  o <- config_read_outlets()
  first <- config_sync(con)
  expect_equal(first$totals$outlets, nrow(o))
  expect_equal(first$totals$sitemaps, nrow(config_read_sitemaps(o)))
  expect_equal(first$totals$parsers, nrow(config_read_parsers(o)))
  second <- config_sync(con)
  expect_equal(unlist(second[c("outlets", "sitemaps", "parsers")]), c(outlets = 0, sitemaps = 0, parsers = 0))

  # An outlet missing from the YAML is refused, never deleted.
  expect_error(config_sync(con, outlets = o[-1, ], sitemaps = config_read_sitemaps(o[-1, ])[0, ],
                           parsers = config_read_parsers(o[-1, ])), "never remove an entry")

  # The database repeats the key rules.
  expect_error(test_exec(con, "UPDATE config.outlets SET status = 'active', status_reason = NULL,
                                  scrape_links = true, scrape_articles = true WHERE domain = 'focus.de'"),
               "outlets_active_needs_available")
  expect_error(test_exec(con, "UPDATE config.outlets SET available_for_scraping = true WHERE domain = 'focus.de'"),
               "outlets_availability_consistent")
  expect_error(test_exec(con, "DELETE FROM config.outlets WHERE domain = 'focus.de'"), "permission denied")
  expect_equal(nrow(test_query(con, "SELECT * FROM dashboard.integrity_checks")), 0)
})
