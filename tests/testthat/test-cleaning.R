# Tests for the cleaning stage: exclusion rules as labels (every hit, bugs of the
# thesis rules kept until CLEAN-3) and duplicate-text labels, on the TEST database.

test_that("exclusion rules match like old 12_data_cleaner.R and keep every hit", {
  rules <- list(http_410 = TRUE,
                exact_urls = c("https://www.zeit.de/x/"),
                path_rules = list(list(domain = "bnn.de", paths = list("thema/", "ort")),
                                  list(domain = "businessinsider.de", applied = FALSE, paths = list("themen/")),
                                  list(domain = "zeit.de", paths = list("https://www.zeit.de/video/"))),
                special_rules = list(list(key = "tag24_two_path_segments", domains = list("tag24.de"), pattern = "^https?://[^/]+(/[^/]*){2}$"),
                                     list(key = "one_path_segment", domains = list("newsflash24.de", "rtl.de"),
                                          pattern = "^https?://(?:www\\.)?(newsflash24\\.de|rtl\\.de)/[^/]+/?$")))
  links <- data.frame(link_id = 1:9, domain = c("bnn.de", "bnn.de", "businessinsider.de", "zeit.de", "zeit.de", "tag24.de", "tag24.de", "rtl.de", "zeit.de"),
                      url = c("https://bnn.de/sport/x", "https://www.bnn.de/thema/ort-y", "https://www.businessinsider.de/themen/a",
                              "https://www.zeit.de/x", "https://www.zeit.de/video/clip", "https://www.tag24.de/nachrichten/a",
                              "https://www.tag24.de/a/b/c", "https://www.rtl.de/serien", "https://www.zeit.de/politik/z"))
  h <- clean_rule_hits(links, rules, gone410 = 9)
  key <- paste(h$link_id, h$rule_kind, h$rule_key)
  expect_true("1 path_rule bnn.de: ort" %in% key)                          # "ort" inside "sport": thesis bug kept
  expect_true(all(c("2 path_rule bnn.de: thema/", "2 path_rule bnn.de: ort") %in% key))   # every hit, not only the first
  expect_false(any(h$link_id == 3))                                         # never-applied vector stays unapplied
  expect_true("4 exact_url https://www.zeit.de/x" %in% key)                # trailing slash normalised
  expect_true("5 path_rule zeit.de: video/" %in% key)                       # full URL reduced to its path
  expect_true("6 special_rule tag24_two_path_segments" %in% key)
  expect_false(any(h$link_id == 7))
  expect_true("8 special_rule one_path_segment" %in% key)
  expect_true("9 http_410 http_410" %in% key)
})

test_that("the exported rule file has the thesis rules", {
  r <- clean_load_rules()
  expect_equal(length(r$path_rules), 50)
  expect_equal(sum(vapply(r$path_rules, function(x) identical(x$applied, FALSE), TRUE)), 1)
  expect_equal(length(r$exact_urls), 1566)
  expect_equal(length(r$special_rules), 6)
})

test_that("a cleaning run labels links and duplicate texts, keeps everything, and is idempotent", {
  skip_if_no_test_db()
  test_db_fresh()
  con <- db_connect("writer", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  base <- fixture_base_synced(con)
  rules <- clean_load_rules()
  sp <- Filter(function(x) x$domain == "spiegel.de", rules$path_rules)[[1]]
  frag <- sub("^/", "", sub("^https?://[^/]+/", "", sp$paths[[1]]))
  excluded_url <- paste0("https://www.spiegel.de/", gsub("[^a-z0-9/-]", "", frag), "-test-artikel")
  l_excl <- fixture_link(con, base, excluded_url)
  l2 <- fixture_link(con, base, "https://www.spiegel.de/politik/zwei")
  l3 <- fixture_link(con, base, "https://www.spiegel.de/politik/drei")
  a1 <- fixture_scrape_article(con, base, l_excl, 1, text = "Derselbe Text.")$article
  a2 <- fixture_scrape_article(con, base, l2, 2, text = "Derselbe Text.")$article
  a3 <- fixture_scrape_article(con, base, l3, 3, text = "Derselbe Text.")$article
  rtl <- test_query(con, "SELECT outlet_id FROM config.outlets WHERE domain = 'rtl.de'")$outlet_id
  l_rtl <- test_query(con, "INSERT INTO links.links (url, outlet_id, first_seen_run_id, first_seen_at, last_seen_run_id, last_seen_at)
                            VALUES ('https://www.rtl.de/serien', $1, $2, now(), $2, now()) RETURNING link_id", rtl, base$links_run)$link_id

  plan <- clean_run(con, dry_run = TRUE)
  expect_gte(plan$links_newly_excluded, 2)
  expect_equal(nrow(test_query(con, "SELECT * FROM cleaning.exclusion_labels")), 0)     # a dry run writes nothing

  res <- clean_run(con, started_by = "test")
  expect_equal(res$status, "done")
  lab <- test_query(con, "SELECT link_id, rule_kind, rule_key, rule_version_id IS NOT NULL AS versioned FROM cleaning.exclusion_labels")
  expect_true(l_excl %in% lab$link_id); expect_true(l_rtl %in% lab$link_id)
  expect_false(any(c(l2, l3) %in% lab$link_id))
  expect_true(all(lab$versioned))
  dup <- test_query(con, "SELECT article_id, related_article_id FROM cleaning.article_labels ORDER BY article_id")
  expect_equal(dup$article_id, c(a1, a3)); expect_equal(dup$related_article_id, c(a2, a2))   # the original is not excluded
  corpus <- test_query(con, "SELECT article_id, is_duplicate_text FROM cleaning.corpus ORDER BY article_id")
  expect_equal(corpus$article_id, c(a2, a3)); expect_equal(corpus$is_duplicate_text, c(FALSE, TRUE))
  expect_equal(test_query(con, "SELECT count(*) AS n FROM links.links")$n, 4)              # nothing deleted

  again <- clean_run(con, started_by = "test")
  expect_equal(again$summary$new_labels, 0); expect_equal(again$summary$duplicate_labels_written, 0)
  expect_equal(nrow(test_query(con, "SELECT * FROM dashboard.integrity_checks WHERE severity = 'error'")), 0)
})
