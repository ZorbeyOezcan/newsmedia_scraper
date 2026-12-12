# Tests for the cleaning stage: exclusion rules as labels (every hit; the thesis rule bugs fixed
# 2026-12-11, CLEAN-3 / Q-35) and duplicate-text labels, on the TEST database.

test_that("exclusion rules keep every hit; path fragments are literal path segments (Q-35 fixed)", {
  rules <- list(http_410 = TRUE,
                exact_urls = c("https://www.zeit.de/x/"),
                path_rules = list(list(domain = "bnn.de", paths = list("thema/", "ort")),
                                  list(domain = "businessinsider.de", applied = FALSE, paths = list("themen/")),
                                  list(domain = "zeit.de", paths = list("https://www.zeit.de/video/"))),
                special_rules = list(list(key = "tag24_two_path_segments", domains = list("tag24.de"), pattern = "^https?://[^/]+(/[^/]*){2}$"),
                                     list(key = "one_path_segment", domains = list("newsflash24.de", "rtl.de"),
                                          pattern = "^https?://(?:www\\.)?(newsflash24\\.de|rtl\\.de)/[^/]+/?$")))
  links <- data.frame(link_id = 1:10, domain = c("bnn.de", "bnn.de", "businessinsider.de", "zeit.de", "zeit.de", "tag24.de", "tag24.de", "rtl.de", "zeit.de", "bnn.de"),
                      url = c("https://bnn.de/sport/x", "https://www.bnn.de/thema/ort-y", "https://www.businessinsider.de/themen/a",
                              "https://www.zeit.de/x", "https://www.zeit.de/video/clip", "https://www.tag24.de/nachrichten/a",
                              "https://www.tag24.de/a/b/c", "https://www.rtl.de/serien", "https://www.zeit.de/politik/z",
                              "https://bnn.de/ort/karlsruhe"))
  h <- exclusion_rule_hits(links, rules, gone410 = 9)
  key <- paste(h$link_id, h$rule_kind, h$rule_key)
  expect_false(any(h$link_id == 1))                                         # "ort" inside "sport": the thesis bug is fixed
  expect_true("2 path_rule bnn.de: thema/" %in% key)
  expect_false("2 path_rule bnn.de: ort" %in% key)                          # "ort-y" is not the segment "ort"
  expect_true("10 path_rule bnn.de: ort" %in% key)
  old <- exclusion_rule_hits(links, rules, gone410 = 9, thesis_paths = TRUE)                # the thesis matcher, for lifting
  expect_true(all(c(1, 2) %in% old$link_id[old$rule_kind == "path_rule" & old$rule_key == "bnn.de: ort"]))
  expect_false(any(h$link_id == 3))                                         # never-applied vector stays unapplied
  expect_true("4 exact_url https://www.zeit.de/x" %in% key)                # trailing slash normalised
  expect_true("5 path_rule zeit.de: video/" %in% key)                       # full URL reduced to its path
  expect_true("6 special_rule tag24_two_path_segments" %in% key)
  expect_false(any(h$link_id == 7))
  expect_true("8 special_rule one_path_segment" %in% key)
  expect_true("9 http_410 http_410" %in% key)
})

test_that("the exported rule file has the thesis rules", {
  r <- exclusion_load_rules()
  expect_equal(length(r$path_rules), 50)
  expect_equal(sum(vapply(r$path_rules, function(x) identical(x$applied, FALSE), TRUE)), 0)   # businessinsider applied (Q-35)
  expect_false(any(grepl("hambrug", unlist(lapply(r$path_rules, `[[`, "paths")))))              # the mopo typo is fixed
  expect_equal(length(r$exact_urls), 1566)
  expect_equal(length(r$special_rules), 6)
})

test_that("a cleaning run labels links and duplicate texts, keeps everything, and is idempotent", {
  skip_if_no_test_db()
  test_db_fresh()
  con <- db_connect("writer", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  base <- fixture_base_synced(con)
  rules <- exclusion_load_rules()
  sp <- Filter(function(x) x$domain == "spiegel.de", rules$path_rules)[[1]]
  frag <- sub("^/", "", sub("^https?://[^/]+/", "", sp$paths[[1]]))
  excluded_url <- paste0("https://www.spiegel.de/", frag)            # a full article path hits exactly that article (Q-35)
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

test_that("labels the fixed rules no longer give are lifted, thesis labels the old rules cannot explain stay (Q-35)", {
  skip_if_no_test_db()
  test_db_fresh()
  con <- db_connect("writer", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  base <- fixture_base_synced(con)
  bnn <- test_query(con, "SELECT outlet_id FROM config.outlets WHERE domain = 'bnn.de'")$outlet_id
  mk <- function(u) test_query(con, "INSERT INTO links.links (url, outlet_id, first_seen_run_id, first_seen_at, last_seen_run_id, last_seen_at)
                                     VALUES ($1, $2, $3, now(), $3, now()) RETURNING link_id", u, bnn, base$links_run)$link_id
  sport <- mk("https://bnn.de/sport/ksc/spielbericht")          # hit by the thesis "ort", not by the fixed rule
  ort <- mk("https://bnn.de/ort/karlsruhe")                     # hit by both
  odd <- mk("https://bnn.de/lokales/irgendwas")                 # excluded by the thesis for a reason the rules do not show
  owner <- db_connect("owner", "test"); on.exit(DBI::dbDisconnect(owner), add = TRUE)
  for (l in c(sport, ort, odd)) test_exec(owner, "
    INSERT INTO cleaning.exclusion_labels (link_id, rule_kind, rule_key, run_id, labeled_at, legacy_source_file, legacy_reason)
    VALUES ($1, 'path_rule', 'legacy:path_rule', $2, now() - interval '1 day', 'input', 'path_rule')", l, base$links_run)
  plan <- clean_run(con, dry_run = TRUE)
  expect_equal(plan$links_restored, 1)                          # the sport article comes back
  expect_equal(names(plan$restored_by_outlet), "bnn.de")
  res <- clean_run(con, started_by = "test")
  expect_equal(res$status, "done")
  lab <- test_query(con, "SELECT link_id, rule_key, lifted_at IS NOT NULL AS lifted, lift_reason FROM cleaning.exclusion_labels
                          WHERE link_id IN ($1, $2, $3) AND legacy_source_file IS NOT NULL ORDER BY link_id", sport, ort, odd)
  expect_equal(lab$lifted, c(TRUE, FALSE, FALSE))
  expect_match(lab$lift_reason[1], "no longer hit")
  expect_equal(test_query(con, "SELECT count(*) AS n FROM cleaning.exclusion_labels WHERE link_id = $1 AND lifted_at IS NULL", sport)$n, 0)
  expect_equal(clean_run(con, dry_run = TRUE)$labels_lifted, 0)                                 # idempotent
  expect_equal(nrow(test_query(con, "SELECT * FROM dashboard.integrity_checks WHERE severity = 'error'")), 0)
})
