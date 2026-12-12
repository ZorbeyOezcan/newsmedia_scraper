# Tests for the translated paywall learner (ART-10, pipeline/2_articles/paywall_learn.R): markers of a
# page, markers only on paywalled pages, the proposal per outlet, the check against the samples, and a
# whole learning run against a local test server (TEST database). No news site is contacted.

pw_page <- function(id) paste0(
  '<html><head><meta name="paywall-type" content="premium"><title>p', id, '</title></head><body><div class="article">',
  '<div class="paywall-box offer">Jetzt Abo</div><span id="plus-badge"></span><section data-access="restricted"></section>',
  '<a class="jetzt anmelden" href="/freischalten">x</a><script>window.paywall = true;</script><p>Text ', id, '</p></div></body></html>')
free_page <- function(id) paste0(
  '<html><head><meta name="x" content="free"><title>f', id, '</title></head><body><div class="article"><p class="text">Hallo ', id,
  '</p><section data-access="open"></section></div></body></html>')

test_that("the sample list and the learning settings in config/rules/ can be read", {
  s <- articles_paywall_samples()
  expect_true(all(s$outlets$domain %in% config_read_outlets()$domain))
  expect_false(any(s$outlets$no_paywall & s$outlets$manual))
  expect_true(all(s$pages$label %in% c("paywalled", "free")))
  expect_true(all(grepl("^https?://", s$pages$url)))
  cfg <- articles_paywall_learning_config()
  expect_equal(length(cfg$keywords), 78L)                                   # the thesis list, unchanged
  expect_equal(cfg$keywords[1:3], c("paywall", "bezahlschranke", "bezahlartikel"))
})

test_that("the markers of a page follow the thesis learner (keyword order, selectors, scripts, meta tags)", {
  cfg <- articles_paywall_learning_config()
  m <- articles_paywall_markers(pw_page(1), cfg)
  expect_setequal(m$css_selectors, c('meta[name*="paywall"]', "div.paywall-box", "span#plus-badge",
                                     'section[data-access*="access"]', 'a[href*="freischalten"]'))
  # a[...]: "jetzt anmelden" matched the class value first but gave no single class, so a later keyword decided
  expect_equal(m$script_blocks, "window\\.paywall\\s*=")
  expect_equal(m$meta_tags, 'meta[name="paywall-type"]')
  expect_equal(articles_paywall_markers("", cfg), list())
  f <- articles_paywall_markers(free_page(1), cfg)
  expect_equal(f$css_selectors, 'section[data-access*="access"]')
  expect_null(f$meta_tags)
})

test_that("an outlet's rule keeps the markers of paywalled pages that no free page has", {
  cfg <- articles_paywall_learning_config()
  l <- articles_paywall_learn_outlet(c(pw_page(1), pw_page(2)), c(free_page(1), free_page(2)), cfg)
  expect_false('section[data-access*="access"]' %in% l$markers$css_selectors)       # also on the free pages
  expect_true("div.paywall-box" %in% l$markers$css_selectors)
  expect_equal(c(l$n_paywalled, l$n_free), c(2L, 2L))
})

test_that("the proposal: learned, no paywall, left alone, no pages; checked against the samples and the current rules", {
  cfg <- articles_paywall_learning_config()
  samples <- list(
    outlets = data.frame(domain = c("spiegel.de", "taz.de", "bild.de", "zeit.de"), no_paywall = c(FALSE, TRUE, FALSE, FALSE),
                         manual = c(FALSE, FALSE, TRUE, FALSE)),
    pages = data.frame(domain = c("spiegel.de", "spiegel.de", "bild.de", "zeit.de"), label = c("paywalled", "free", "paywalled", "paywalled"),
                       url = paste0("https://x/", 1:4)))
  pages <- data.frame(domain = c("spiegel.de", "spiegel.de", "bild.de"), label = c("paywalled", "free", "paywalled"),
                      url = paste0("https://x/", 1:3), html = c(pw_page(1), free_page(1), pw_page(3)))
  p <- articles_paywall_propose(pages, samples, cfg)
  expect_equal(p$overview$decision, c("learned", "no_paywall", "manual", "no_pages"))
  expect_true(p$rules[["spiegel.de"]]$has_paywall)
  expect_false(p$rules[["taz.de"]]$has_paywall)
  expect_null(p$rules[["bild.de"]]); expect_null(p$rules[["zeit.de"]])
  ck <- articles_paywall_sample_check(p$rules[["spiegel.de"]], pages[pages$domain == "spiegel.de", ])
  expect_equal(unlist(ck), c(paywalled_flagged = 1, paywalled = 1, free_flagged = 0, free = 1))
  current <- list(list(domain = "spiegel.de", has_paywall = TRUE, markers = list(css_selectors = list("div.nothing-here"))),
                  list(domain = "taz.de", has_paywall = FALSE))
  cmp <- articles_paywall_compare(p, current, pages)
  expect_equal(cmp$state, c("changed", "same", "no proposal", "no proposal"))
  sp <- cmp[cmp$domain == "spiegel.de", ]
  expect_equal(c(sp$now_flags_paywalled, sp$proposed_flags_paywalled, sp$proposed_flags_free), c(0, 1, 0))   # the old marker is gone
  expect_equal(articles_paywall_fetch_order(data.frame(domain = c("a", "a", "b", "b"), url = 1:4))$url, c(1L, 3L, 2L, 4L))
})

test_that("a learning run fetches the samples politely, records every request and writes a proposal only", {
  skip_if_no_test_db()
  skip_if_not_installed("webfakes")
  app <- webfakes::new_app()
  app$get(webfakes::new_regexp("^/pw[0-9]$"), function(req, res) res$set_type("text/html")$send(pw_page(sub("^/pw", "", req$path))))
  app$get(webfakes::new_regexp("^/fr[0-9]$"), function(req, res) res$set_type("text/html")$send(free_page(sub("^/fr", "", req$path))))
  app$get("/gone", function(req, res) res$set_status(404L)$send("gone"))
  web <- webfakes::local_app_process(app)
  test_db_fresh()
  con <- db_connect("writer", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  samples <- list(
    outlets = data.frame(domain = c("spiegel.de", "zeit.de"), no_paywall = FALSE, manual = FALSE),
    pages = data.frame(domain = c(rep("spiegel.de", 4), "zeit.de"), label = c("paywalled", "paywalled", "free", "free", "paywalled"),
                       url = web$url(c("/pw1", "/pw2", "/fr1", "/fr2", "/gone"))))
  s <- config_read_settings(); s$articles$paywall_learning$sleep_seconds <- 0
  old <- Sys.getenv(c("NEWS_HOME_IP", "NEWS_HOME_ORG")); on.exit(do.call(Sys.setenv, as.list(old)), add = TRUE)
  Sys.setenv(NEWS_HOME_IP = "203.0.113.50", NEWS_HOME_ORG = "AS3320")
  vpn <- function(...) list(ok = TRUE, ip = "198.51.100.41", org = "AS64500 Test VPN", country = "NL", latency_ms = 1L, error = NA)
  out <- file.path(tempdir(), "paywall_proposals")
  args <- list(con = con, source = "live", samples = samples, settings = s, lookup = vpn, started_by = "test", out_dir = out,
               spool_dir = file.path(tempdir(), "spool_paywall"), raw_root_dir = file.path(tempdir(), "raw_paywall"))

  plan <- do.call(articles_paywall_learn_run, c(args, dry_run = TRUE))
  expect_equal(plan$requests, 5L)
  expect_equal(plan$plan$paywalled, c(2L, 1L))

  res <- do.call(articles_paywall_learn_run, args)
  expect_equal(res$status, "done")
  expect_equal(sort(res$pages$outcome), c("http_error_404", rep("valid", 4)))
  rq <- test_query(con, "SELECT stage, route, count(*) AS n, count(link_id) AS with_link FROM ops.requests WHERE run_id = $1 GROUP BY 1, 2",
                   res$run_id)
  expect_equal(c(rq$stage, rq$route, rq$n, rq$with_link), c("paywall_setup", "none", "5", "0"))   # the link queue stays untouched
  expect_equal(test_query(con, "SELECT kind FROM ops.runs WHERE run_id = $1", res$run_id)$kind, "paywall_setup")
  expect_equal(test_query(con, "SELECT count(*) AS n FROM ops.raw_files WHERE kind = 'paywall_sample'")$n, 4)
  cmp <- res$comparison
  expect_equal(cmp$state, c("changed", "no proposal"))                       # zeit.de's only sample is gone (404)
  expect_equal(c(cmp$proposed_flags_paywalled[1], cmp$proposed_flags_free[1]), c(2, 0))
  expect_true(file.exists(res$file))
  y <- yaml::read_yaml(res$file)
  expect_equal(vapply(y$rules, `[[`, "", "domain"), "spiegel.de")
  expect_true("div.paywall-box" %in% unlist(y$rules[[1]]$markers$css_selectors))
  pw <- config_read_yaml(here::here("config", "rules", "paywall.yaml"))$rules             # the rules themselves are untouched
  expect_false("div.paywall-box" %in% unlist(pw[[which(vapply(pw, `[[`, "", "domain") == "spiegel.de")]]$markers))

  # offline from the thesis's stored pages: no request, the same proposal
  thesis <- function(pages) { pages$html <- ifelse(grepl("/pw", pages$url), pw_page(1), ifelse(grepl("/fr", pages$url), free_page(1), NA))
                              pages$outcome <- ifelse(is.na(pages$html), "not_stored", "valid"); pages }
  res2 <- do.call(articles_paywall_learn_run, modifyList(args, list(source = "thesis", load_thesis = thesis)))
  expect_equal(res2$status, "done")
  expect_equal(test_query(con, "SELECT count(*) AS n FROM ops.requests WHERE run_id = $1", res2$run_id)$n, 0)
  expect_equal(res2$comparison$state, c("changed", "no proposal"))
  expect_equal(nrow(test_query(con, "SELECT * FROM dashboard.integrity_checks WHERE severity = 'error'")), 0)
})
