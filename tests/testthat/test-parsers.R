# Tests for the parsing rules: the vendored paperboy files, the thesis
# parsers, the sandbox that runs them, and the comparison helpers.
# No network, no database.

source(here::here("pipeline", "2_articles", "parsers.R"))
source(here::here("pipeline", "2_articles", "parser_check.R"))

spiegel_page <- paste0(
  '<html><head><meta name="author" content="Anna Autorin"></head><body>',
  '<article aria-label="Eine Überschrift"><time datetime="2025-01-15T10:00:00Z">15.01.2025</time>',
  '<div class="RichText"><p>Erster Absatz.</p><p>Zweiter Absatz.</p></div>',
  # the 2025 (thesis) spiegel parser reads the text from div[data-area="text"]
  '<div data-area="text">Erster Absatz.</div></article></body></html>')

test_that("every vendored paperboy file loads and defines its parser", {
  skip_if_not(dir.exists(file.path(articles_paperboy_dir(), "deliver")), "no vendored paperboy files")
  up  <- yaml::read_yaml(file.path(articles_paperboy_dir(), "UPSTREAM.yaml"))
  inv <- articles_parser_inventory(file.path(articles_paperboy_dir(), "deliver"))
  expect_equal(nrow(inv), length(up$parsers))
  expect_true(all(inv$parses))
  expect_true(all(inv$n_methods == 1))
  expect_false(anyDuplicated(unlist(inv$classes)) > 0)
  expect_match(up$source$commit, "^[0-9a-f]{40}$")
  expect_true(file.exists(file.path(articles_paperboy_dir(), "COPYING")))
  # Every file is an unchanged copy: its sha256 matches the manifest.
  expect_equal(inv$sha256, vapply(up$parsers, `[[`, "", "sha256")[match(inv$file, vapply(up$parsers, `[[`, "", "file"))])
})

test_that("the sandbox runs an upstream parser and returns the old result shape", {
  skip_if_not(dir.exists(file.path(articles_paperboy_dir(), "deliver")), "no vendored paperboy files")
  sb  <- articles_paperboy_sandbox()
  res <- articles_parse_paperboy(sb, "spiegel.de", spiegel_page, "https://www.spiegel.de/politik/a-1")
  expect_named(res, c("datetime", "author", "headline", "text", "error", "extra"))
  expect_true(is.na(res$error))
  expect_equal(format(res$datetime, tz = "UTC"), "2025-01-15 10:00:00")
  expect_equal(res$headline, "Eine Überschrift")
  expect_equal(res$author, "Anna Autorin")
  expect_match(res$text, "Erster Absatz.\nZweiter Absatz.", fixed = TRUE)
  expect_true(articles_result_has_date_and_text(res))

  # aliases work (one file serving several domains), unknown outlets fail softly
  expect_true(is.function(get0("pb_deliver_paper.us_cnn_com", envir = sb, inherits = FALSE)))
  none <- articles_parse_paperboy(sb, "example.org", spiegel_page)
  expect_match(none$error, "No paperboy parser")
  expect_false(articles_result_has_date_and_text(none))
})

test_that("a thesis parser runs as in the old pipeline", {
  skip_if_not(file.exists(file.path(articles_thesis_parser_dir(), "spiegel.R")), "no thesis parsers exported")
  fn  <- articles_load_thesis_parser("spiegel")
  res <- articles_parse_thesis(fn, spiegel_page)
  expect_true(is.function(fn))
  expect_equal(format(res$datetime, tz = "UTC"), "2025-01-15 10:00:00")
  expect_equal(res$headline, "Eine Überschrift")
  expect_equal(res$text, "Erster Absatz.")
  expect_true(articles_result_has_date_and_text(res))
  expect_null(articles_load_thesis_parser("no-such-outlet"))
})

test_that("a broken page or parser never stops the run: the error is returned", {
  bad_parser <- function(html) stop("selector exploded")
  res <- articles_parse_thesis(bad_parser, "<html></html>")
  expect_match(res$error, "selector exploded")
  expect_false(articles_result_has_date_and_text(res))
})

test_that("the old line-based extraction and the code comparison behave like 06", {
  lines <- c(
    "pb_deliver_paper.example_de <- function(x, verbose = NULL, pb, ...) {",
    "    pb_tick(x, verbose, pb)",
    "    html <- rvest::read_html(x$content_raw)",
    "    text <- html %>% rvest::html_text2()",
    "    s_n_list(datetime, author, headline, text)",
    "}")
  body <- articles_old_extract_body(lines)
  expect_equal(body, lines[4:5])
  expect_null(articles_old_extract_body(c("x <- 1")))
  expect_equal(articles_normalise_code(c("  # a comment", "a  |>  b()")),
               articles_normalise_code("a %>% b()"))
  raw <- "function(html) {\n  tryCatch({\n    text <- 1\n          list(\n            datetime = datetime, author = author)\n  })\n}"
  expect_equal(trimws(articles_thesis_rule_body(raw)), "text <- 1")
})

test_that("upstream comparison labels changed, new and removed parsers", {
  v <- data.frame(file = c("a.R", "b.R", "c.R"), class = c("a", "b", "c"), sha256 = c("1", "2", "3"),
                  body_norm_sha256 = c("x", "y", "z"), stringsAsFactors = FALSE)
  u <- data.frame(file = c("a.R", "b.R", "d.R"), class = c("a", "b", "d"), sha256 = c("1", "9", "4"),
                  body_norm_sha256 = c("x", "q", "w"), stringsAsFactors = FALSE)
  cmp <- articles_compare_upstream(v, u)
  st <- setNames(cmp$upstream_status, cmp$class)
  expect_equal(unname(st[c("a", "b", "c", "d")]), c("up_to_date", "changed_upstream", "missing_upstream", "new_upstream"))
})
