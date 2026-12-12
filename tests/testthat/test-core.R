# Tests for the shared machinery: raw files, run records, claims, the local
# buffer and uploader, the VPN gate, block records and the HTTP client.
# Database parts use the TEST database; HTTP parts use a local test server.

settings <- config_read_settings()

test_that("raw files are stored once, compressed, and read back exactly", {
  root <- file.path(tempdir(), "raw_test"); unlink(root, recursive = TRUE)
  page <- "<html><body>Grüße — ein Artikel\n</body></html>"
  a <- raw_store(page, "article_html", root)
  b <- raw_store(page, "article_html", root)
  expect_equal(a$rel_path, b$rel_path)
  expect_equal(length(list.files(root, recursive = TRUE)), 1)
  expect_equal(raw_read(a$rel_path, root), page)
  expect_equal(a$bytes, nchar(page, type = "bytes"))
  expect_null(raw_store("", "article_html", root))
})

test_that("a run starts with the config synced, beats, finishes, and a dead run is recovered", {
  skip_if_no_test_db()
  test_db_fresh()
  con <- db_connect("writer", "test")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  r <- run_start(con, "articles", label = "test run", parameters = list(chunk_size = 5), started_by = "test")
  expect_gt(r$run_id, 0)
  expect_gt(test_query(con, "SELECT count(*) AS n FROM config.outlets")$n, 100)
  run_heartbeat(con, r$run_id, progress = list(done = 1, total = 5))
  row <- test_query(con, "SELECT status, git_commit, config_sha256::text AS cfg, progress::text AS p FROM ops.runs WHERE run_id = $1", r$run_id)
  expect_equal(row$status, "running")
  expect_match(row$cfg, "config/outlets.yaml")
  expect_match(row$p, "\"done\": ?1")
  run_finish(con, r$run_id, "done", counts = list(buffer = list()))
  expect_equal(test_query(con, "SELECT status FROM ops.runs WHERE run_id = $1", r$run_id)$status, "done")

  dead <- test_query(con, "INSERT INTO ops.runs (kind, status, started_at, heartbeat_at, host, pid, started_by)
                           VALUES ('articles', 'running', now(), now(), $1, 999999, 'test') RETURNING run_id",
                     Sys.info()[["nodename"]])$run_id
  expect_true(dead %in% run_recover(con))
  expect_equal(test_query(con, "SELECT status FROM ops.runs WHERE run_id = $1", dead)$status, "crashed")
})

# A small world for claims and uploads: one outlet, links, a run.
setup_world <- function() {
  test_db_fresh()
  con <- db_connect("writer", "test")
  base <- fixture_base(con)
  links <- vapply(1:4, function(i) fixture_link(con, base, sprintf("https://www.spiegel.de/politik/b-%d", i)), 1)
  run <- test_query(con, "INSERT INTO ops.runs (kind, status, started_at, heartbeat_at, started_by)
                          VALUES ('articles', 'running', now(), now(), 'test') RETURNING run_id")$run_id
  list(con = con, base = base, links = links, run = run)
}

test_that("claims: a link is claimed by one run only; untouched links are released as skipped", {
  skip_if_no_test_db()
  w <- setup_world(); con <- w$con
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  got <- claim_links(con, w$run, w$links[1:3])
  expect_equal(got$link_id, w$links[1:3])
  other <- test_query(con, "INSERT INTO ops.runs (kind, status, started_at, heartbeat_at, started_by)
                            VALUES ('articles', 'running', now(), now(), 'test') RETURNING run_id")$run_id
  got2 <- claim_links(con, other, w$links)
  expect_equal(got2$link_id, w$links[4])
  claim_release_run(con, w$run)
  rel <- test_query(con, "SELECT result_status FROM ops.run_links WHERE run_id = $1", w$run)
  expect_true(all(rel$result_status == "skipped"))
  claim_release_run(con, other)
  test_exec(con, "UPDATE ops.runs SET status = 'done', finished_at = now() WHERE run_id IN ($1, $2)", w$run, other)
})

test_that("the buffer keeps every result; the upload is idempotent and raises link status", {
  skip_if_no_test_db()
  w <- setup_world(); con <- w$con
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  spool <- file.path(tempdir(), "spool_test"); unlink(spool, recursive = TRUE)
  buf <- buffer_open(w$run, spool)
  on.exit(buffer_close(buf), add = TRUE)
  root <- file.path(tempdir(), "raw_buf"); unlink(root, recursive = TRUE)

  buffer_write(buf, "identity_checks", data.frame(checked_at = buffer_time(Sys.time()), service = "test",
                                                  ip_address = "198.51.100.9", org = "AS64500 Test VPN", country = "NL",
                                                  result = "ok", latency_ms = 5L))
  buffer_write(buf, "sessions", data.frame(outlet_id = w$base$outlet, slot = 1L, user_agent_id = w$base$ua,
                                           browser_type = "chrome", is_mobile = FALSE, created_at = buffer_time(Sys.time())))
  req <- function(link, outcome, route, status) data.frame(
    stage = "articles", url = sprintf("https://www.spiegel.de/politik/b-%d", which(w$links == link)), outlet_id = w$base$outlet,
    link_id = link, session_slot = 1L, ip_address = "198.51.100.9", user_agent_id = w$base$ua,
    requested_at = buffer_time(Sys.time()), status_code = status, outcome = outcome, route = route)
  s1 <- buffer_write(buf, "requests", req(w$links[1], "valid", "article", 200L))
  s2 <- buffer_write(buf, "requests", req(w$links[2], "http_error_404", "error", 404L))
  s3 <- buffer_write(buf, "requests", req(w$links[3], "network_error", "retry", NA_integer_))
  s4 <- buffer_write(buf, "requests", req(w$links[4], "parsing_failed_no_paywall", "parse_failure", 200L))
  html <- raw_store("<html>kaputt</html>", "article_html", root)
  buffer_write(buf, "raw_files", data.frame(kind = html$kind, rel_path = html$rel_path, sha256 = html$sha256,
                                            bytes = html$bytes, stored_bytes = html$stored_bytes, request_seq = s4))
  buffer_write(buf, "articles", data.frame(link_id = w$links[1], request_seq = s1, accessed_at = buffer_time(Sys.time()),
                                           published_at = "2025-01-15T10:00:00Z", headline = "Titel", text = "Text.",
                                           paywall = FALSE, paywall_source = "rule", source = "scraper"))
  buffer_write(buf, "parse_failures", data.frame(link_id = w$links[4], request_seq = s4, reason = "parsing_failed_no_paywall",
                                                 paywall = FALSE, html_sha256 = html$sha256))
  buffer_write(buf, "run_events", data.frame(at = buffer_time(Sys.time()), level = "info", kind = "chunk_start", message = "test"))
  block_record(buf, w$base$outlet, "198.51.100.9", "session_killed", list(errors = 20), session_slot = 1L,
               first_request_seq = s3, last_request_seq = s3)

  expect_false(isTRUE(buffer_upload(buf, NULL)))                     # database unreachable: rows stay
  expect_equal(sum(buffer_pending(buf)), 11)
  expect_true(buffer_upload(buf, con))
  expect_equal(sum(buffer_pending(buf)), 0)

  st <- test_query(con, "SELECT link_id, status, attempts FROM links.links WHERE link_id = ANY($1::bigint[]) ORDER BY link_id",
                   paste0("{", paste(w$links, collapse = ","), "}"))
  expect_equal(st$status, c("done", "error", "retry", "parse_failure"))
  expect_equal(st$attempts, c(1, 1, 1, 1))
  expect_equal(test_query(con, "SELECT count(*) AS n FROM ops.blocks WHERE run_id = $1", w$run)$n, 1)
  expect_equal(test_query(con, "SELECT kind FROM ops.identities WHERE ip_address = '198.51.100.9'")$kind, "vpn")
  expect_equal(test_query(con, "SELECT request_id IS NOT NULL AS linked FROM ops.raw_files WHERE run_id = $1", w$run)$linked, TRUE)

  # Re-uploading the same rows (a crash between commit and marking) adds nothing.
  DBI::dbExecute(buf$db, "UPDATE requests SET uploaded = 0"); DBI::dbExecute(buf$db, "UPDATE articles SET uploaded = 0")
  expect_true(buffer_upload(buf, con))
  expect_equal(test_query(con, "SELECT count(*) AS n FROM ops.requests WHERE run_id = $1", w$run)$n, 4)
  expect_equal(test_query(con, "SELECT attempts FROM links.links WHERE link_id = $1", w$links[1])$attempts, 1)

  rec <- buffer_reconcile(buf, con)
  expect_true(rec$ok)
  expect_equal(rec$database$ops.requests, 4)
  claim_links(con, w$run, w$links); claim_release_run(con, w$run)
  run_finish(con, w$run, "done", counts = list(buffer = rec$buffer[c("ops.requests", "ops.blocks", "ops.run_events", "ops.identity_checks")]))
  expect_equal(nrow(test_query(con, "SELECT * FROM dashboard.integrity_checks WHERE severity = 'error'")), 0)
})

test_that("the VPN gate refuses the home network, failed lookups and IP changes", {
  old <- Sys.getenv(c("NEWS_HOME_IP", "NEWS_HOME_ORG"))
  on.exit(do.call(Sys.setenv, as.list(old)), add = TRUE)
  Sys.setenv(NEWS_HOME_IP = "203.0.113.50", NEWS_HOME_ORG = "AS3320")
  fake <- function(ip, org = "AS64500 Some VPN") function(...) list(ok = TRUE, ip = ip, org = org, country = "NL",
                                                                     latency_ms = 1L, error = NA_character_)
  expect_equal(vpn_check(NULL, settings, lookup = fake("203.0.113.50"))$result, "refused_home")
  expect_equal(vpn_check(NULL, settings, lookup = fake("203.0.113.77", "AS3320 Deutsche Telekom AG"))$result, "refused_home")
  expect_equal(vpn_check(NULL, settings, lookup = function(...) list(ok = FALSE, ip = NA, org = NA, country = NA,
                                                                     latency_ms = 1L, error = "timeout"))$result,
               "refused_lookup_failed")
  expect_equal(vpn_check(NULL, settings, expected_ip = "198.51.100.1", lookup = fake("198.51.100.2"))$result, "refused_changed")
  ok <- vpn_check(NULL, settings, expected_ip = "198.51.100.2", lookup = fake("198.51.100.2"))
  expect_true(ok$ok)
  Sys.setenv(NEWS_HOME_IP = "", NEWS_HOME_ORG = "")
  expect_error(vpn_check(NULL, settings, lookup = fake("198.51.100.2")), "not registered")
  # several home networks: each IP and each provider network is refused
  Sys.setenv(NEWS_HOME_IP = "203.0.113.50,192.0.2.10", NEWS_HOME_ORG = "AS3320,AS3209")
  expect_equal(vpn_check(NULL, settings, lookup = fake("192.0.2.10"))$result, "refused_home")
  expect_equal(vpn_check(NULL, settings, lookup = fake("192.0.2.99", "AS3209 Vodafone GmbH"))$result, "refused_home")
  expect_true(vpn_check(NULL, settings, lookup = fake("198.51.100.2"))$ok)
})

test_that("a VPN reconnect of the same provider is followed, another provider or home still stops (CORE-7)", {
  old <- Sys.getenv(c("NEWS_HOME_IP", "NEWS_HOME_ORG"))
  on.exit(do.call(Sys.setenv, as.list(old)), add = TRUE)
  Sys.setenv(NEWS_HOME_IP = "203.0.113.50", NEWS_HOME_ORG = "AS3320")
  fake <- function(ip, org = "AS64500 Some VPN") function(...) list(ok = TRUE, ip = ip, org = org, country = "DE",
                                                                     latency_ms = 1L, error = NA_character_)
  s <- settings; s$identity$adopt_same_provider <- TRUE
  v <- vpn_check(NULL, s, expected_ip = "198.51.100.1", expected_org = "AS64500 Some VPN", lookup = fake("198.51.100.9"))
  expect_equal(c(v$result, v$ok, v$changed, v$ip), c("ok_changed", "TRUE", "TRUE", "198.51.100.9"))
  expect_equal(vpn_check(NULL, s, expected_ip = "198.51.100.1", expected_org = "AS64500 Some VPN",
                         lookup = fake("192.0.2.7", "AS64999 Other Net"))$result, "refused_changed")      # the VPN dropped
  expect_equal(vpn_check(NULL, s, expected_ip = "198.51.100.1", expected_org = "AS3320 Deutsche Telekom AG",
                         lookup = fake("203.0.113.77", "AS3320 Deutsche Telekom AG"))$result, "refused_home")
  expect_equal(vpn_check(NULL, s, expected_ip = "198.51.100.1", lookup = fake("198.51.100.9"))$result, "refused_changed")   # no provider known
  s$identity$adopt_same_provider <- FALSE
  expect_equal(vpn_check(NULL, s, expected_ip = "198.51.100.1", expected_org = "AS64500 Some VPN",
                         lookup = fake("198.51.100.9"))$result, "refused_changed")                         # following switched off
  expect_false(vpn_check(NULL, s, expected_ip = "198.51.100.9", expected_org = "AS64500 Some VPN", lookup = fake("198.51.100.9"))$changed)
})

test_that("waiting for a lost connection: polls until it is back or the time is up (CORE-7)", {
  answers <- list(list(ok = FALSE, result = "refused_lookup_failed"), list(ok = TRUE, result = "ok"))
  n <- 0L
  recheck <- function() { n <<- n + 1L; answers[[min(n, length(answers))]] }
  v <- vpn_await_connection(recheck, list(wait_minutes = 1, wait_poll_seconds = 0))
  expect_true(v$ok); expect_equal(n, 2L)
  n <- 0L; beats <- 0L
  v <- vpn_await_connection(function() list(ok = FALSE, result = "refused_lookup_failed"), list(wait_minutes = 0.05, wait_poll_seconds = 0),
                            on_wait = function() beats <<- beats + 1L)
  expect_false(v$ok); expect_equal(beats, 3L)                     # 3 polls of (at least) 1 s each fill 0.05 minutes
  expect_match(vpn_outage_text(list(away_minutes = 46, waited_minutes = 2)), "about 46 minute\\(s\\) \\(the process waited 2 of them: the Mac was probably asleep\\)")
  expect_equal(vpn_outage_text(list(away_minutes = 3, waited_minutes = 3)), "about 3 minute(s)")
})

test_that("a run needs free disk space on the volumes it writes to (CORE-7)", {
  d <- file.path(tempdir(), "disk_check")
  expect_gt(run_disk_free_gb(d), 0)
  expect_true(run_disk_check(d, 0)$ok)
  expect_true(run_disk_check(d, NULL)$ok)
  no <- run_disk_check(c(d, tempdir()), 1e9)
  expect_false(no$ok)
  expect_match(run_disk_text(no), "not enough disk space: .* GB free on the volume of .*, at least 1e\\+09 GB needed")
})

test_that("a run that starts on battery gets a warning event (CORE-7)", {
  buf <- buffer_open(990001, file.path(tempdir(), "spool_power"))
  on.exit(buffer_close(buf), add = TRUE)
  expect_false(run_power_warning(buf, power = "ac"))
  expect_false(run_power_warning(buf, power = NA_character_))
  expect_true(suppressMessages(run_power_warning(buf, power = "battery")))
  ev <- DBI::dbGetQuery(buf$db, "SELECT kind, level FROM run_events")
  expect_equal(c(ev$kind, ev$level), c("on_battery", "warning"))
})

test_that("registering a home network adds to the earlier ones", {
  lines <- c("NEWS_DB_HOST=localhost", "# Home network (tools/register_home_network.R): old comment",
             "NEWS_HOME_IP=203.0.113.50", "NEWS_HOME_ORG=AS3320")
  out <- vpn_home_lines(lines, c("192.0.2.10", "203.0.113.50"), c("AS3209 Vodafone GmbH", "AS3320 Deutsche Telekom AG"))
  expect_equal(out[1], "NEWS_DB_HOST=localhost")
  expect_equal(grep("^NEWS_HOME_IP=", out, value = TRUE), "NEWS_HOME_IP=203.0.113.50,192.0.2.10")
  expect_equal(grep("^NEWS_HOME_ORG=", out, value = TRUE), "NEWS_HOME_ORG=AS3320,AS3209")
  expect_equal(sum(grepl("^# Home network", out)), 1)
  first <- vpn_home_lines("NEWS_DB_HOST=localhost", "203.0.113.50", "AS3320 Deutsche Telekom AG")
  expect_equal(grep("^NEWS_HOME_", first, value = TRUE), c("NEWS_HOME_IP=203.0.113.50", "NEWS_HOME_ORG=AS3320"))
})

test_that("splitting a list never turns a missing value into the text NA", {
  expect_equal(vpn_split(NA_character_), character())   # register_home_network.R without --ip
  expect_equal(vpn_split(""), character())
  expect_equal(vpn_split(" 192.0.2.1, 192.0.2.2 ,192.0.2.1"), c("192.0.2.1", "192.0.2.2"))
  expect_equal(vpn_split(c("192.0.2.1", NA, "192.0.2.3,192.0.2.4")), c("192.0.2.1", "192.0.2.3", "192.0.2.4"))
})

test_that("sessions follow the old header rules (A-09, A-10)", {
  ua <- config_read_user_agents()
  ua <- ua[ua$pool == "articles", ]
  ua$user_agent_id <- seq_len(nrow(ua))
  h <- config_read_headers()
  pool <- http_session_pool(data.frame(outlet_id = c(1, 2), domain = c("a.de", "b.de"), homepage_url = c("https://www.a.de/", NA)),
                            ua, h, settings)
  expect_length(pool[["1"]]$sessions, 10)
  expect_equal(vapply(pool[["1"]]$sessions, `[[`, 1, "user_agent_id"), vapply(pool[["2"]]$sessions, `[[`, 1, "user_agent_id"))
  chrome <- http_new_session(1, "a.de", 1, ua[ua$browser == "chrome" & !ua$is_mobile, ][1, ], h)
  expect_equal(chrome$accept_encoding, "gzip, deflate")          # br/zstd only when libcurl can decode them (ART-9 finding)
  h_br <- h; h_br$decodable_encodings <- list("gzip", "deflate", "br")
  expect_match(http_new_session(1, "a.de", 1, ua[ua$browser == "chrome" & !ua$is_mobile, ][1, ], h_br)$accept_encoding, "br")
  expect_equal(http_decodable_encoding("gzip, deflate, br, zstd", c("gzip", "deflate")), "gzip, deflate")
  expect_equal(http_decodable_encoding("br", c("gzip", "deflate")), "gzip")
  expect_true(chrome$upgrade_insecure_requests)
  mobile <- http_new_session(1, "a.de", 1, ua[ua$is_mobile, ][1, ], h)
  expect_false(mobile$upgrade_insecure_requests)
  first <- http_next_headers(chrome, c("https://www.a.de/x"), settings)
  expect_equal(unname(first$headers["Referer"]), chrome$homepage)
  expect_true(first$is_first_request)
  expect_false("Host" %in% names(first$headers))
  expect_equal(first$session$request_count, 1L)
})

test_that("the HTTP client: timeouts, status codes as results, cookies kept per session", {
  skip_if_not_installed("webfakes")
  app <- webfakes::new_app()
  app$get("/page", function(req, res) res$set_header("Set-Cookie", "consent=yes; Path=/")$send("<html>ok</html>"))
  app$get("/cookie", function(req, res) { ck <- req$get_header("Cookie"); res$send(paste0("cookie:", if (is.null(ck)) "none" else ck)) })
  app$get("/gone", function(req, res) res$set_status(410L)$send("gone"))
  app$get("/busy", function(req, res) res$set_status(503L)$set_header("Retry-After", "120")$send("busy"))
  app$get("/slow", function(req, res) { Sys.sleep(3); res$send("late") })
  app$get("/agent", function(req, res) { ua <- req$get_header("User-Agent"); res$send(if (is.null(ua)) "none" else ua) })
  web <- webfakes::local_app_process(app)
  jar <- tempfile()
  r1 <- http_perform(web$url("/page"), c(`User-Agent` = "UA-test"), cookie_jar = jar, timeout = 5)
  expect_true(r1$success); expect_equal(r1$status_code, 200L); expect_equal(r1$body, "<html>ok</html>")
  expect_equal(http_perform(web$url("/cookie"), cookie_jar = jar, timeout = 5)$body, "cookie:consent=yes")
  expect_equal(http_perform(web$url("/agent"), c(`User-Agent` = "UA-test"), timeout = 5)$body, "UA-test")
  gone <- http_perform(web$url("/gone"), timeout = 5)
  expect_true(gone$success); expect_equal(gone$status_code, 410L)
  busy <- http_perform(web$url("/busy"), timeout = 5)
  expect_equal(busy$status_code, 503L); expect_equal(busy$retry_after, "120")
  slow <- http_perform(web$url("/slow"), timeout = 1)
  expect_false(slow$success); expect_true(is.na(slow$status_code)); expect_match(slow$error_message, "imeout|timed out")
})
