# ==============================================================================
# core/http.R: the HTTP client: browser identities, sessions, requests
# ==============================================================================
#
# Purpose:   Everything that sends a request to a website (TODO CORE-5):
#            classifying user agents, building browser-consistent sessions
#            (old 03/04, A-09, A-10), and performing requests with a timeout,
#            cookies and a full result record (old 05, A-22, A-23).
# Inputs:    config/user_agents.yaml, config/http_headers.yaml, settings.
# Outputs:   sessions (lists) and request results (lists) for the buffer.
# Side effects: none when sourced. http_perform() sends a request.
# ==============================================================================

#' Browser family of a User-Agent, with the rule of old 03_identity_manager.R
#' (Chrome without Edg/ -> chrome; Firefox; Safari without Chrome; Edg/; else chrome)
http_browser_of <- function(ua) {
  vapply(ua, function(u) {
    if (grepl("Chrome", u, fixed = TRUE) && !grepl("Edg/", u, fixed = TRUE)) "chrome"
    else if (grepl("Firefox", u, fixed = TRUE)) "firefox"
    else if (grepl("Safari", u, fixed = TRUE) && !grepl("Chrome", u, fixed = TRUE)) "safari"
    else if (grepl("Edg/", u, fixed = TRUE)) "edge"
    else "chrome"
  }, "", USE.NAMES = FALSE)
}

#' TRUE for mobile User-Agents (Mobile, Android, iPhone, iPad), as old 03
http_is_mobile <- function(ua) grepl("Mobile|Android|iPhone|iPad", ua)

#' Operating system a User-Agent claims
http_os_of <- function(ua) {
  vapply(ua, function(u) {
    if (grepl("iPhone", u, fixed = TRUE)) "iphone"
    else if (grepl("iPad", u, fixed = TRUE)) "ipad"
    else if (grepl("Android", u, fixed = TRUE)) "android"
    else if (grepl("Windows", u, fixed = TRUE)) "windows"
    else if (grepl("Macintosh", u, fixed = TRUE)) "macos"
    else if (grepl("Linux", u, fixed = TRUE)) "linux"
    else "other"
  }, "", USE.NAMES = FALSE)
}

#' Pick one value whose name contains the browser (any value if none does)
http_pick_for_browser <- function(values, browser) {
  hit <- values[grepl(browser, names(values), fixed = TRUE)]
  if (length(hit) == 0) hit <- values
  hit[[sample.int(length(hit), 1)]]
}

#' A new browser session for one outlet (old func_03_create_session, A-09, A-10)
#'
#' @param ua one row of config.user_agents (user_agent_id, user_agent, browser, is_mobile)
#' @param headers_cfg config_read_headers()
#' @return a session list; its cookie jar is a temporary file (A-11)
http_new_session <- function(outlet_id, domain, slot, ua, headers_cfg, homepage = NA_character_) {
  browser <- ua$browser
  encodings <- unlist(headers_cfg$accept_encoding)
  enc <- if (browser %in% c("chrome", "edge")) encodings[grepl("br", encodings, fixed = TRUE)] else encodings
  dec <- unlist(headers_cfg$decodable_encodings) %||% c("gzip", "deflate")
  list(
    outlet_id = outlet_id, domain = domain, slot = as.integer(slot),
    user_agent_id = ua$user_agent_id, user_agent = ua$user_agent, browser = browser, is_mobile = isTRUE(ua$is_mobile),
    accept = http_pick_for_browser(unlist(headers_cfg$accept), browser),
    accept_language = http_pick_for_browser(unlist(headers_cfg$accept_language), browser),
    accept_encoding = http_decodable_encoding(enc[[sample.int(length(enc), 1)]], dec),   # never one curl cannot unpack
    upgrade_insecure_requests = !isTRUE(ua$is_mobile) && browser %in% c("chrome", "safari", "edge"),
    homepage = if (is.na(homepage) || !nzchar(homepage)) paste0("https://www.", domain, "/") else homepage,
    cookie_jar = tempfile("cookies_", fileext = ".txt"),
    request_count = 0L, status = "active", created_at = Sys.time())
}

#' An Accept-Encoding value reduced to the encodings libcurl can decode ("gzip, deflate, br" -> "gzip, deflate")
http_decodable_encoding <- function(value, decodable) {
  tok <- trimws(strsplit(value, ",", fixed = TRUE)[[1]])
  keep <- tok[tolower(sub(";.*$", "", tok)) %in% tolower(decodable)]
  if (!length(keep)) keep <- decodable[1]
  paste(unique(keep), collapse = ", ")
}

#' The session pool of a run (old func_04_initialize_session_pool)
#'
#' Draws `user_agents_per_run` distinct user agents; every outlet gets
#' `sessions_per_outlet` sessions using them in the same order.
#' @param outlets data.frame(outlet_id, domain, homepage_url) of the chunk's outlets
#' @return list(by outlet id as character) of list(sessions, index = 1, kills = 0)
http_session_pool <- function(outlets, user_agents, headers_cfg, settings) {
  n <- settings$articles$sessions_per_outlet
  drawn <- user_agents[sample.int(nrow(user_agents), min(settings$articles$user_agents_per_run, nrow(user_agents))), ]
  pool <- lapply(seq_len(nrow(outlets)), function(i) {
    sessions <- lapply(seq_len(n), function(k) {
      ua <- drawn[((k - 1) %% nrow(drawn)) + 1, ]
      http_new_session(outlets$outlet_id[i], outlets$domain[i], k, ua, headers_cfg, outlets$homepage_url[i])
    })
    list(sessions = sessions, index = 1L, kills = 0L, consecutive_errors = 0L, last_error = NA_character_)
  })
  setNames(pool, as.character(outlets$outlet_id))
}

#' Headers for the next request of a session (old func_04_update_session_headers)
#'
#' First request of a session: referer = homepage. Later: homepage with
#' probability referer_homepage_probability, else another URL of the same
#' outlet from the chunk. Connection: close with probability 0.05.
#' Sec-Fetch-Site: same-site. Sent headers = the old real profile (Q-26):
#' no Host, no Sec-Fetch-Dest/Mode, no cross-site referer.
#' @return list(session = updated session, headers = named character vector)
http_next_headers <- function(session, chunk_urls, settings) {
  first <- session$request_count == 0L
  others <- chunk_urls[!is.na(chunk_urls)]
  referer <- if (first || length(others) == 0 || stats::runif(1) < settings$articles$referer_homepage_probability) session$homepage
             else others[[sample.int(length(others), 1)]]
  session$request_count <- session$request_count + 1L
  headers <- c(`User-Agent` = session$user_agent, Accept = session$accept, `Accept-Language` = session$accept_language,
               `Accept-Encoding` = session$accept_encoding,
               Connection = if (stats::runif(1) < settings$articles$connection_close_probability) "close" else "keep-alive",
               Referer = referer, `Sec-Fetch-Site` = "same-site")
  if (isTRUE(session$upgrade_insecure_requests)) headers <- c(headers, `Upgrade-Insecure-Requests` = "1")
  list(session = session, headers = headers, is_first_request = first)
}

#' Send one request (old func_05_execute_request, now with a timeout); GET, or HEAD for discovery checks
#'
#' 4xx/5xx are results, not errors (A-23); transport failures (DNS, connect,
#' TLS, timeout) return success = FALSE with the message. Cookies persist in
#' the session's jar. Never retries by itself: a failed link comes back
#' through the retry queue.
#' @param as_raw TRUE: return the body as bytes in `body_raw` (sitemaps, .gz files) and `body` = NA
#' @param method "GET" (default) or "HEAD" (redirects are followed either way, like the old httr calls)
#' @return list(success, requested_at, status_code, body, body_raw, headers, content_type,
#'   server, server_date, retry_after, final_url, total_ms, error_message)
http_perform <- function(url, headers = character(), cookie_jar = NULL, timeout = 30, as_raw = FALSE, method = "GET") {
  requested_at <- Sys.time()
  req <- httr2::request(url) |>
    httr2::req_method(method) |>
    httr2::req_timeout(timeout) |>
    httr2::req_error(is_error = function(resp) FALSE)
  if (length(headers)) req <- do.call(httr2::req_headers, c(list(req), as.list(headers)))
  if (!is.null(cookie_jar)) req <- httr2::req_cookie_preserve(req, cookie_jar)
  resp <- tryCatch(httr2::req_perform(req), error = function(e) e)
  total_ms <- as.integer(round(as.numeric(difftime(Sys.time(), requested_at, units = "secs")) * 1000))
  if (inherits(resp, "error")) {
    return(list(success = FALSE, requested_at = requested_at, status_code = NA_integer_, body = NA_character_,
                body_raw = raw(), headers = list(), content_type = NA_character_, server = NA_character_, server_date = as.POSIXct(NA),
                retry_after = NA_character_, final_url = NA_character_, total_ms = total_ms,
                error_message = gsub("\\s+", " ", conditionMessage(resp))))
  }
  h <- httr2::resp_headers(resp)
  body_raw <- if (as_raw) tryCatch(httr2::resp_body_raw(resp), error = function(e) raw()) else raw()
  body <- if (as_raw) NA_character_ else tryCatch(httr2::resp_body_string(resp), error = function(e) {
    raw <- tryCatch(httr2::resp_body_raw(resp), error = function(e2) raw())
    if (length(raw)) { s <- rawToChar(raw[raw != as.raw(0)]); Encoding(s) <- "UTF-8"; s } else ""
  })
  hv <- function(name) { v <- h[[name]]; if (is.null(v)) NA_character_ else as.character(v[[1]]) }
  list(success = TRUE, requested_at = requested_at, status_code = httr2::resp_status(resp), body = body, body_raw = body_raw,
       headers = lapply(as.list(unclass(h)), as.character), content_type = hv("content-type"), server = hv("server"),
       server_date = suppressWarnings(as.POSIXct(hv("date"), format = "%a, %d %b %Y %H:%M:%S", tz = "GMT")),
       retry_after = hv("retry-after"), final_url = if (!identical(resp$url, url)) resp$url else NA_character_,
       total_ms = total_ms, error_message = NA_character_)
}
