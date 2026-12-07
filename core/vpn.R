# ==============================================================================
# core/vpn.R: the hard VPN gate (TODO CORE-4)
# ==============================================================================
#
# Purpose:   CLAUDE.md section 2.1: no request is sent until a VPN is
#            confirmed. Before a run and before every chunk, the public IP is
#            looked up; the check refuses when the lookup fails, when the IP or
#            its provider network is one of the home networks (registered with
#            tools/register_home_network.R; several are allowed), or when the IP changed during a
#            chunk. It warns when this IP was blocked by an outlet of the run
#            recently (CORE-6). Every check is recorded (ops.identity_checks
#            via the buffer) and the identity in ops.identities. Replaces the
#            warning-only checks of old 03 (G-01, G-02, Q-16, Q-25).
# Inputs:    settings$identity; NEWS_HOME_IP and NEWS_HOME_ORG from .Renviron
#            (comma-separated lists of IPs and provider networks).
# Outputs:   list(ok, result, ip, org, country).
# Side effects: none when sourced; vpn_check() makes one request to the
#            lookup service (not to a news site).
# ==============================================================================

#' Look up the public IP, its provider network and country
#' @return list(ok, ip, org, country, latency_ms, error)
vpn_lookup <- function(service = "https://ipinfo.io/json", timeout = 10) {
  t0 <- Sys.time()
  res <- tryCatch({
    resp <- httr2::request(service) |>
      httr2::req_timeout(timeout) |>
      httr2::req_headers(Accept = "application/json") |>
      httr2::req_perform()
    j <- httr2::resp_body_json(resp)
    list(ok = !is.null(j$ip), ip = j$ip %||% NA_character_, org = j$org %||% NA_character_,
         country = j$country %||% NA_character_, error = NA_character_)
  }, error = function(e) list(ok = FALSE, ip = NA_character_, org = NA_character_, country = NA_character_,
                              error = conditionMessage(e)))
  res$latency_ms <- as.integer(round(as.numeric(difftime(Sys.time(), t0, units = "secs")) * 1000))
  res
}

#' Split a comma-separated .Renviron list into its unique non-empty values
vpn_split <- function(x) unique(setdiff(trimws(strsplit(paste(x, collapse = ","), ",", fixed = TRUE)[[1]]), ""))

#' The registered home networks (from .Renviron); NULL if none is registered
#' @return list(ip = character vector, org = character vector of provider networks)
vpn_home <- function() {
  db_load_renviron()
  ip <- vpn_split(Sys.getenv("NEWS_HOME_IP")); org <- vpn_split(Sys.getenv("NEWS_HOME_ORG"))
  if (!length(ip) && !length(org)) return(NULL)
  list(ip = ip, org = org)
}

#' The provider network of an ipinfo 'org' value ("AS3320 Deutsche Telekom AG" -> "AS3320")
vpn_asn <- function(org) ifelse(is.na(org), NA_character_, sub("^(AS[0-9]+).*$", "\\1", org))

#' Is this lookup result one of the registered home networks (IP or provider network)?
vpn_is_home <- function(home, ip, org) {
  (!is.na(ip) && ip %in% home$ip) || (!is.na(org) && vpn_asn(org) %in% vpn_asn(home$org))
}

#' .Renviron lines with home networks added (existing ones are kept; pure, for tools/register_home_network.R)
#' @param lines the current .Renviron lines
#' @param ip,org the IPs and provider networks (ASN) to add
vpn_home_lines <- function(lines, ip, org) {
  current <- function(var) vpn_split(sub(paste0("^", var, "="), "", grep(paste0("^", var, "="), lines, value = TRUE)))
  ips <- unique(c(current("NEWS_HOME_IP"), vpn_split(ip)))
  orgs <- unique(c(current("NEWS_HOME_ORG"), vpn_split(vpn_asn(org[!is.na(org)]))))
  keep <- lines[!grepl("^NEWS_HOME_(IP|ORG)=", lines) & !grepl("^# Home network", lines)]
  c(keep, "# Home network(s) (tools/register_home_network.R): the VPN gate refuses requests from these IPs and provider networks.",
    paste0("NEWS_HOME_IP=", paste(ips, collapse = ",")), paste0("NEWS_HOME_ORG=", paste(orgs, collapse = ",")))
}

#' Check the identity; record the check in the buffer
#'
#' @param buf the run's buffer (or NULL: nothing is recorded)
#' @param expected_ip the IP the chunk started with (a different IP now = refused_changed)
#' @param con optional connection, for the recent-block warning
#' @param outlet_ids outlets of the run (for the recent-block warning)
#' @param lookup the lookup function (replaceable in tests)
#' @return list(ok, result, ip, org, country, details)
vpn_check <- function(buf, settings, expected_ip = NULL, con = NULL, outlet_ids = NULL, lookup = vpn_lookup) {
  home <- vpn_home()
  if (is.null(home)) stop("The home network is not registered, so no VPN can be confirmed. ",
                          "Run once WITHOUT VPN: Rscript tools/register_home_network.R")
  l <- lookup(settings$identity$lookup_service, settings$identity$lookup_timeout_seconds)
  result <- if (!isTRUE(l$ok)) "refused_lookup_failed"
    else if (vpn_is_home(home, l$ip, l$org)) "refused_home"
    else if (!is.null(expected_ip) && !identical(l$ip, expected_ip)) "refused_changed"
    else "ok"
  details <- list(error = if (!is.na(l$error)) l$error else NULL)
  if (result == "ok" && !is.null(con) && length(outlet_ids)) {
    recent <- tryCatch(block_recent(con, l$ip, outlet_ids, settings$identity$warn_if_blocked_within_days),
                       error = function(e) NULL)
    if (!is.null(recent) && nrow(recent)) {
      result <- "warn_recent_blocks"
      details$recent_blocks <- recent
    }
  }
  if (!is.null(buf)) {
    buffer_write(buf, "identity_checks", data.frame(
      checked_at = buffer_time(Sys.time()), service = settings$identity$lookup_service,
      ip_address = if (result == "refused_lookup_failed") NA_character_ else l$ip,
      org = l$org, country = l$country, result = result, latency_ms = l$latency_ms,
      details = as.character(jsonlite::toJSON(details, auto_unbox = TRUE, null = "null"))))
  }
  list(ok = result %in% c("ok", "warn_recent_blocks"), result = result, ip = l$ip, org = l$org,
       country = l$country, details = details)
}
