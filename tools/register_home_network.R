# ==============================================================================
# tools/register_home_network.R: tell the VPN gate what the home networks are
# ==============================================================================
#
# Purpose:   The hard VPN gate (core/vpn.R, CORE-4) refuses to scrape from a
#            home network. This tool adds home networks; several are allowed
#            and earlier ones are kept:
#            - without --ip (VPN switched OFF, old A-07): the network this Mac
#              is on right now;
#            - with --ip a,b,...: IPs from elsewhere (another flat, the office),
#              no need to be there; their provider is looked up by IP.
#            For each IP the provider network (ASN) is stored as well, so a new
#            IP from the same provider is refused too. Stored in the project
#            .Renviron as NEWS_HOME_IP / NEWS_HOME_ORG (comma-separated; the
#            IPs are never printed) and as kind 'home' in ops.identities.
# Inputs:    --ip a,b (optional); --db main|test (default main); --yes (skip the "is the VPN off?" question)
# Outputs:   .Renviron entries; rows in ops.identities.
# Run:       Rscript tools/register_home_network.R               (VPN switched off!)
#            Rscript tools/register_home_network.R --ip <ip>,<ip> (in your own terminal, not in a chat)
# ==============================================================================

source(here::here("core", "load.R"))
project_load()

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name) if (name %in% args) args[which(args == name) + 1] else NA_character_
target <- if (is.na(arg_value("--db"))) "main" else arg_value("--db")

register_home <- function() {
  s <- config_read_settings()
  given <- vpn_split(arg_value("--ip"))
  given <- given[!is.na(given)]
  if (length(given)) {
    bad <- given[!grepl("^[0-9.]+$|^[0-9a-fA-F:]+$", given)]
    if (length(bad)) stop(length(bad), " value(s) after --ip are not IP addresses.")
    service_for <- function(ip) sub("/json$", paste0("/", ip, "/json"), s$identity$lookup_service)
    found <- lapply(given, function(ip) vpn_lookup(service_for(ip), s$identity$lookup_timeout_seconds))
  } else {
    if (!"--yes" %in% args) {
      cat("Make sure the VPN is OFF. Continue? [y/N] ")
      input <- file("stdin")
      answer <- readLines(input, n = 1)
      close(input)
      if (!tolower(trimws(answer)) %in% c("y", "yes")) stop("Cancelled.")
    }
    found <- list(vpn_lookup(s$identity$lookup_service, s$identity$lookup_timeout_seconds))
  }
  failed <- !vapply(found, function(l) isTRUE(l$ok), TRUE)
  if (any(failed)) stop("The lookup failed for ", sum(failed), " IP(s): ", found[failed][[1]]$error, ". Nothing was registered.")
  ips <- vapply(found, `[[`, "", "ip"); orgs <- vapply(found, `[[`, "", "org")

  con <- db_connect("owner", target)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  db_transaction(con, {
    for (l in found) {
      DBI::dbExecute(con, "
        INSERT INTO ops.identities (ip_address, kind, provider, country, first_seen_at, last_seen_at, notes)
        VALUES ($1::inet, 'home', $2, $3, now(), now(), 'registered by tools/register_home_network.R')
        ON CONFLICT (ip_address) DO UPDATE SET kind = 'home', last_seen_at = now()",
        params = list(l$ip, l$org, l$country))
    }
  })
  renviron <- here::here(".Renviron")
  lines <- vpn_home_lines(readLines(renviron, warn = FALSE), ips, orgs)
  tmp <- paste0(renviron, ".tmp")
  writeLines(lines, tmp)
  Sys.chmod(tmp, "600")
  file.rename(tmp, renviron)
  n_ip <- length(vpn_split(sub("^NEWS_HOME_IP=", "", grep("^NEWS_HOME_IP=", lines, value = TRUE))))
  cat(sprintf("Registered %d IP(s); provider network(s) %s. Home networks now: %d IP(s). The IPs are in .Renviron and not shown here.\n",
              length(ips), paste(unique(vpn_asn(orgs)), collapse = ", "), n_ip))
}

status <- tryCatch({ register_home(); 0L }, error = function(e) { message(conditionMessage(e)); 1L })
quit(save = "no", status = status)
