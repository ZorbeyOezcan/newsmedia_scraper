# Everything the dashboard reads or starts goes through the functions in this file.
#
# The tabs never query the database or call job scripts themselves (CLAUDE.md §5.1,
# rule 4), so connecting the real data later means replacing the bodies below and
# keeping the signatures.
#
# STATUS 2026-12-05: PLACEHOLDER. No database or job exists yet, so these functions
# return fixed data that reflects the real state of the thesis corpus (45 outlets,
# links collected for 2025-01-01 to 2025-02-23). Each function says what will
# replace it.
#
# Side effects: none today. Later: database reads (read-only user) and, for
# app_start_links_job(), starting a background process.

#' Outlets that the links job can collect, sorted by domain.
#'
#' Later: active outlets from config/outlets.yaml (TODO ARCH-7), as synced into the
#' database's outlet table (DB-2).
#' @return character vector of full domains ("spiegel.de").
app_outlets <- function() {
  # PLACEHOLDER: the 45 outlets of the thesis corpus (CLAUDE.md §1).
  sort(c(
    "abendzeitung-muenchen.de", "augsburger-allgemeine.de", "badische-zeitung.de",
    "berliner-kurier.de", "berliner-zeitung.de", "bild.de", "bnn.de",
    "businessinsider.de", "derwesten.de", "echo24.de", "epochtimes.de", "fnp.de",
    "fr.de", "heidelberg24.de", "heise.de", "karlsruhe-insider.de",
    "kreiszeitung.de", "manager-magazin.de", "mopo.de", "n-tv.de", "ndr.de",
    "news.de", "newsflash24.de", "nordkurier.de", "noz.de", "presseportal.de",
    "rollingstone.de", "rp-online.de", "rtl.de", "ruhr24.de", "schwaebische.de",
    "shz.de", "spiegel.de", "swp.de", "swr.de", "t3n.de", "tag24.de",
    "tagesspiegel.de", "taz.de", "volksstimme.de", "wa.de", "watson.de", "welt.de",
    "wz.de", "zeit.de"
  ))
}

#' Finished link-collection runs: which outlet was collected for which days.
#'
#' Later: a dashboard view over the runs and links tables (DB-6), one row per
#' outlet and finished links run.
#' @return data.frame(outlet, from, to) with Date columns.
app_link_runs <- function() {
  # PLACEHOLDER: the thesis crawl, one window for every outlet.
  outlets <- app_outlets()
  data.frame(
    outlet = outlets,
    from   = as.Date("2025-01-01"),
    to     = as.Date("2025-02-23")
  )
}

#' For each outlet, how many days of [from, to] already have collected links.
#'
#' Later: computed in the database from the same view as app_link_runs().
#' @param from,to Date, inclusive calendar days (Europe/Berlin).
#' @param outlets character vector of domains.
#' @return data.frame(outlet, days_requested, days_collected).
app_link_coverage <- function(from, to, outlets) {
  wanted <- seq(from, to, by = "day")
  runs <- app_link_runs()
  collected <- vapply(outlets, function(o) {
    r <- runs[runs$outlet == o, , drop = FALSE]
    if (nrow(r) == 0) return(0L)
    days <- unique(do.call(c, Map(function(a, b) seq(a, b, by = "day"), r$from, r$to)))
    sum(wanted %in% days)
  }, integer(1))
  data.frame(
    outlet = outlets,
    days_requested = length(wanted),
    days_collected = unname(collected)
  )
}

#' First and last day that has collected links, over all outlets.
#'
#' Later: from the same view as app_link_runs().
#' @return list(first = Date or NA, last = Date or NA, outlets = integer).
app_link_collection_summary <- function() {
  runs <- app_link_runs()
  if (nrow(runs) == 0) return(list(first = as.Date(NA), last = as.Date(NA), outlets = 0L))
  list(first = min(runs$from), last = max(runs$to), outlets = length(unique(runs$outlet)))
}

#' Connection state shown in the tab bar.
#'
#' Later: a database ping through core/ (ARCH-6) and the last VPN check (CORE-4).
#' @return list(database = list(state, label), vpn = list(state, label)); states
#'   are the status names in app/components.R.
app_system_status <- function() {
  # PLACEHOLDER: nothing is connected in the design preview.
  list(
    database = list(state = "neutral", label = "Database not connected"),
    vpn      = list(state = "neutral", label = "VPN not checked")
  )
}

#' Start a links job.
#'
#' Later (TODO APP-4): record the run (CORE-1) and start `jobs/run_links.R` as a
#' separate background process wrapped in `caffeinate`, so it keeps running when
#' the dashboard closes; return the run id.
#' @param from,to Date. @param outlets character vector of domains.
#' @return list(started = logical, run_id = character or NA, command = character).
app_start_links_job <- function(from, to, outlets) {
  command <- paste(
    "Rscript jobs/run_links.R",
    "--from", app_fmt_date(from),
    "--to", app_fmt_date(to),
    if (setequal(outlets, app_outlets())) "--outlets all"
    else paste("--outlets", paste(outlets, collapse = ","))
  )
  # PLACEHOLDER: nothing is started in the design preview.
  list(started = FALSE, run_id = NA_character_, command = command)
}
