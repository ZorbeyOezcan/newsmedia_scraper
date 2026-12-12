# ==============================================================================
# tools/links_preflight.R: is this Mac ready for a long links run? (TODO LINKS-17)
# ==============================================================================
#
# Purpose:   Checks everything that ended earlier links runs or would spoil a
#            long unattended one, before a single request is sent, and prints
#            one flag per check:
#              STOP  the run must not start (another links run holds the
#                    sitemaps, battery, VPN off, no disk space, pending
#                    migrations, ...);
#              WARN  the run can start, but look at this (agents still editing,
#                    uncommitted code, recent blocks of this IP, lid closed on
#                    mains power, a very long window with --with-wayback);
#              OK    checked and fine.
#            With --wait-minutes it waits (polling every 5 minutes) for running
#            links or discovery runs to end instead of stopping at once.
# Inputs:    --from YYYY-MM-DD --to YYYY-MM-DD   the window of the planned run
#            [--with-wayback]        the planned sitemap run does its own Wayback steps (since WB-2
#                                    sitemap runs do not; --no-wayback is still accepted, a no-op)
#            [--wayback]             the planned run is a Wayback run (WB-3): it stops while another
#                                    run reads from archive.org (one archive.org job at a time)
#            [--wait-minutes N]      wait up to N minutes for other links runs (default 0)
#            [--min-disk-gb N]       free disk space needed (default 20)
#            [--out FILE]            also write the flags as Markdown to FILE
#            [--db main|test]
# Outputs:   the flags on the terminal (and in --out); exit status 2 if any
#            STOP flag, 0 otherwise (1 if the check itself failed).
# Side effects: read-only on the database; one request to ipinfo.io (the same
#            lookup as the VPN gate); writes only the --out file.
# Usage:     Rscript tools/links_preflight.R --from 2025-01-01 --to 2026-12-10
#            Rscript tools/links_preflight.R --from 2025-03-01 --to 2025-12-31 --wayback
# ==============================================================================

source(here::here("core", "load.R"))
project_load()

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name, default = NULL) if (name %in% args) args[which(args == name) + 1] else default

#' Text output of a system command, or character() if it fails
preflight_cmd <- function(cmd, cmd_args = character()) {
  if (!nzchar(Sys.which(cmd))) return(character())
  suppressWarnings(tryCatch(system2(cmd, cmd_args, stdout = TRUE, stderr = FALSE), error = function(e) character()))
}

#' Runs of other processes that are still running (ops.runs), with whether their process is alive
preflight_running_runs <- function(con) {
  r <- DBI::dbGetQuery(con, "
    SELECT run_id, kind, pid, host, started_at, heartbeat_at, window_from, window_to, progress->>'phase' AS phase
    FROM ops.runs WHERE status = 'running' ORDER BY run_id")
  if (!nrow(r)) return(cbind(r, alive = logical()))
  here_host <- Sys.info()[["nodename"]]
  r$alive <- vapply(seq_len(nrow(r)), function(i) {
    if (!identical(r$host[i], here_host)) return(TRUE)        # another machine: assume it is alive
    run_process_alive(r$pid[i])
  }, TRUE)
  r
}

#' Active claims on the shared board (TODO.md), other than this task's own
preflight_board_claims <- function(path = here::here("TODO.md")) {
  if (!file.exists(path)) return(character())
  lines <- readLines(path, encoding = "UTF-8", warn = FALSE)
  claims <- grep("^- \\[>\\] \\*\\*", lines, value = TRUE)
  claims <- claims[!grepl("LINKS-17", claims, fixed = TRUE)]
  id <- sub("^- \\[>\\] \\*\\*([A-Z]+-[0-9]+).*$", "\\1", claims)
  who <- sub("^.*claimed: ([^,]+),.*$", "\\1", claims)
  touches_links <- grepl("pipeline/1_links|config/sitemaps|jobs/run_links|core/", claims)
  sprintf("%s (%s)%s", id, ifelse(who == claims, "?", who), ifelse(touches_links, " touches links or shared code", ""))
}

#' Code files changed in the last `minutes` minutes (an agent may still be editing)
preflight_recent_edits <- function(minutes = 15) {
  dirs <- here::here(c("core", "pipeline", "jobs", "config", "database", "tools"))
  f <- list.files(dirs, recursive = TRUE, full.names = TRUE)
  f <- f[grepl("\\.(R|sql|yaml|sh)$", f)]
  m <- file.mtime(f)
  recent <- f[!is.na(m) & m > Sys.time() - minutes * 60 & !grepl("links_(preflight|diagnosis|overnight)", f)]
  sub(paste0("^", here::here(), "/"), "", recent)
}

main <- function() {
  rows <- list()
  flag <- function(level, topic, message) {
    rows[[length(rows) + 1L]] <<- data.frame(level = level, topic = topic, message = message)
    cat(sprintf("[%-4s] %-12s %s\n", level, topic, message))
  }
  from <- suppressWarnings(as.Date(arg_value("--from", NA)))
  to <- suppressWarnings(as.Date(arg_value("--to", NA)))
  db <- arg_value("--db", "main")
  wayback <- "--with-wayback" %in% args || "--wayback" %in% args   # WB-2: sitemap runs without the Wayback steps
  wayback_run <- "--wayback" %in% args
  wait_minutes <- as.numeric(arg_value("--wait-minutes", "0"))
  min_disk <- as.numeric(arg_value("--min-disk-gb", "20"))
  s <- config_read_settings()
  cat(sprintf("Preflight for a %s %s to %s (%s), %s\n", if (wayback_run) "Wayback run" else "links run", from, to,
              if (wayback_run) "archive.org only" else if (wayback) "with the Wayback steps" else "without the Wayback steps",
              format(Sys.time(), "%Y-%m-%d %H:%M")))

  # 1. The window
  if (is.na(from) || is.na(to) || from > to) {
    flag("STOP", "window", "--from and --to must be dates (YYYY-MM-DD) with from <= to")
  } else {
    days <- as.integer(to - from) + 1L
    flag("OK", "window", sprintf("%d days (%s to %s)", days, from, to))
    if (to >= Sys.Date()) {
      flag("WARN", "window", "the window reaches today: today's sitemap files are still growing, so the newest days look incomplete. End it yesterday.")
    }
    if (wayback && !wayback_run && days > 90) {
      flag("WARN", "wayback", sprintf(paste(
        "a %d-day window with the Wayback steps may not finish overnight: the re-check reads every archived version of every",
        "out-of-range sitemap file, at most 20 Wayback requests a minute (run 166, 10 months: 5.5 h, then archive.org said 429).",
        "Lookups left open are finished later by a Wayback pass: Rscript jobs/run_links.R --wayback-of <run> (LINKS-18)."), days))
    }
  }

  # 2. The database
  con <- tryCatch(db_connect("writer", db), error = function(e) e)
  if (inherits(con, "error")) {
    flag("STOP", "database", paste("cannot connect:", conditionMessage(con), "(is PostgreSQL running? brew services start postgresql@18)"))
    con <- NULL
  } else {
    on.exit(DBI::dbDisconnect(con), add = TRUE)
    flag("OK", "database", sprintf("connected to %s as writer", db))
  }
  if (!is.null(con)) {
    owner <- tryCatch(db_connect("owner", db), error = function(e) NULL)
    plan <- if (is.null(owner)) NULL else tryCatch(db_migration_plan(owner, create_bookkeeping = FALSE), error = function(e) NULL)
    if (!is.null(owner)) DBI::dbDisconnect(owner)
    if (is.null(plan)) {
      flag("WARN", "migrations", "could not read the migration state; run Rscript tools/db_check.R")
    } else if (nrow(plan$pending)) {
      flag("STOP", "migrations", sprintf("pending schema files: %s. Apply them first: Rscript tools/db_migrate.R --db %s",
                                         paste(plan$pending$filename, collapse = ", "), db))
    } else if (any(plan$views$status != "unchanged")) {
      flag("STOP", "migrations", sprintf("view files not applied: %s. Apply them first: Rscript tools/db_migrate.R --db %s",
                                         paste(plan$views$filename[plan$views$status != "unchanged"], collapse = ", "), db))
    } else {
      flag("OK", "migrations", "every schema and view file is applied")
    }

    # 3a. One archive.org job at a time (WB-3): a Wayback pass, a run with its Wayback steps, a WB-6 save
    if (wayback) {
      ab <- tryCatch(wayback_busy(con), error = function(e) NULL)
      if (is.null(ab)) flag("WARN", "archive.org", "could not check for other runs reading from archive.org")
      else if (nrow(ab)) flag("STOP", "archive.org", sprintf(
        "run %s (%s) reads from the Wayback Machine now: one archive.org job at a time (two double the rate, archive.org answers 429)",
        ab$run_id[1], ab$label[1]))
      else flag("OK", "archive.org", "no other run reads from the Wayback Machine")
    }

    # 3. Other runs: a second links run skips every sitemap another run holds (sitemap_busy)
    waited <- 0
    repeat {
      rr <- preflight_running_runs(con)
      busy <- rr[rr$alive & rr$kind %in% c("links", "discovery"), ]
      if (!nrow(busy) || waited >= wait_minutes) break
      cat(sprintf("  waiting for run %s (%s, phase %s) to end: %d of %d minutes waited\n",
                  paste(busy$run_id, collapse = ", "), paste(busy$kind, collapse = ", "),
                  paste(ifelse(is.na(busy$phase), "?", busy$phase), collapse = ", "), as.integer(waited), as.integer(wait_minutes)))
      Sys.sleep(300); waited <- waited + 5
    }
    for (i in seq_len(nrow(busy))) {
      phase <- ifelse(is.na(busy$phase[i]), "?", busy$phase[i])
      flag("STOP", "other run", if (busy$kind[i] == "links") sprintf(paste(
        "links run %s (%s to %s, phase %s, pid %s) is still running: the new run would skip every sitemap it holds.",
        "Wait for it (--wait-minutes), or stop it with: kill %s (the next job marks it crashed and frees its sitemaps)."),
        busy$run_id[i], busy$window_from[i], busy$window_to[i], phase, busy$pid[i], busy$pid[i]) else sprintf(paste(
        "discovery run %s (pid %s) is still sending requests to the outlets (an agent's, usually a few minutes):",
        "wait for it (--wait-minutes)."), busy$run_id[i], busy$pid[i]))
    }
    other <- rr[rr$alive & !rr$kind %in% c("links", "discovery"), ]
    for (i in seq_len(nrow(other))) {
      flag(if (other$kind[i] == "backup") "OK" else "WARN", "other run",
           sprintf("%s run %s is running (pid %s)%s", other$kind[i], other$run_id[i], other$pid[i],
                   if (other$kind[i] == "backup") ": fine, it only reads the database" else ": it shares the VPN and may hit the same outlets"))
    }
    dead <- rr[!rr$alive, ]
    for (i in seq_len(nrow(dead))) {
      flag("WARN", "other run", sprintf("%s run %s says running but its process %s is gone: the next job marks it crashed",
                                        dead$kind[i], dead$run_id[i], dead$pid[i]))
    }
    if (!nrow(busy) && !nrow(other) && !nrow(dead)) flag("OK", "other run", "no other run is running")
  }

  # 4. Test suites share newsmedia_test; harmless for a run on main, but agents may still be working
  tests <- grep("test_dir|test_file|testthat", preflight_cmd("ps", c("-Ao", "command")), value = TRUE)
  tests <- tests[!grepl("grep", tests, fixed = TRUE)]
  if (length(tests)) flag("WARN", "agents", sprintf("%d test process(es) running: an agent is still working", length(tests)))

  # 5. Power, lid, sleep (runs 162 and 164 died in clamshell sleep on battery)
  power <- run_power_source()
  batt <- preflight_cmd("pmset", c("-g", "batt"))
  pct <- regmatches(batt, regexpr("[0-9]+%", batt))
  if (identical(power, "battery")) {
    flag("STOP", "power", sprintf("on battery (%s): plug the Mac in", paste(pct, collapse = "")))
  } else if (identical(power, "ac")) {
    flag("OK", "power", sprintf("on mains power (battery %s)", paste(pct, collapse = "")))
  } else {
    flag("WARN", "power", "power source unknown")
  }
  lid <- grep("AppleClamshellState", preflight_cmd("ioreg", c("-r", "-k", "AppleClamshellState", "-d", "1")), value = TRUE)
  if (length(lid) && any(grepl("Yes", lid, fixed = TRUE))) {
    flag("WARN", "lid", "the lid is closed: only safe with an external display attached. Keep it open for the night.")
  } else if (length(lid)) {
    flag("OK", "lid", "the lid is open (keep it open)")
  }
  pm <- preflight_cmd("pmset", "-g")
  if (any(grepl("lowpowermode\\s+1", pm))) flag("WARN", "power", "Low Power Mode is on: turn it off for the night")
  if (!nzchar(Sys.which("caffeinate"))) flag("WARN", "sleep", "caffeinate not found: nothing keeps the Mac awake")

  # 6. Disk space
  free <- run_disk_free_gb(here::here("data"))
  if (is.na(free)) {
    flag("WARN", "disk", "free disk space unknown")
  } else if (free < min_disk) {
    flag("STOP", "disk", sprintf("%.0f GB free, at least %s GB wanted (sitemap XML, spool, a ~550 MB backup after the run)", free, min_disk))
  } else {
    flag("OK", "disk", sprintf("%.0f GB free", free))
  }

  # 7. VPN: the same lookup as the run's gate
  l <- vpn_lookup()
  home <- vpn_home()
  if (!isTRUE(l$ok)) {
    flag("STOP", "vpn", paste("the IP lookup failed:", l$error, "(no internet, or the VPN is reconnecting)"))
  } else if (!is.null(home) && vpn_is_home(home, l$ip, l$org)) {
    flag("STOP", "vpn", sprintf("this is a registered home network (%s, %s): switch the VPN on", l$ip, l$org))
  } else {
    flag("OK", "vpn", sprintf("%s, %s, %s", l$ip, l$org, l$country))
    if (is.null(home)) flag("WARN", "vpn", "no home network registered: the gate cannot tell the VPN from home (tools/register_home_network.R)")
    if (!is.null(con)) {
      days <- s$identity$warn_if_blocked_within_days %||% 7
      rb <- tryCatch(block_recent(con, l$ip, NULL, days), error = function(e) NULL)
      if (!is.null(rb) && nrow(rb)) {
        flag("WARN", "vpn", sprintf("this IP was blocked in the last %s days by: %s. Consider another VPN server.", days,
                                    paste(sprintf("%s (%s x%s)", rb$domain, rb$kind, rb$n), collapse = ", ")))
      }
      last <- tryCatch(DBI::dbGetQuery(con, "
        SELECT r.run_id, host(i.ip_address) AS ip FROM ops.runs r JOIN ops.identity_checks i USING (run_id)
        WHERE r.kind = 'links' AND i.ip_address IS NOT NULL ORDER BY i.checked_at DESC LIMIT 1"), error = function(e) NULL)
      if (!is.null(last) && nrow(last) && identical(last$ip, l$ip)) {
        flag("WARN", "vpn", sprintf("same IP as links run %s: zeit.de answered 403 to earlier runs; a fresh server may help", last$run_id))
      }
    }
  }

  # 8. Config files parse (a broken YAML ends the run at its first step)
  for (f in c("outlets.yaml", "sitemaps.yaml", "settings.yaml", file.path("rules", "sitemap_filters.yaml"))) {
    ok <- tryCatch({ config_read_yaml(here::here("config", f)); TRUE }, error = function(e) conditionMessage(e))
    if (!isTRUE(ok)) flag("STOP", "config", sprintf("config/%s does not parse: %s", f, ok))
  }

  # 9. Code state: agents still editing, uncommitted code
  recent <- preflight_recent_edits(15)
  if (length(recent)) {
    flag("WARN", "agents", sprintf("code changed in the last 15 minutes (an agent may still be editing): %s",
                                   paste(utils::head(recent, 8), collapse = ", ")))
  } else {
    flag("OK", "agents", "no code file changed in the last 15 minutes")
  }
  claims <- preflight_board_claims()
  if (length(claims)) {
    flag("WARN", "agents", sprintf("active claims on TODO.md: %s. Make sure those agents have finished.", paste(claims, collapse = "; ")))
  }
  dirty <- preflight_cmd("git", c("-C", here::here(), "status", "--porcelain"))
  if (length(dirty)) {
    flag("WARN", "git", sprintf(paste("%d uncommitted file(s): the run records git_dirty = TRUE, so its exact code is not in git.",
                                      "Fine for a test run; commit before runs you want to cite."), length(dirty)))
  }

  # 10. Leftovers that the run cleans up itself
  spool <- list.files(here::here(s$buffer$spool_dir), pattern = "^[0-9]+\\.sqlite$")
  if (length(spool) && !is.null(con)) {
    ids <- as.numeric(sub("\\.sqlite$", "", spool))
    st <- DBI::dbGetQuery(con, "SELECT run_id, status FROM ops.runs WHERE run_id = ANY($1::bigint[])",
                          params = list(paste0("{", paste(ids, collapse = ","), "}")))
    left <- st$run_id[st$status != "running"]
    if (length(left)) flag("OK", "spool", sprintf("%d leftover buffer(s) of ended runs: the next run reconciles them", length(left)))
  }

  out <- do.call(rbind, rows)
  path <- arg_value("--out")
  if (!is.null(path)) {
    md <- c(sprintf("# Preflight %s", format(Sys.time(), "%Y-%m-%d %H:%M")), "",
            sprintf("Window %s to %s, %s.", from, to, if (wayback) "with the Wayback steps" else "without the Wayback steps"), "",
            "| | Check | Result |", "|---|---|---|",
            sprintf("| %s | %s | %s |", out$level, out$topic, gsub("|", "/", out$message, fixed = TRUE)))
    writeLines(md, path, useBytes = TRUE)
  }
  n_stop <- sum(out$level == "STOP"); n_warn <- sum(out$level == "WARN")
  cat(sprintf("\nPreflight: %d STOP, %d WARN.%s\n", n_stop, n_warn,
              if (n_stop) " The run must not start until every STOP is fixed." else ""))
  if (n_stop) 2L else 0L
}

status <- tryCatch(main(), error = function(e) { message("Preflight failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
