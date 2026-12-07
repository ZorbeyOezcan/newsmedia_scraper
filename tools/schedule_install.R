# ==============================================================================
# tools/schedule_install.R: turn config/schedules.yaml into launchd jobs (TODO AUTO-3)
# ==============================================================================
#
# Purpose:   For every ENABLED schedule, a launchd agent
#            ~/Library/LaunchAgents/com.newsmedia.<name>.plist that runs
#              Rscript jobs/run_scheduled.R --name <name>
#            from the project folder at the given calendar time, with its log in
#            data/logs/schedules/<name>.log. Disabled entries are unloaded and
#            their plist removed. Without --install nothing is changed: the
#            plists and the launchctl commands are only printed.
# Inputs:    config/schedules.yaml; --install to write and load; --remove-all to unload every newsmedia agent.
# Outputs:   plist files in ~/Library/LaunchAgents (with --install).
# Run:       Rscript tools/schedule_install.R            (show what would be installed)
#            Rscript tools/schedule_install.R --install  (Zorbey, after choosing the schedules)
# ==============================================================================

source(here::here("core", "load.R"))
project_load()

#' The launchd plist of one schedule
schedule_plist <- function(entry, root = here::here()) {
  label <- paste0("com.newsmedia.", entry$name)
  keys <- c(day = "Day", weekday = "Weekday", hour = "Hour", minute = "Minute")
  cal <- paste0(vapply(names(entry$when), function(k) sprintf("      <key>%s</key><integer>%d</integer>", keys[[k]], as.integer(entry$when[[k]])), ""),
                collapse = "\n")
  log <- file.path(root, "data", "logs", "schedules", paste0(entry$name, ".log"))
  esc <- function(x) gsub("&", "&amp;", gsub("<", "&lt;", x))
  c('<?xml version="1.0" encoding="UTF-8"?>',
    '<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">',
    '<plist version="1.0">', "<dict>",
    sprintf("  <key>Label</key><string>%s</string>", label),
    "  <key>ProgramArguments</key>", "  <array>",
    sprintf("    <string>%s</string>", esc(file.path(R.home("bin"), "Rscript"))),
    sprintf("    <string>%s</string>", esc(file.path(root, "jobs", "run_scheduled.R"))),
    "    <string>--name</string>", sprintf("    <string>%s</string>", entry$name),
    "  </array>",
    sprintf("  <key>WorkingDirectory</key><string>%s</string>", esc(root)),
    # launchd starts jobs without a locale; R then misreads UTF-8 files (config, parsers)
    "  <key>EnvironmentVariables</key>", "  <dict>",
    "    <key>LANG</key><string>en_GB.UTF-8</string>", "    <key>LC_ALL</key><string>en_GB.UTF-8</string>",
    "  </dict>",
    "  <key>StartCalendarInterval</key>", "  <dict>", cal, "  </dict>",
    sprintf("  <key>StandardOutPath</key><string>%s</string>", esc(log)),
    sprintf("  <key>StandardErrorPath</key><string>%s</string>", esc(log)),
    "</dict>", "</plist>")
}

install_schedules <- function(install = FALSE, remove_all = FALSE) {
  sch <- config_read_yaml(here::here("config", "schedules.yaml"))$schedules
  names_ok <- vapply(sch, function(x) grepl("^[A-Za-z0-9_]+$", x$name) && x$job %in% names(launch_jobs()), TRUE)
  if (!all(names_ok)) stop("Invalid schedule name or job in config/schedules.yaml")
  agents <- file.path(Sys.getenv("HOME"), "Library", "LaunchAgents")
  uid <- system("id -u", intern = TRUE)
  for (x in sch) {
    path <- file.path(agents, sprintf("com.newsmedia.%s.plist", x$name))
    on <- isTRUE(x$enabled) && !remove_all
    if (on) launch_command(x$job, list())                     # stops on an unknown job
    if (!install) {
      cat(sprintf("\n== %s (%s): %s\n", x$name, x$job, if (on) paste("would install", path) else "disabled, nothing to install"))
      if (on) { cat(schedule_plist(x), sep = "\n"); cat(sprintf("launchctl bootstrap gui/%s %s\n", uid, path)) }
      next
    }
    if (file.exists(path)) {
      system2("launchctl", c("bootout", sprintf("gui/%s", uid), path), stdout = FALSE, stderr = FALSE)
      file.remove(path)
    }
    if (on) {
      dir.create(here::here("data", "logs", "schedules"), recursive = TRUE, showWarnings = FALSE)
      writeLines(schedule_plist(x), path)
      st <- system2("launchctl", c("bootstrap", sprintf("gui/%s", uid), path))
      cat(sprintf("%s installed (%s)%s\n", x$name, path, if (st != 0) " but launchctl reported an error" else ""))
    } else cat(sprintf("%s: not installed (disabled)\n", x$name))
  }
}

args <- commandArgs(trailingOnly = TRUE)
status <- tryCatch({ install_schedules("--install" %in% args || "--remove-all" %in% args, "--remove-all" %in% args); 0L },
                   error = function(e) { message("Failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
