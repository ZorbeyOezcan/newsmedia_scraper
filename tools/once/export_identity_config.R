# ==============================================================================
# tools/export_identity_config.R: user agents and header material into config/
# ==============================================================================
#
# Purpose:   One-off export (TODO ARCH-7, CORE-5) of the browser identity
#            material of the old code into readable files in git:
#              config/user_agents.yaml   pool articles: the 100 user agents of
#                                        old 01_init.R (user_agents.rds, A-04);
#                                        pools links / links_retry: the 5 + 5
#                                        fixed user agents of Phase 2 (L-21)
#              config/http_headers.yaml  Accept / Accept-Language /
#                                        Accept-Encoding variants per browser
#                                        and the static headers (A-05, A-10)
#            Browser, OS and mobile flag are derived with the rule of old
#            03_identity_manager.R. After the export the files are edited by
#            hand; core/config.R syncs the user agents into config.user_agents.
# Inputs:    read-only: data/get_articles_data/config/{user_agents,header_params}.rds,
#            old_codebase/R/get_links/{02_urlset_scraper,03_urlset_scraper_post_processing}.Rmd
# Outputs:   config/user_agents.yaml, config/http_headers.yaml (overwritten)
# Run:       Rscript tools/once/export_identity_config.R [--overwrite]
# Status:    ONE-TIME TOOL (ran 2026-12-06, ARCH-7; moved to tools/once/ on 2026-12-12).
#            http_headers.yaml has been edited by hand since (decodable_encodings, ART-9):
#            it refuses while the files exist unless --overwrite.
# ==============================================================================

source(here::here("core", "load.R"))
project_load()

export_identity_config <- function() {
  targets <- here::here("config", c("user_agents.yaml", "http_headers.yaml"))
  if (any(file.exists(targets)) && !"--overwrite" %in% commandArgs(trailingOnly = TRUE)) {
    stop("config/user_agents.yaml and http_headers.yaml exist and are edited by hand since 2026-12-06; use --overwrite if you really mean it.")
  }
  ua_rds <- readRDS(here::here("data", "get_articles_data", "config", "user_agents.rds"))
  hp     <- readRDS(here::here("data", "get_articles_data", "config", "header_params.rds"))
  rmd_ua <- function(file, var) {
    lines <- readLines(here::here("old_codebase", "R", "get_links", file), warn = FALSE, encoding = "UTF-8")
    hit <- regmatches(lines, regexec(paste0("^", var, "_([0-9]+) <- \"([^\"]+)\""), lines))
    hit <- hit[lengths(hit) > 0]
    data.frame(index = as.integer(vapply(hit, `[`, "", 2)), ua = vapply(hit, `[`, "", 3), stringsAsFactors = FALSE)
  }
  links_ua <- rmd_ua("02_urlset_scraper.Rmd", "global_user_agent_profile")
  retry_ua <- rmd_ua("03_urlset_scraper_post_processing.Rmd", "step_3_user_agent")
  stopifnot(nrow(ua_rds) == 100, nrow(links_ua) == 5, nrow(retry_ua) == 5)

  entry <- function(pool, index, ua) list(
    pool = pool, index = as.integer(index), user_agent = ua,
    browser = http_browser_of(ua), os = http_os_of(ua), is_mobile = http_is_mobile(ua))
  agents <- c(
    lapply(seq_len(nrow(ua_rds)), function(i) entry("articles", ua_rds$user_agent_id[i], ua_rds$user_agent_string[i])),
    lapply(seq_len(nrow(links_ua)), function(i) entry("links", links_ua$index[i], links_ua$ua[i])),
    lapply(seq_len(nrow(retry_ua)), function(i) entry("links_retry", retry_ua$index[i], retry_ua$ua[i])))

  header <- function(title, lines) c(
    sprintf("# config/%s", title),
    sprintf("# Exported %s by tools/export_identity_config.R from the thesis code and data; edit by hand from now on.", format(Sys.Date())),
    lines, "")
  writeLines(c(
    header("user_agents.yaml: every User-Agent the scraper may send", c(
      "# Pools: articles = the 100 browser user agents of the thesis (old user_agents.rds, A-04; 10 are drawn per run);",
      "# links = the 5 user agents of the Phase 2 crawl, rotated per pass; links_retry = the 5 of the retry pass (L-21).",
      "# index = the old user_agent_id (keeps the old request logs comparable). Never reuse an index for a different string.")),
    yaml::as.yaml(list(user_agents = agents), indent.mapping.sequence = TRUE)),
    here::here("config", "user_agents.yaml"), useBytes = TRUE)

  as_named <- function(x) lapply(x, function(v) as.character(v))
  headers <- list(
    accept = as_named(hp$accept),
    accept_language = as_named(hp$accept_language),
    accept_encoding = as_named(hp$accept_encoding),
    cross_site_referer = as_named(hp$cross_site_referer),
    static = list(upgrade_insecure_requests = "1", sec_fetch_dest = "document", sec_fetch_mode = "navigate",
                  sec_fetch_site_same = "same-site", sec_fetch_site_cross = "cross-site"))
  writeLines(c(
    header("http_headers.yaml: header variants matched to the browser of a session (A-05, A-10)", c(
      "# A session picks one Accept and one Accept-Language whose name contains its browser (any if none matches),",
      "# and an Accept-Encoding with br for Chrome/Edge. The homepage (same-site referer) per outlet is in outlets.yaml.",
      "# The old code prepared cross-site referers, Host and Sec-Fetch-Dest/Mode but never sent them (Q-26).")),
    yaml::as.yaml(headers)),
    here::here("config", "http_headers.yaml"), useBytes = TRUE)
  cat(sprintf("Wrote %d user agents (%s) and the header variants.\n", length(agents),
              paste(names(table(vapply(agents, `[[`, "", "pool"))), table(vapply(agents, `[[`, "", "pool")), collapse = ", ")))
}

status <- tryCatch({ export_identity_config(); 0L }, error = function(e) { message("Export failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
