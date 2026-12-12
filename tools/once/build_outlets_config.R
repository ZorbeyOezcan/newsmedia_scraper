# ==============================================================================
# tools/build_outlets_config.R: build config/outlets.yaml and config/sitemaps.yaml
# ==============================================================================
#
# Purpose:   One-off generator (TODO ARCH-7) of the outlet registry from what
#            the project already knows. After it ran, the two YAML files are
#            the source of truth and are edited by hand; core/config.R copies
#            them into config.outlets / config.sitemaps / config.parsers.
#            Every outlet is listed: every domain paperboy has a parser for
#            (config/parsers/paperboy/UPSTREAM.yaml), the Phase 1 outlets and
#            the thesis outlets. Per outlet:
#            - available_for_scraping + reason: fixed, from the Phase 1 check
#              (p1_excluded_sitemaps.csv, p1_debug_sitemap_data.csv,
#              sitemap_scraper_clean_sitemaps.csv; Zorbey 2026-12-05: "this
#              information won't change");
#            - in_thesis and a thesis note (the 45 outlets of the paper);
#            - the parsing rule (thesis_2025 > paperboy > none);
#            - the profile from Zorbey's domains_overview.csv.
# Inputs:    --profiles <path to domains_overview.csv> (required; ';'-separated)
#            --dry-run   print the summary, write nothing
#            Read-only: data/get_links_data/01_sitemap_scraper_data/*,
#            data/get_articles_data/input/{input.rds,all_links_filtered_by_date.rds},
#            data/get_articles_data/config/{header_params.rds,paperboy_git/README.md},
#            config/parsers/paperboy/UPSTREAM.yaml, config/parsers/thesis_2025/MANIFEST.yaml
# Outputs:   config/outlets.yaml, config/sitemaps.yaml (overwritten)
# Run:       Rscript tools/once/build_outlets_config.R --profiles <csv> [--dry-run] [--overwrite]
# Status:    ONE-TIME TOOL (ran 2026-12-06; moved to tools/once/ on 2026-12-12).
#            Both files have been edited by hand since (sitemap adoptions of LINKS-7/9/12,
#            outlet decisions): a re-run would erase that, so it refuses to write while
#            they exist unless --overwrite is given. Kept for the record (how the registry began).
# ==============================================================================

suppressPackageStartupMessages(library(data.table))
source(here::here("core", "load.R"))
project_load()

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name) if (name %in% args) args[which(args == name) + 1] else NA_character_
profiles_csv <- arg_value("--profiles")
dry_run      <- "--dry-run" %in% args
overwrite    <- "--overwrite" %in% args

p1_dir      <- here::here("data", "get_links_data", "01_sitemap_scraper_data")
phase1_date <- "2025-06-01"

# The manual list in old_codebase/R/get_links/01_sitemap_scraper.Rmd (Step 6.4).
js_driven   <- c("dnn.de", "express.de", "focus.de", "haz.de", "ksta.de", "lvz.de", "maz-online.de",
                 "ostsee-zeitung.de", "rbb24.de", "rnd.de", "ruhrnachrichten.de", "saechsische.de")
broadcaster <- c("deutschlandfunk.de", "deutschlandfunkkultur.de", "kabeleins.de", "prosieben.de", "vox.de")

# Phase 3 removals (thesis data, December 2025), with what the old code records.
removed_notes <- c(
  "faz.net"        = paste("Removed from all thesis files in December 2025 (one-off script); recorded reason: every article was behind the paywall.",
                           "Parser check 2026-12-05: the thesis parser fails with an error ('a character vector argument expected') on all 10 stored sample pages, free ones included,",
                           "while today's paperboy parser finds date and text on all 10; the 'all paywalled' finding may come from the broken parser."),
  "freiepresse.de" = paste("Removed from all thesis files in December 2025 (one-off script, parse_error_analysis_freiepresse.R); recorded reason: 'all paywalled'.",
                           "Parser check 2026-12-05: the thesis parser fails with a JSON error on all 10 stored sample pages, free ones included,",
                           "while today's paperboy parser finds date and text on all 10; the 'all paywalled' finding may come from the broken parser."),
  "br.de"          = "Removed in December 2025: its pages were not articles (parse_error_analysis_br.R: 'All Trash, can be deleted'); 2 rows in discarded.rds.",
  "mdr.de"         = "Removed in December 2025 by the exclusion rules (index pages, 12_data_cleaner.R); 11 rows in discarded.rds.",
  "wiwo.de"        = "Removed in December 2025; 29 rows in discarded.rds. The old code does not record why (Zorbey: please fill in)."
)
leftovers <- c("frankenpost.de", "stuttgarter-zeitung.de", "swr3.de")  # in the thesis data, not in the paper's 45

build <- function() {
  if (is.na(profiles_csv) || !file.exists(profiles_csv)) stop("--profiles <domains_overview.csv> is required")

  # ---- sources ------------------------------------------------------------
  upstream <- config_read_yaml(here::here("config", "parsers", "paperboy", "UPSTREAM.yaml"))
  thesis   <- config_read_yaml(here::here("config", "parsers", "thesis_2025", "MANIFEST.yaml"))
  old_readme <- articles_paperboy_readme_table(here::here("data", "get_articles_data", "config", "paperboy_git", "README.md"))
  phase1 <- unique(old_readme$domain[grepl("\\.de|postillion|finanzen|faz", old_readme$domain, ignore.case = TRUE)])
  phase1[phase1 == "abendzeitung-muenchen.de.de"] <- "abendzeitung-muenchen.de"  # README typo, fixed in Phase 1
  phase1 <- unique(phase1)

  clean_sm <- fread(file.path(p1_dir, "sitemap_scraper_clean_sitemaps.csv"))
  excl     <- fread(file.path(p1_dir, "p1_excluded_sitemaps.csv"))
  debug    <- fread(file.path(p1_dir, "p1_debug_sitemap_data.csv"))
  p1_all   <- fread(file.path(p1_dir, "p1_all_sitemaps.csv"), select = c("domain_url", "sitemap_URL", "sitemap_check"))
  thesis_links  <- unique(readRDS(here::here("data", "get_articles_data", "input", "all_links_filtered_by_date.rds"))$domain_url)
  thesis_input  <- unique(readRDS(here::here("data", "get_articles_data", "input", "input.rds"))$domain)
  thesis45      <- setdiff(thesis_input, leftovers)
  homepages     <- readRDS(here::here("data", "get_articles_data", "config", "header_params.rds"))$same_site_referer
  profiles      <- fread(profiles_csv, sep = ";", encoding = "UTF-8", colClasses = "character")
  profiles[profiles == ""] <- NA

  # paperboy: domain -> parser (aliases included); parsers without README entry
  # get their domain from the class (mainpost_de -> mainpost.de).
  pb <- rbindlist(lapply(upstream$parsers, function(p) {
    doms <- unlist(p$domains)
    if (length(doms) == 0) {
      if (p$class == "default") return(NULL)
      doms <- sub("_([a-z]+)$", ".\\1", p$class)
      src  <- "paperboy_parser"
    } else src <- "paperboy_readme"
    data.table(domain = doms, paperboy_file = p$file, paperboy_class = articles_paperboy_class(doms),
               readme_status = if (is.null(p$readme_status) || is.na(p$readme_status)) NA_character_ else p$readme_status,
               source = src)
  }))
  no_parser <- rbindlist(lapply(upstream$readme_without_parser, function(r)
    data.table(domain = r$domain, readme_status = r$readme_status, source = "paperboy_readme")))
  thesis_rules <- rbindlist(lapply(thesis$parsers, function(p) data.table(domain = p$domain, clean_name = p$clean_name)))

  domains <- sort(unique(c(pb$domain, no_parser$domain, phase1, thesis_input, thesis_links, profiles$domain)))
  domains <- sub("^www\\.", "", tolower(domains))

  # ---- availability (Phase 1, fixed) ----------------------------------------
  availability <- function(d) {
    if (d %in% clean_sm$domain_url) {
      return(list(available = TRUE, category = NULL, reason = NULL, source = paste0("phase1_", phase1_date)))
    }
    if (d %in% phase1) {
      r  <- unique(excl[domain == d, reason])
      dbg <- unique(debug[domain_url == d, issue])
      src <- paste0("phase1_", phase1_date)
      if (d %in% broadcaster) {
        return(list(available = FALSE, category = "dynamic_website", source = src,
                    reason = "TV or radio channel: carries programmes and podcasts, not articles (excluded as a dynamic website in Phase 1)."))
      }
      if (d %in% js_driven || "entries were filtered as dynamic websites" %in% r) {
        extra <- if ("entries had HTML contents in sitemap and have been filtered" %in% r)
          " Its sitemap URLs returned HTML instead of XML." else " No usable sitemap was found."
        return(list(available = FALSE, category = "dynamic_website", source = src,
                    reason = paste0("JavaScript-driven website: content is not reachable through XML sitemaps ",
                                    "(checked manually with JavaScript disabled and Wappalyzer, Phase 1).", extra)))
      }
      if ("entries had missing sitemap_content and have been removed" %in% r) {
        return(list(available = FALSE, category = "sitemap_not_downloadable", source = src,
                    reason = "A sitemap was found, but its content could not be downloaded (Phase 1)."))
      }
      if ("entries had missing sitemap_URL and have been removed" %in% r) {
        no_robots <- "No valid robots.txt URL found" %in% dbg
        return(list(available = FALSE, category = "no_sitemap_found", source = src,
                    reason = paste0(if (no_robots) "No robots.txt could be reached, and n" else "N",
                                    "o sitemap is declared in robots.txt or found at any of the 42 typical sitemap paths (Phase 1).")))
      }
      stop("Phase 1 outlet without a clean sitemap and without a known reason: ", d)
    }
    if (d %in% no_parser$domain) {
      st <- no_parser[domain == d, readme_status][1]
      return(list(available = FALSE, category = "no_parser", source = "not_checked",
                  reason = sprintf("paperboy lists it as '%s' but has no parser for it.", st)))
    }
    if (grepl("\\.de$", d)) {
      return(list(available = FALSE, category = "not_checked", source = "not_checked",
                  reason = paste0("Parser added to paperboy after the Phase 1 check (", phase1_date, "); sitemaps not checked yet.")))
    }
    list(available = FALSE, category = "not_checked", source = "not_checked",
         reason = "Not in the Phase 1 outlet list (German .de outlets plus faz.net and finanzen.net); sitemaps not checked.")
  }

  # ---- one record per outlet ------------------------------------------------
  drop_na <- function(x) x[!vapply(x, function(v) is.null(v) || (length(v) == 1 && is.na(v)), TRUE)]
  outlets <- lapply(domains, function(d) {
    av <- availability(d)
    in_thesis <- d %in% thesis45
    note <- if (d %in% names(removed_notes)) removed_notes[[d]]
      else if (d %in% leftovers) sprintf("In the thesis data (%s) but not one of the 45 outlets of the paper.",
                                          if (d %in% thesis_input) "links and articles" else "links")
      else if (isTRUE(av$available) && !in_thesis && !(d %in% thesis_links))
        "Sitemaps crawled in Phase 2 (June 2025), but they listed no article dated inside the thesis window (2025-01-01 to 2025-02-23); they probably list only recent articles."
      else NA
    status <- if (in_thesis) "active"
      else if (d %in% names(removed_notes)) "removed"
      else if (isTRUE(av$available)) "paused"
      else "excluded"
    status_reason <- switch(status,
      active   = NA,
      removed  = "Removed from the thesis corpus in December 2025 (see thesis_note).",
      paused   = "Available for scraping but not one of the thesis outlets; set status: active to include it.",
      excluded = paste("Not available for scraping:", av$category))
    p  <- pb[domain == d]
    tr <- thesis_rules[domain == d]
    parser_choice <- if (nrow(tr)) "thesis_2025" else if (nrow(p)) "paperboy" else "none"
    prof <- profiles[domain == d]
    profile <- if (nrow(prof)) drop_na(list(
      publication = prof$publication, publisher = prof$publisher, brand_group = prof$brand_group,
      editorial_unit = prof$editorial_unit, city = prof$city, state = prof$state, region = prof$region,
      political_spectrum = prof$political_spectrum, quality = prof$quality,
      source = paste0(basename(profiles_csv), " (Zorbey, ", format(file.mtime(profiles_csv), "%Y-%m-%d"), ")")))
    else NULL
    hp <- homepages[[d]]
    drop_na(list(
      domain                 = d,
      status                 = status,
      status_reason          = status_reason,
      scrape_links           = status == "active",
      scrape_articles        = status == "active",
      available_for_scraping = av$available,
      unavailable_category   = av$category %||% NA,
      unavailable_reason     = av$reason %||% NA,
      availability_source    = av$source,
      in_thesis              = in_thesis,
      thesis_note            = note,
      homepage_url           = if (is.null(hp)) NA else hp,
      parser = drop_na(list(
        choice                 = parser_choice,
        paperboy_class         = if (nrow(p)) p$paperboy_class[1] else NA,
        paperboy_file          = if (nrow(p)) p$paperboy_file[1] else NA,
        paperboy_readme_status = if (nrow(p)) p$readme_status[1] else if (d %in% no_parser$domain) no_parser[domain == d, readme_status][1] else NA,
        thesis_rule            = if (nrow(tr)) paste0(tr$clean_name[1], ".R") else NA)),
      profile = profile,
      source  = if (nrow(p)) p$source[1] else if (d %in% no_parser$domain) "paperboy_readme" else "phase1",
      notes   = if (d == "abendzeitung-muenchen.de") "paperboy's README listed it as abendzeitung-muenchen.de.de (typo, fixed in Phase 1)." else NA
    ))
  })

  # Clean names key the thesis rule files: unique among outlets that are or were scraped.
  scraped <- vapply(outlets, function(o) o$status %in% c("active", "paused", "removed"), TRUE)
  cn <- sub("[.].*$", "", vapply(outlets, `[[`, "", "domain"))[scraped]
  if (anyDuplicated(cn)) stop("Clean names not unique among scraped outlets: ", paste(cn[duplicated(cn)], collapse = ", "))

  # ---- sitemaps --------------------------------------------------------------
  src_of <- function(url) {
    hit <- p1_all[sitemap_URL == url, sitemap_check]
    if (length(hit) == 0) "unknown" else if (any(hit == "found typical sitemap")) "fallback_path" else "robots"
  }
  category_of <- c(
    "media sitemap - images, videos, podcasts"                     = "media",
    "irrelevant sitemap - e.g. authors, shop, sport"               = "irrelevant",
    "entries had HTML contents in sitemap and have been filtered"  = "html_not_xml",
    "entries had other non related content"                        = "manual",
    "entries had missing sitemap_content and have been removed"    = "download_failed")
  active_sm <- lapply(seq_len(nrow(clean_sm)), function(i) list(
    url = clean_sm$layer_1_url[i], domain = clean_sm$domain_url[i], status = "active",
    source = src_of(clean_sm$layer_1_url[i]), legacy_layer_1_url_id = clean_sm$layer_1_url_id[i]))
  ex <- excl[type == "sitemap" & !is.na(link) & grepl("^https?://", link)]
  ex <- ex[!link %in% clean_sm$layer_1_url]
  ex <- ex[!duplicated(link)]
  excluded_sm <- lapply(seq_len(nrow(ex)), function(i) list(
    url = ex$link[i], domain = sub("^www\\.", "", ex$domain[i]), status = "excluded",
    exclusion_category = unname(category_of[ex$reason[i]]), status_reason = ex$reason[i], source = src_of(ex$link[i])))
  sitemaps <- c(active_sm, excluded_sm)
  sm_domains <- vapply(sitemaps, `[[`, "", "domain")
  if (!all(sm_domains %in% domains)) stop("Sitemaps of unknown outlets: ", paste(unique(sm_domains[!sm_domains %in% domains]), collapse = ", "))
  if (anyNA(vapply(excluded_sm, function(s) s$exclusion_category %||% NA_character_, ""))) stop("Unmapped exclusion reason")

  # ---- report and write ------------------------------------------------------
  st  <- table(vapply(outlets, `[[`, "", "status"))
  av  <- table(vapply(outlets, function(o) o$unavailable_category %||% "available", ""))
  cat(sprintf("%d outlets: %s\n", length(outlets), paste(names(st), st, collapse = ", ")))
  cat(sprintf("Scrapability: %s\n", paste(names(av), av, collapse = ", ")))
  cat(sprintf("In the thesis: %d; with a profile: %d; parser: %s\n",
              sum(vapply(outlets, `[[`, TRUE, "in_thesis")), sum(vapply(outlets, function(o) !is.null(o$profile), TRUE)),
              paste(names(table(vapply(outlets, function(o) o$parser$choice, ""))), table(vapply(outlets, function(o) o$parser$choice, "")), collapse = ", ")))
  cat(sprintf("%d sitemaps: %d active, %d excluded\n", length(sitemaps), length(active_sm), length(excluded_sm)))
  missing_prof <- setdiff(thesis45, profiles$domain)
  if (length(missing_prof)) cat("Thesis outlets without a profile:", paste(missing_prof, collapse = ", "), "\n")
  if (dry_run) return(invisible(NULL))
  existing <- here::here("config", c("outlets.yaml", "sitemaps.yaml"))
  if (!overwrite && any(file.exists(existing))) {
    stop("config/outlets.yaml and config/sitemaps.yaml exist and are edited by hand since 2026-12-06; ",
         "this would replace them. Use --dry-run to compare, or --overwrite if you really mean it.")
  }

  header <- function(what) c(
    sprintf("# config/%s: %s", what, if (what == "outlets.yaml") "every news outlet the project knows" else "top-level sitemaps of the outlets"),
    sprintf("# Generated %s by tools/build_outlets_config.R from the Phase 1 files, the thesis data,", format(Sys.Date())),
    "# config/parsers/ and domains_overview.csv. From now on this file is the source of truth: edit it",
    "# by hand; core/config.R copies it into the database (config.* tables) at every job start.",
    "# Never remove an entry (the database keeps every outlet); change its status instead.",
    if (what == "outlets.yaml") c(
      "# available_for_scraping / unavailable_*: fixed result of the Phase 1 check (2025-06-01).",
      "# status: active (scraped) | paused (available, not scraped now) | removed | excluded (not available).",
      "# parser.choice: thesis_2025 | paperboy | custom | none (changing it for a thesis outlet is",
      "# a methodological change, TODO ART-7)."),
    "")
  writeLines(c(header("outlets.yaml"), yaml::as.yaml(list(outlets = outlets), indent.mapping.sequence = TRUE)),
             here::here("config", "outlets.yaml"), useBytes = TRUE)
  writeLines(c(header("sitemaps.yaml"), yaml::as.yaml(list(sitemaps = sitemaps), indent.mapping.sequence = TRUE)),
             here::here("config", "sitemaps.yaml"), useBytes = TRUE)
  cat("Wrote config/outlets.yaml and config/sitemaps.yaml\n")
}

status <- tryCatch({ build(); 0L }, error = function(e) { message("Build failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
