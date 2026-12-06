# ==============================================================================
# core/config.R: read the hand-written config files and copy them to the database
# ==============================================================================
#
# Purpose:   config/outlets.yaml, config/sitemaps.yaml and config/parsers/ are
#            the source of truth (git). Every job starts by syncing them into
#            config.outlets, config.sitemaps and config.parsers (CLAUDE.md
#            section 5.1 rule 3, TODO ARCH-7). Nothing is ever deleted in the
#            database: an outlet that disappears from the YAML is an error
#            (change its status instead).
# Inputs:    the YAML files; a database connection (writer or owner).
# Outputs:   validated data frames; the sync returns counts.
# Side effects: none when sourced. config_sync() writes in one transaction.
# ==============================================================================

#' Read config/outlets.yaml into one flat data frame (validated)
config_read_outlets <- function(path = here::here("config", "outlets.yaml")) {
  y <- yaml::read_yaml(path)$outlets
  if (is.null(y) || length(y) == 0) stop(path, ": no outlets")
  val <- function(x, ...) {
    for (k in list(...)) { if (is.null(x)) return(NA); x <- x[[k]] }
    if (is.null(x) || length(x) == 0) NA else x
  }
  df <- data.frame(
    domain                 = vapply(y, function(o) as.character(val(o, "domain")), ""),
    status                 = vapply(y, function(o) as.character(val(o, "status")), ""),
    status_reason          = vapply(y, function(o) as.character(val(o, "status_reason")), ""),
    scrape_links           = vapply(y, function(o) isTRUE(val(o, "scrape_links")), TRUE),
    scrape_articles        = vapply(y, function(o) isTRUE(val(o, "scrape_articles")), TRUE),
    available_for_scraping = vapply(y, function(o) isTRUE(val(o, "available_for_scraping")), TRUE),
    unavailable_category   = vapply(y, function(o) as.character(val(o, "unavailable_category")), ""),
    unavailable_reason     = vapply(y, function(o) as.character(val(o, "unavailable_reason")), ""),
    availability_source    = vapply(y, function(o) as.character(val(o, "availability_source")), ""),
    in_thesis              = vapply(y, function(o) isTRUE(val(o, "in_thesis")), TRUE),
    thesis_note            = vapply(y, function(o) as.character(val(o, "thesis_note")), ""),
    homepage_url           = vapply(y, function(o) as.character(val(o, "homepage_url")), ""),
    parser_choice          = vapply(y, function(o) as.character(val(o, "parser", "choice")), ""),
    paperboy_class         = vapply(y, function(o) as.character(val(o, "parser", "paperboy_class")), ""),
    paperboy_file          = vapply(y, function(o) as.character(val(o, "parser", "paperboy_file")), ""),
    paperboy_readme_status = vapply(y, function(o) as.character(val(o, "parser", "paperboy_readme_status")), ""),
    thesis_rule            = vapply(y, function(o) as.character(val(o, "parser", "thesis_rule")), ""),
    publication            = vapply(y, function(o) as.character(val(o, "profile", "publication")), ""),
    publisher              = vapply(y, function(o) as.character(val(o, "profile", "publisher")), ""),
    brand_group            = vapply(y, function(o) as.character(val(o, "profile", "brand_group")), ""),
    editorial_unit         = vapply(y, function(o) as.character(val(o, "profile", "editorial_unit")), ""),
    city                   = vapply(y, function(o) as.character(val(o, "profile", "city")), ""),
    state                  = vapply(y, function(o) as.character(val(o, "profile", "state")), ""),
    region                 = vapply(y, function(o) as.character(val(o, "profile", "region")), ""),
    political_spectrum     = vapply(y, function(o) as.character(val(o, "profile", "political_spectrum")), ""),
    quality                = vapply(y, function(o) as.character(val(o, "profile", "quality")), ""),
    profile_source         = vapply(y, function(o) as.character(val(o, "profile", "source")), ""),
    source                 = vapply(y, function(o) as.character(val(o, "source")), ""),
    notes                  = vapply(y, function(o) as.character(val(o, "notes")), ""),
    stringsAsFactors = FALSE
  )
  config_validate_outlets(df)
  df
}

#' Check the outlet list before it reaches the database (readable errors)
config_validate_outlets <- function(df) {
  problems <- character()
  add <- function(cond, msg) if (any(cond, na.rm = TRUE)) problems <<- c(problems, paste0(msg, ": ", paste(df$domain[which(cond)], collapse = ", ")))
  add(is.na(df$domain) | !grepl("^[a-z0-9-]+([.][a-z0-9-]+)+$", df$domain) | grepl("^www[.]", df$domain), "invalid domain")
  if (anyDuplicated(df$domain)) problems <- c(problems, paste("duplicate domain:", paste(unique(df$domain[duplicated(df$domain)]), collapse = ", ")))
  add(!df$status %in% c("active", "paused", "removed", "excluded"), "invalid status")
  add(df$status != "active" & is.na(df$status_reason), "status_reason missing")
  add(df$status != "active" & (df$scrape_links | df$scrape_articles), "only active outlets may be scraped")
  add(df$available_for_scraping & !(is.na(df$unavailable_category) & is.na(df$unavailable_reason)), "available but with an unavailable reason")
  add(!df$available_for_scraping & (is.na(df$unavailable_category) | is.na(df$unavailable_reason)), "not available but without category and reason")
  add(!is.na(df$unavailable_category) & !df$unavailable_category %in%
        c("dynamic_website", "no_sitemap_found", "sitemap_not_downloadable", "not_checked", "no_parser"), "invalid unavailable_category")
  add(df$status == "active" & !df$available_for_scraping, "active but not available for scraping")
  add(!df$parser_choice %in% c("thesis_2025", "paperboy", "custom", "none"), "invalid parser.choice")
  add(df$status == "active" & df$parser_choice == "none", "active without a parser")
  add(df$parser_choice == "paperboy" & is.na(df$paperboy_file), "parser.choice paperboy without paperboy_file")
  add(df$parser_choice == "thesis_2025" & is.na(df$thesis_rule), "parser.choice thesis_2025 without thesis_rule")
  add(!is.na(df$paperboy_file) & !file.exists(here::here("config", "parsers", "paperboy", "deliver", df$paperboy_file)), "paperboy_file not found")
  add(!is.na(df$thesis_rule) & !file.exists(here::here("config", "parsers", "thesis_2025", df$thesis_rule)), "thesis_rule file not found")
  add(df$parser_choice == "custom" & !file.exists(here::here("config", "parsers", "custom", paste0(sub("[.].*$", "", df$domain), ".R"))),
      "parser.choice custom without config/parsers/custom/<clean_name>.R")
  add(!is.na(df$political_spectrum) & !df$political_spectrum %in% c("left", "center-left", "center", "center-right", "right", "unclassified"), "invalid political_spectrum")
  add(!is.na(df$quality) & !df$quality %in% c("quality", "tabloid", "specialized", "alternative", "non-journalistic"), "invalid quality")
  scraped <- df$status %in% c("active", "paused", "removed")
  cn <- sub("[.].*$", "", df$domain)
  add(scraped & cn %in% cn[scraped][duplicated(cn[scraped])], "clean name not unique among scraped outlets")
  if (length(problems) > 0) stop("config/outlets.yaml:\n  ", paste(problems, collapse = "\n  "))
  invisible(TRUE)
}

#' Read config/sitemaps.yaml (validated against the outlet list)
config_read_sitemaps <- function(outlets, path = here::here("config", "sitemaps.yaml")) {
  y <- yaml::read_yaml(path)$sitemaps
  get <- function(s, k) if (is.null(s[[k]])) NA else s[[k]]
  df <- data.frame(
    url                   = vapply(y, function(s) as.character(get(s, "url")), ""),
    domain                = vapply(y, function(s) as.character(get(s, "domain")), ""),
    status                = vapply(y, function(s) as.character(get(s, "status")), ""),
    exclusion_category    = vapply(y, function(s) as.character(get(s, "exclusion_category")), ""),
    status_reason         = vapply(y, function(s) as.character(get(s, "status_reason")), ""),
    source                = vapply(y, function(s) as.character(get(s, "source")), ""),
    legacy_layer_1_url_id = vapply(y, function(s) as.integer(get(s, "legacy_layer_1_url_id")), 1L),
    notes                 = vapply(y, function(s) as.character(get(s, "notes")), ""),
    stringsAsFactors = FALSE
  )
  problems <- c(
    if (anyDuplicated(df$url)) paste("duplicate url:", paste(unique(df$url[duplicated(df$url)]), collapse = ", ")),
    if (any(!grepl("^https?://", df$url))) "url not http(s)",
    if (any(!df$domain %in% outlets$domain)) paste("sitemap of an unknown outlet:", paste(unique(df$domain[!df$domain %in% outlets$domain]), collapse = ", ")),
    if (any(!df$status %in% c("active", "excluded"))) "invalid status",
    if (any((df$status == "excluded") != !is.na(df$exclusion_category))) "exclusion_category must be set exactly for excluded sitemaps",
    if (any(df$status == "excluded" & is.na(df$status_reason))) "excluded sitemap without status_reason",
    if (any(!df$source %in% c("robots", "fallback_path", "manual", "unknown"))) "invalid source"
  )
  if (length(problems) > 0) stop("config/sitemaps.yaml:\n  ", paste(problems, collapse = "\n  "))
  df
}

#' All parsing rules in config/parsers/, one row per outlet and source
config_read_parsers <- function(outlets) {
  rel <- function(p) sub(paste0("^", here::here(), "/"), "", p)
  pg_array <- function(x) {
    x <- unlist(x)
    if (length(x) == 0) return("{}")
    paste0("{", paste0('"', gsub('(["\\\\])', "\\\\\\1", x), '"', collapse = ","), "}")
  }
  up <- yaml::read_yaml(here::here("config", "parsers", "paperboy", "UPSTREAM.yaml"))
  by_file <- setNames(up$parsers, vapply(up$parsers, `[[`, "", "file"))
  rows <- list()
  for (i in which(!is.na(outlets$paperboy_file))) {
    p <- by_file[[outlets$paperboy_file[i]]]
    if (is.null(p)) stop("paperboy_file not in UPSTREAM.yaml: ", outlets$paperboy_file[i])
    path <- here::here("config", "parsers", "paperboy", "deliver", p$file)
    rows[[length(rows) + 1]] <- data.frame(
      domain = outlets$domain[i], source = "paperboy", path = rel(path),
      sha256 = digest::digest(file = path, algo = "sha256"),
      paperboy_class = outlets$paperboy_class[i], upstream_commit = up$source$commit,
      uses_json = isTRUE(p$uses_json), has_complex_logic = isTRUE(p$has_complex_logic),
      extra_outputs = pg_array(p$extra_outputs), needs = pg_array(p$needs),
      static_issues = pg_array(p$old_extraction_issues), stringsAsFactors = FALSE)
  }
  th <- yaml::read_yaml(here::here("config", "parsers", "thesis_2025", "MANIFEST.yaml"))
  th_by_file <- setNames(th$parsers, vapply(th$parsers, `[[`, "", "file"))
  for (i in which(!is.na(outlets$thesis_rule))) {
    m <- th_by_file[[outlets$thesis_rule[i]]]
    path <- here::here("config", "parsers", "thesis_2025", outlets$thesis_rule[i])
    rows[[length(rows) + 1]] <- data.frame(
      domain = outlets$domain[i], source = "thesis_2025", path = rel(path),
      sha256 = digest::digest(file = path, algo = "sha256"),
      paperboy_class = NA_character_, upstream_commit = NA_character_,
      uses_json = isTRUE(m$uses_json), has_complex_logic = isTRUE(m$has_complex_logic),
      extra_outputs = "{}", needs = "{}", static_issues = "{}", stringsAsFactors = FALSE)
  }
  for (f in list.files(here::here("config", "parsers", "custom"), pattern = "[.]R$", full.names = TRUE)) {
    d <- outlets$domain[sub("[.].*$", "", outlets$domain) == sub("[.]R$", "", basename(f)) & outlets$status != "excluded"]
    if (length(d) != 1) stop("Custom parser without exactly one scraped outlet: ", basename(f))
    rows[[length(rows) + 1]] <- data.frame(
      domain = d, source = "custom", path = rel(f), sha256 = digest::digest(file = f, algo = "sha256"),
      paperboy_class = NA_character_, upstream_commit = NA_character_, uses_json = NA, has_complex_logic = NA,
      extra_outputs = "{}", needs = "{}", static_issues = "{}", stringsAsFactors = FALSE)
  }
  do.call(rbind, rows)
}

#' Copy config/ into config.outlets, config.sitemaps and config.parsers
#'
#' One transaction; inserts new rows and updates changed ones (unchanged rows
#' are left alone). Refuses if the database has an outlet the YAML no longer
#' lists. Returns counts per table.
config_sync <- function(con, outlets = config_read_outlets(),
                        sitemaps = config_read_sitemaps(outlets),
                        parsers = config_read_parsers(outlets)) {
  outlet_cols <- c("domain", "status", "status_reason", "scrape_links", "scrape_articles", "available_for_scraping",
                   "unavailable_category", "unavailable_reason", "availability_source", "in_thesis", "thesis_note",
                   "homepage_url", "parser_choice", "paperboy_class", "paperboy_file", "paperboy_readme_status",
                   "publication", "publisher", "brand_group", "editorial_unit", "city", "state", "region",
                   "political_spectrum", "quality", "profile_source", "source", "notes")
  upd <- setdiff(outlet_cols, "domain")
  set_list <- function(cols, tbl = "EXCLUDED") paste(sprintf("%s = %s.%s", cols, tbl, cols), collapse = ", ")
  differs  <- function(cols, target) paste(sprintf("%s.%s IS DISTINCT FROM EXCLUDED.%s", target, cols, cols), collapse = " OR ")

  DBI::dbWithTransaction(con, {
    known <- DBI::dbGetQuery(con, "SELECT domain FROM config.outlets")$domain
    gone  <- setdiff(known, outlets$domain)
    if (length(gone) > 0) stop("Outlets in the database but not in config/outlets.yaml (never remove an entry; change its status): ",
                               paste(gone, collapse = ", "))

    DBI::dbWriteTable(con, "sync_outlets", outlets[outlet_cols], temporary = TRUE, overwrite = TRUE)
    n_outlets <- DBI::dbExecute(con, sprintf("
      INSERT INTO config.outlets (%s)
      SELECT %s FROM sync_outlets
      ON CONFLICT (domain) DO UPDATE SET %s, synced_at = now()
      WHERE %s",
      paste(outlet_cols, collapse = ", "), paste(outlet_cols, collapse = ", "),
      set_list(upd), differs(upd, "outlets")))

    sm_cols <- c("status", "exclusion_category", "status_reason", "source", "legacy_layer_1_url_id", "notes")
    DBI::dbWriteTable(con, "sync_sitemaps", sitemaps, temporary = TRUE, overwrite = TRUE)
    n_sitemaps <- DBI::dbExecute(con, sprintf("
      INSERT INTO config.sitemaps (outlet_id, url, %s)
      SELECT o.outlet_id, s.url, %s
      FROM sync_sitemaps s JOIN config.outlets o ON o.domain = s.domain
      ON CONFLICT (url) DO UPDATE SET %s, synced_at = now()
      WHERE %s",
      paste(sm_cols, collapse = ", "), paste0("s.", sm_cols, collapse = ", "),
      set_list(sm_cols), differs(sm_cols, "sitemaps")))

    p_cols <- c("path", "sha256", "paperboy_class", "upstream_commit", "uses_json", "has_complex_logic",
                "extra_outputs", "needs", "static_issues")
    DBI::dbWriteTable(con, "sync_parsers", parsers, temporary = TRUE, overwrite = TRUE)
    n_parsers <- DBI::dbExecute(con, sprintf("
      INSERT INTO config.parsers (outlet_id, source, %s)
      SELECT o.outlet_id, p.source, p.path, p.sha256, p.paperboy_class, p.upstream_commit, p.uses_json,
             p.has_complex_logic, p.extra_outputs::text[], p.needs::text[], p.static_issues::text[]
      FROM sync_parsers p JOIN config.outlets o ON o.domain = p.domain
      ON CONFLICT (outlet_id, source) DO UPDATE SET %s, synced_at = now()
      WHERE %s",
      paste(p_cols, collapse = ", "), set_list(p_cols), differs(p_cols, "parsers")))

    DBI::dbExecute(con, "DROP TABLE sync_outlets, sync_sitemaps, sync_parsers")
    list(outlets = n_outlets, sitemaps = n_sitemaps, parsers = n_parsers,
         totals = DBI::dbGetQuery(con, "
           SELECT (SELECT count(*) FROM config.outlets) AS outlets,
                  (SELECT count(*) FROM config.sitemaps) AS sitemaps,
                  (SELECT count(*) FROM config.parsers) AS parsers"))
  })
}
