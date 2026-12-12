# ==============================================================================
# tools/import_thesis_data.R: import the thesis data into the database (DB-4)
# ==============================================================================
#
# Purpose:   Reads every file the thesis pipeline produced (read-only) and
#            writes it into the new tables, so the database holds the full
#            thesis state: Phase 1 discovery, the Phase 2 crawl tree, every URL
#            found, the 137 chunks as runs, the request/response logs, the
#            corpus, parse failures, error/retry states and the cleaning labels.
#            Map and traps: database/database_settings.md section 11.
#            Nothing is deleted or changed in data/. The whole import is one
#            transaction: if anything fails, the database is unchanged (raw
#            files written in this attempt are removed again).
# Inputs:    --db test|main (default test); --dry-run (report only);
#            --raw-root <dir> where urlset XML and stored HTML are written
#            (default: data/raw for main, a temporary folder for test).
# Outputs:   rows in config/links/articles/cleaning/ops; a report.
# Run:       Rscript tools/once/import_thesis_data.R --db test --dry-run
#            Rscript tools/once/import_thesis_data.R --db test
#            Rscript tools/once/import_thesis_data.R --db main   (only after Zorbey's OK on the report)
# Status:    ONE-TIME TOOL (ran on main 2026-12-07, DB-4; moved to tools/once/ on 2026-12-12).
#            It refuses a database that already holds the import. Still useful to fill a
#            fresh test database with the thesis data.
# ==============================================================================

suppressPackageStartupMessages(library(data.table))
source(here::here("core", "load.R"))
project_load()

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name, default = NA_character_) if (name %in% args) args[which(args == name) + 1] else default
target   <- arg_value("--db", "test")
dry_run  <- "--dry-run" %in% args
raw_root <- arg_value("--raw-root", if (target == "main") here::here("data", "raw") else file.path(tempdir(), "raw"))

D <- function(...) here::here("data", ...)
window_from <- as.Date("2025-01-01"); window_to <- as.Date("2025-02-23")
import_label <- "Thesis import (DB-4)"

# ---- small helpers -----------------------------------------------------------
norm_url <- function(u) sub("/$", "", trimws(u))           # = links.normalize_url()
ms <- function(sec) as.integer(round(as.numeric(sec) * 1000))
chunk_name <- function(n) sprintf("chunk_%03d", as.integer(n))
nz <- function(x) { x <- as.character(x); x[!is.na(x) & !nzchar(trimws(x))] <- NA; x }
say <- function(...) cat(sprintf(...), "\n", sep = "")

# ==============================================================================
# 1. Read and build everything in memory
# ==============================================================================
import_build <- function(con) {
  outlets <- as.data.table(DBI::dbGetQuery(con, "SELECT outlet_id, domain FROM config.outlets"))
  sitemaps_cfg <- as.data.table(DBI::dbGetQuery(con, "SELECT sitemap_id, url, outlet_id FROM config.sitemaps"))
  uas <- as.data.table(DBI::dbGetQuery(con, "SELECT user_agent_id, pool, pool_index FROM config.user_agents"))
  if (nrow(outlets) == 0 || nrow(uas) == 0) stop("config.* is empty: run the config sync first")
  outlet_of <- function(domain) outlets$outlet_id[match(sub("^www\\.", "", domain), outlets$domain)]

  # ---- sources ----------------------------------------------------------------
  say("Reading the thesis files ...")
  g <- function(...) D("get_articles_data", ...)
  input  <- readRDS(g("input", "input.rds"))
  final  <- readRDS(g("output", "final_data", "final_data.rds"))
  disc   <- readRDS(g("output", "discarded", "discarded.rds"))
  err    <- readRDS(g("output", "discarded", "error.rds"))
  retry  <- readRDS(g("logs", "retry.rds"))
  vpn    <- readRDS(g("logs", "03_vpn_log.rds"))
  reqlog <- readRDS(g("logs", "request_log.rds"))
  reslog <- readRDS(g("logs", "response_log.rds"))
  alllinks <- readRDS(D("get_links_data", "03_urlset_scraper_post_processing", "all_links.rds"))
  pe_files <- list.files(D("parsing_debug_error"), pattern = "parse_error[.]rds$", full.names = TRUE)
  pe <- rbindlist(lapply(pe_files, function(f) { x <- readRDS(f); if (nrow(x)) x[, source_file := basename(f)]; x }), fill = TRUE)
  chunk_files <- sort(list.files(g("logs", "chunks"), pattern = "^chunk_[0-9]+[.]rds$", full.names = TRUE))
  chunks <- rbindlist(lapply(chunk_files, function(f) {
    x <- readRDS(f); data.table(chunk = sub("[.]rds$", "", basename(f)), position = seq_len(nrow(x)),
                                url = x$url, domain = x$domain, id = x$id, file_time = file.mtime(f))
  }))
  p2 <- D("get_links_data", "02_urlset_scraper_data")
  master <- readRDS(file.path(p2, "global_master_dt.rds"))
  gerr   <- readRDS(file.path(p2, "global_error_dt.rds"))
  file_no <- function(f) as.integer(sub("^sitemap_id_([0-9]+)_.*$", "\\1", basename(f)))
  # the old code named each state table after the (renumbered) layer_1_url_id of its master row (Q-15)
  master_by_no <- setNames(as.character(master$layer_1_url), as.character(master$layer_1_url_id))
  prog_files <- list.files(p2, pattern = "^sitemap_id_[0-9]+_progression_dt[.]rds$", full.names = TRUE)
  prog <- rbindlist(lapply(prog_files, function(f) {
    x <- as.data.table(readRDS(f)); if ("sort_order" %in% names(x)) x[, sort_order := NULL]; x[, file_no := file_no(f)]; x
  }), fill = TRUE)
  stale <- unique(prog[!layer_1_url %in% master$layer_1_url, .(file_no, layer_1_url)])
  if (nrow(stale)) say("Skipping %d progression table(s) that belong to no crawl of the master table (stale files): %s",
                       nrow(stale), paste(stale$layer_1_url, collapse = ", "))
  prog <- prog[layer_1_url %in% master$layer_1_url]
  prog[, current_url := trimws(current_url)]   # some <loc> values carried line breaks (br.de)
  out_files <- list.files(p2, pattern = "^sitemap_id_[0-9]+_output_dt[.]rds$", full.names = TRUE)
  output <- rbindlist(lapply(out_files, function(f) { x <- readRDS(f); if (nrow(x)) x$file_no <- file_no(f); x }), fill = TRUE)
  # rows appended by the retry and Wayback steps carry no layer_1_url: take it from the file
  output[is.na(layer_1_url), layer_1_url := master_by_no[as.character(file_no)]]
  output <- output[!is.na(layer_1_url) & layer_1_url %in% master$layer_1_url]
  output[, urlset_url := trimws(urlset_url)]
  rl_files <- list.files(p2, pattern = "^sitemap_id_[0-9]+_response_log_dt[.]rds$", full.names = TRUE)
  p2resp <- rbindlist(lapply(rl_files, readRDS), fill = TRUE)
  p1 <- D("get_links_data", "01_sitemap_scraper_data")
  p1_all  <- fread(file.path(p1, "p1_all_sitemaps.csv"), select = c("domain_url", "robots_txt", "sitemap_URL", "sitemap_check", "http_status", "filtered_because"))
  p1_excl <- fread(file.path(p1, "p1_excluded_sitemaps.csv"))
  p1_time <- as.POSIXct("2025-06-01 12:00:00", tz = "UTC")

  B <- list()   # the tables to write
  # ---- runs -----------------------------------------------------------------------
  # run keys are local names; ids are assigned by the database at write time
  reqlog[, ts := as.POSIXct(timestamp_scraped)]
  reslog[, ts := as.POSIXct(timestamp_scraped)]
  log_span <- rbind(reqlog[, .(chunk = chunk_name(from_chunk), ts)], reslog[, .(chunk = chunk_name(from_chunk), ts)])[
    , .(t0 = min(ts, na.rm = TRUE), t1 = max(ts, na.rm = TRUE)), by = chunk]
  chunk_runs <- unique(chunks[, .(chunk, file_time)], by = "chunk")
  chunk_runs <- merge(chunk_runs, log_span, by = "chunk", all = TRUE)
  chunk_runs[is.na(t0), `:=`(t0 = file_time, t1 = file_time)]
  chunk_runs[, kind := ifelse(chunk == "chunk_999", "paywall_setup", "articles")]
  prog_t <- range(as.POSIXct(prog$timestamp), na.rm = TRUE)
  del_t  <- range(as.POSIXct(disc$deleted_at), na.rm = TRUE)
  B$runs <- rbind(
    data.table(rkey = "discovery", kind = "discovery", label = "Phase 1 sitemap discovery (thesis)", legacy_chunk = NA_character_,
               window_from = as.Date(NA), window_to = as.Date(NA), started_at = p1_time, finished_at = p1_time,
               parameters = '{"legacy": true, "source": "01_sitemap_scraper.Rmd"}'),
    data.table(rkey = "links", kind = "links", label = "Phase 2 link collection (thesis window)", legacy_chunk = NA_character_,
               window_from = window_from, window_to = window_to, started_at = prog_t[1],
               finished_at = file.mtime(D("get_links_data", "03_urlset_scraper_post_processing", "all_links.rds")),
               parameters = '{"legacy": true, "wayback_from": "2025-01-01", "wayback_to": "2025-03-31", "source": "02/03_urlset_scraper Rmd; only non-200 responses were logged; the retry pass state was not saved"}'),
    data.table(rkey = "cleaning", kind = "cleaning", label = "Thesis cleaning (12_data_cleaner.R, discarded.rds)", legacy_chunk = NA_character_,
               window_from = as.Date(NA), window_to = as.Date(NA), started_at = del_t[1], finished_at = del_t[2],
               parameters = '{"legacy": true}'),
    chunk_runs[, .(rkey = chunk, kind, label = paste("Thesis", chunk), legacy_chunk = chunk, window_from = as.Date(NA),
                   window_to = as.Date(NA), started_at = t0, finished_at = pmax(t1, t0),
                   parameters = '{"legacy": true}')],
    data.table(rkey = paste0("duplicates_v", 2:9), kind = "import", label = paste0("Thesis import: version ", 2:9, " of duplicate URL rows"),
               legacy_chunk = NA_character_, window_from = as.Date(NA), window_to = as.Date(NA), started_at = Sys.time(),
               finished_at = Sys.time(), parameters = '{"legacy": true}'))

  # ---- identities -------------------------------------------------------------------
  ips <- unique(na.omit(c(vpn$ip_address, reqlog$ip_address, reslog$ip_address)))
  B$identities <- data.table(ip_address = ips)
  B$identities[, kind := ifelse(ip_address %in% vpn[type == "personal", ip_address], "home",
                         ifelse(ip_address %in% vpn$ip_address, "vpn", "unknown"))]
  B$identities[, legacy_vpn_log_id := vpn$id[match(ip_address, vpn$ip_address)]]
  B$identities[, first_seen_at := as.POSIXct(vpn$first_used[match(ip_address, vpn$ip_address)])]
  B$identities[, last_seen_at := as.POSIXct(vpn$last_used[match(ip_address, vpn$ip_address)])]
  seen <- rbind(reqlog[!is.na(ip_address), .(ip_address, ts)], reslog[!is.na(ip_address), .(ip_address, ts)])[
    , .(f = min(ts), l = max(ts)), by = ip_address]
  B$identities <- merge(B$identities, seen, by = "ip_address", all.x = TRUE)
  B$identities[, first_seen_at := pmin(first_seen_at, f, na.rm = TRUE)][, last_seen_at := pmax(last_seen_at, l, na.rm = TRUE)]
  B$identities[, c("f", "l") := NULL]

  # ---- crawls and nodes (Phase 2) -------------------------------------------------
  master_t <- prog[, .(t0 = min(as.POSIXct(timestamp), na.rm = TRUE), t1 = max(as.POSIXct(timestamp), na.rm = TRUE)), by = layer_1_url]
  crawls <- merge(as.data.table(master), master_t, by = "layer_1_url", all.x = TRUE)
  crawls[, sitemap_id := sitemaps_cfg$sitemap_id[match(layer_1_url, sitemaps_cfg$url)]]
  links_ua <- uas[pool == "links"]
  crawls <- crawls[, .(key = layer_1_url, sitemap_id, status = input_processing_status, processing_flag,
                       request_count = as.integer(total_request_count), urlsets_kept = as.integer(total_urlsets_scraped),
                       current_user_agent_id = links_ua$user_agent_id[match(current_user_agent_id, links_ua$pool_index)],
                       started_at = t0, last_checked_at = as.POSIXct(last_checked), finished_at = pmax(as.POSIXct(last_checked), t1, na.rm = TRUE),
                       legacy_layer_1_url_id = as.integer(layer_1_url_id), legacy_domain_id = as.integer(domain_id))]
  # top-level sitemaps excluded before the crawl (L-09)
  in_excl <- as.data.table(gerr)[error_category %in% c("input_out_of_range", "excluded_string") & error_url == layer_1_url]
  in_excl <- unique(in_excl[!layer_1_url %in% crawls$key], by = "layer_1_url")
  if (nrow(in_excl)) {
    crawls <- rbind(crawls, in_excl[, .(key = layer_1_url, sitemap_id = sitemaps_cfg$sitemap_id[match(layer_1_url, sitemaps_cfg$url)],
      status = "excluded_at_input", processing_flag = "normal", request_count = 0L, urlsets_kept = 0L, current_user_agent_id = NA_real_,
      started_at = prog_t[1], last_checked_at = as.POSIXct(NA), finished_at = prog_t[1],
      legacy_layer_1_url_id = as.integer(layer_1_url_id), legacy_domain_id = as.integer(domain_id))], fill = TRUE)
  }
  B$crawls <- crawls

  prog[, ts := as.POSIXct(timestamp)]
  nodes <- prog[, .(crawl_key = layer_1_url, url = current_url, legacy_current_url_id = as.integer(current_url_id),
                    legacy_parent_url_id = as.integer(parent_url_id), root_tag = fifelse(root_tag %in% c("unknown", "urlset", "sitemapindex"), root_tag, "other"),
                    processing_status, range_check = nz(in_range), sort_place = as.integer(sort_place),
                    pagination_group = nz(pagination_group), pagination_index = as.integer(pagination_index),
                    pagination_group_status = nz(pagination_group_status), source = "live", first_seen_at = ts,
                    processed_at = fifelse(processing_status %in% c("in_progress", "subsitemap_sorted"), as.POSIXct(NA), ts))]
  nodes[, excluded_by := fcase(
    processing_status == "excluded_by_string", "string",
    processing_status == "excluded_by_date" & pagination_group_status %in% "aborted", "pagination_abort",
    processing_status == "excluded_by_date" & (root_tag == "urlset" | range_check %in% c("out_of_range", "no")), "lastmod",
    processing_status == "excluded_by_date", "url_date",
    default = NA_character_)]
  nodes[, error_category := fcase(processing_status == "response_error", "response_error",
                                  processing_status == "xml_error", "xml_parse_error",
                                  processing_status == "unsupported_root_tag", "unsupported_root_tag", default = NA_character_)]
  nodes[!is.na(pagination_index) & is.na(pagination_group), pagination_index := NA_integer_]
  # urlsets kept by the retry pass exist only in output_dt (the retry progression was not saved)
  out <- as.data.table(output)[, .(crawl_key = layer_1_url, url = urlset_url, in_range, link_count = as.integer(urlset_link_count),
                                   range_txt = as.character(urlset_date_range), content = urlset_content)]
  out <- unique(out, by = c("crawl_key", "url"))
  extra <- out[!nodes, on = c("crawl_key", "url")]
  if (nrow(extra)) {
    nodes <- rbind(nodes, extra[, .(crawl_key, url, legacy_current_url_id = NA_integer_, legacy_parent_url_id = NA_integer_,
      root_tag = "urlset", processing_status = "scraped", range_check = in_range, sort_place = NA_integer_, pagination_group = NA_character_,
      pagination_index = NA_integer_, pagination_group_status = NA_character_, source = "retry", first_seen_at = prog_t[2],
      processed_at = prog_t[2], excluded_by = NA_character_, error_category = NA_character_)])
  }
  out[, `:=`(in_range_min = as.Date(substr(range_txt, 1, 10)),
             in_range_max = as.Date(sub(".*([0-9]{4}-[0-9]{2}-[0-9]{2})\\s*$", "\\1", range_txt)))]
  out[!grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", range_txt %||% ""), `:=`(in_range_min = as.Date(NA), in_range_max = as.Date(NA))]
  nodes <- merge(nodes, out[, .(crawl_key, url, link_count, in_range_min, in_range_max, has_xml = !is.na(content) & nzchar(content))],
                 by = c("crawl_key", "url"), all.x = TRUE)
  nodes[in_range_min > in_range_max, `:=`(in_range_min = as.Date(NA), in_range_max = as.Date(NA))]
  # input-excluded top-level sitemaps get one root node with the reason (L-09)
  if (nrow(in_excl)) {
    nodes <- rbind(nodes, in_excl[, .(crawl_key = layer_1_url, url = layer_1_url, legacy_current_url_id = NA_integer_, legacy_parent_url_id = NA_integer_,
      root_tag = "unknown", processing_status = fifelse(error_category == "excluded_string", "excluded_by_string", "excluded_by_date"),
      range_check = NA_character_, sort_place = NA_integer_, pagination_group = NA_character_, pagination_index = NA_integer_,
      pagination_group_status = NA_character_, source = "live", first_seen_at = prog_t[1], processed_at = prog_t[1],
      excluded_by = fifelse(error_category == "excluded_string", "input_string", "input_url_date"), error_category = NA_character_,
      link_count = NA_integer_, in_range_min = as.Date(NA), in_range_max = as.Date(NA), has_xml = FALSE)], fill = TRUE)
  }
  # One node per URL and crawl. The old progression tables list some URLs more than once (e.g. an archive
  # sitemap linked from two indexes): keep the row that got furthest, and map parents by URL.
  n0 <- nrow(nodes)
  nodes[, keep_rank := fcase(processing_status %in% c("scraped", "all_child_links_processed", "all_processed_some_errors", "subsitemap_sorted"), 1L,
                             processing_status %in% c("response_error", "xml_error", "unsupported_root_tag"), 2L,
                             processing_status %in% c("excluded_by_string", "excluded_by_date"), 3L, default = 4L)]
  setorder(nodes, crawl_key, url, keep_rank, -has_xml, na.last = TRUE)
  nodes <- nodes[!duplicated(paste(crawl_key, url))][, keep_rank := NULL]
  if (nrow(nodes) < n0) say("Sitemap nodes: %d duplicate rows of the same URL in the same crawl merged", n0 - nrow(nodes))
  parent_urls <- unique(prog[, .(crawl_key = layer_1_url, legacy_current_url_id = as.integer(current_url_id), parent_url = current_url)])
  nodes <- merge(nodes, parent_urls[, .(crawl_key, legacy_parent_url_id = legacy_current_url_id, parent_url)],
                 by = c("crawl_key", "legacy_parent_url_id"), all.x = TRUE)
  B$nodes <- nodes
  B$urlset_xml <- out[!is.na(content) & nzchar(content), .(crawl_key, url, content)]

  # Phase 2 response log -> links-stage requests (only non-200 were logged)
  p2r <- p2resp[, .(crawl_key = fcoalesce(as.character(Layer_1_url), if ("layer_1_url" %in% names(p2resp)) as.character(layer_1_url) else NA_character_),
                    url = trimws(requested_url), status_code = as.integer(http_status_code), requested_at = as.POSIXct(timestamp),
                    header_snippet = as.character(response_header_snippet), body_snippet = substr(as.character(response_body_snippet), 1, 2000),
                    action_taken = nz(action_taken), retry_flag = as.logical(retry_flag), ua_index = as.integer(client_profile_id))]
  p2r <- p2r[!is.na(url) & grepl("^https?://", url)]
  p2r[, outcome := fifelse(is.na(status_code), "network_error", paste0("http_error_", status_code))]
  p2r[, block_category := fcase(is.na(status_code) | status_code %in% c(401L, 403L, 407L), "hard_block_indication",
                                status_code %in% c(406L, 408L, 429L, 503L), "soft_block_indication", default = "other_error")]
  p2r[, route := fifelse(retry_flag %in% TRUE, "retry", "none")]
  p2r[, user_agent_id := links_ua$user_agent_id[match(ua_index, links_ua$pool_index)]]
  B$p2_requests <- p2r

  # ---- links --------------------------------------------------------------------------
  al <- as.data.table(alllinks)[, .(url_raw = result_link, nurl = norm_url(result_link), domain = domain_url, crawl_key = layer_1_url,
                                    urlset = trimws(urlset_url), lastmod = as.Date(lastmod_date), pub = as.Date(pub_date))]
  # rows from urlsets the retry/Wayback steps added have no layer_1_url either: find their crawl by the urlset
  urlset_crawl <- unique(as.data.table(output)[, .(urlset = urlset_url, ck = layer_1_url)], by = "urlset")
  al[is.na(crawl_key), crawl_key := urlset_crawl$ck[match(urlset, urlset_crawl$urlset)]]
  if (anyNA(al$crawl_key)) say("all_links rows whose urlset is in no crawl: %s (dropped from the sightings)", format(sum(is.na(al$crawl_key)), big.mark = ","))
  al <- al[grepl("^https?://", nurl)]
  other <- rbindlist(list(
    input[, .(nurl = norm_url(url), domain, id = as.integer(id), src = "input")],
    final[, .(nurl = norm_url(url), domain, id = as.integer(id), src = "final")],
    disc[, .(nurl = norm_url(url), domain, id = as.integer(id), src = "discarded")],
    err[, .(nurl = norm_url(url), domain, id = as.integer(id), src = "error")],
    retry[, .(nurl = norm_url(url), domain, id = as.integer(id), src = "retry")],
    pe[, .(nurl = norm_url(url), domain = fcoalesce(as.character(domain), sub("_parse_error[.]rds$", "", source_file)), id = as.integer(id), src = "parse_error")],
    chunks[, .(nurl = norm_url(url), domain, id = as.integer(id), src = "chunk")],
    reqlog[, .(nurl = norm_url(url), domain, id = as.integer(id), src = "request_log")],
    reslog[, .(nurl = norm_url(url), domain, id = as.integer(id), src = "response_log")]), fill = TRUE)
  other <- other[!is.na(nurl) & grepl("^https?://", nurl)]
  dom <- rbind(al[, .(nurl, domain, prio = 1L)], other[, .(nurl, domain, prio = 2L)])[order(prio)]
  links <- unique(dom, by = "nurl")[, .(nurl, domain)]
  links[, outlet_id := outlet_of(domain)]
  ids <- unique(other[!is.na(id), .(nurl, id)])[order(nurl, id)]
  ids <- ids[!duplicated(nurl)]
  ids <- ids[!id %in% ids$id[duplicated(ids$id)]]            # an id used for two URLs is dropped
  links <- merge(links, ids, by = "nurl", all.x = TRUE)
  dates <- al[, .(publication_date = if (all(is.na(pub))) as.Date(NA) else max(pub, na.rm = TRUE),
                  lastmod_first = if (all(is.na(lastmod))) as.Date(NA) else min(lastmod, na.rm = TRUE),
                  lastmod_latest = if (all(is.na(lastmod))) as.Date(NA) else max(lastmod, na.rm = TRUE)), by = nurl]
  links <- merge(links, dates, by = "nurl", all.x = TRUE)

  # ---- articles-stage requests (request + response logs) ---------------------------------
  say("Matching %s request rows with %s response rows ...", format(nrow(reqlog), big.mark = ","), format(nrow(reslog), big.mark = ","))
  rq <- reqlog[, .(chunk = chunk_name(from_chunk), legacy_request_id = as.integer(request_id), nurl = norm_url(url), domain,
                   req_ts = ts, session_name = session_id, ua_index = as.integer(user_agent_id), ip_address,
                   referer = nz(referer), connection = nz(connection), sec_fetch_site = nz(sec_fetch_site),
                   is_first_request = as.logical(is_first_request), session_request_count = as.integer(session_request_count),
                   aggressiveness_level = as.integer(aggressiveness_level), browser_type = nz(browser_type), is_mobile = as.logical(is_mobile),
                   accept = nz(accept), accept_language = nz(accept_language), accept_encoding = nz(accept_encoding),
                   upgrade = nz(upgrade_insecure_requests))]
  rq[, rq_row := .I]
  rs <- reslog[, .(chunk = chunk_name(from_chunk), legacy_request_id = as.integer(request_id), legacy_response_id = as.integer(response_id),
                   nurl = norm_url(url), domain, res_ts = ts, status_code = as.integer(status_code), analysis = response_analysis,
                   total_ms = ms(fcoalesce(as.numeric(total_time), as.numeric(response_time))), dns_ms = ms(dns_time), connect_ms = ms(connect_time),
                   response_bytes = as.numeric(content_length), content_type = nz(content_type), server = nz(server),
                   server_date = as.POSIXct(server_date), retry_after = as.character(retry_after), redirect_count = as.integer(redirect_count),
                   res_ip = ip_address, headers = response_headers)]
  rs[, rs_row := .I]
  # each response belongs to the latest request with the same chunk, request id and URL at or before it
  setkey(rq, chunk, legacy_request_id, nurl, req_ts)
  m <- rq[rs[, .(chunk, legacy_request_id, nurl, req_ts = res_ts, rs_row)], roll = Inf, on = .(chunk, legacy_request_id, nurl, req_ts),
          .(rs_row = i.rs_row, rq_row = x.rq_row)]
  m <- m[!is.na(rq_row)][!duplicated(rq_row)][!duplicated(rs_row)]
  req <- merge(rq, m, by = "rq_row", all.x = TRUE)
  req <- merge(req, rs[, !c("chunk", "legacy_request_id", "nurl", "domain")], by = "rs_row", all.x = TRUE)
  orphan <- rs[!rs_row %in% m$rs_row]
  if (nrow(orphan)) req <- rbind(req, orphan[, .(rs_row, chunk, legacy_request_id, nurl, domain, legacy_response_id, res_ts, status_code,
    analysis, total_ms, dns_ms, connect_ms, response_bytes, content_type, server, server_date, retry_after, redirect_count, res_ip, headers)], fill = TRUE)
  req[, requested_at := fcoalesce(req_ts, res_ts)]
  req[, ip_address := fcoalesce(ip_address, res_ip)]
  req[, outcome := fifelse(is.na(analysis), "legacy_no_response",
                   fifelse(analysis == "non_200",
                           fifelse(!is.na(status_code), paste0("http_error_", status_code), "legacy_non_200"),
                           analysis))]
  req[, route := fcase(outcome == "valid", "article",
                       outcome == "parsing_failed_no_paywall", "parse_failure",
                       outcome %in% c("http_error_404", "http_error_410", "empty_html_content", "html_parse_failed", "paywalled_content_or_missing_fields"), "error",
                       outcome == "legacy_no_response", "none",
                       default = "retry")]
  req[, stage := fifelse(chunk == "chunk_999", "paywall_setup", "articles")]
  req[, outlet_id := outlet_of(domain)]
  setorder(req, chunk, requested_at, rq_row, rs_row)
  req[, local_seq := seq_len(.N), by = chunk]
  ua_art <- uas[pool == "articles"]
  req[, user_agent_id := ua_art$user_agent_id[match(ua_index, ua_art$pool_index)]]
  req[, slot := as.integer(sub("^.*_([0-9]+)$", "\\1", session_name))]
  req[, session_domain := sub("^session_(.*)_[0-9]+$", "\\1", session_name)]
  B$requests <- req
  sessions <- req[!is.na(session_name) & !is.na(slot), .(
    domain = session_domain[1], ua_index = ua_index[1], browser_type = browser_type[1], is_mobile = is_mobile[1],
    accept = accept[1], accept_language = accept_language[1], accept_encoding = accept_encoding[1],
    upgrade = upgrade[1], created_at = min(requested_at), requests_made = .N), by = .(chunk, session_name, slot)]
  sessions[, outlet_id := outlet_of(domain)]
  sessions[, user_agent_id := ua_art$user_agent_id[match(ua_index, ua_art$pool_index)]]
  sessions <- unique(sessions[!is.na(outlet_id) & !is.na(user_agent_id)], by = c("chunk", "outlet_id", "slot"))
  B$sessions <- sessions

  # ---- articles ----------------------------------------------------------------------------
  art <- rbind(final[, .(nurl = norm_url(url), legacy_id = as.integer(id), accessed_at = as.POSIXct(timestamp_scraped), published_at = as.POSIXct(date_time),
                          headline = nz(headline), author = nz(author), text = as.character(text), paywall = as.logical(paywall), from = "final_data")],
               disc[source_file == "final_data.rds", .(nurl = norm_url(url), legacy_id = as.integer(id), accessed_at = as.POSIXct(timestamp_scraped),
                    published_at = as.POSIXct(date_time), headline = nz(headline), author = nz(author), text = as.character(text),
                    paywall = as.logical(paywall), from = "discarded")])
  art[, legacy_row := seq_len(.N), by = from]
  art[, ok := !is.na(published_at) & !is.na(text) & nzchar(trimws(text)) & !is.na(accessed_at)]
  # the chunk run: the logged 'valid' response for this URL closest in time to the access time
  valid <- req[outcome == "valid", .(nurl, chunk, local_seq, t = requested_at)]
  setkey(valid, nurl, t)
  art[, t := accessed_at]
  hit <- valid[art[, .(nurl, t, art_row = .I)], roll = "nearest", on = .(nurl, t), .(art_row = i.art_row, chunk = x.chunk, local_seq = x.local_seq, dt = abs(as.numeric(x.t - i.t)))]
  hit <- hit[!is.na(chunk) & dt <= 6 * 3600]
  art[hit$art_row, `:=`(run_key = hit$chunk, req_seq = hit$local_seq)]
  art[is.na(run_key), run_key := "links"]   # placeholder, replaced below
  art[run_key == "links", run_key := "import"]
  art[, req_seq := fifelse(duplicated(paste(run_key, req_seq)) & !is.na(req_seq), NA_integer_, req_seq)]
  # the old de-duplication kept the first row; only rows with a date and a text become articles
  art[, is_current := FALSE]
  art[ok == TRUE, is_current := !duplicated(nurl)]
  art[ok == TRUE, version := seq_len(.N), by = nurl]
  art[ok == TRUE & duplicated(paste(nurl, run_key)), run_key := paste0("duplicates_v", version)]
  # Q-38: rows appended by 14_try_paperboy.R (configured for badische-zeitung.de) carry paywall = FALSE and have no logged request
  art[, paywall_source := fifelse(grepl("badische-zeitung\\.de", nurl) & paywall %in% FALSE & is.na(req_seq), "assumed_false_paperboy", "import")]
  B$articles <- art

  # ---- parse failures --------------------------------------------------------------------
  pf <- pe[!is.na(url), .(nurl = norm_url(url), domain, published_at = as.POSIXct(date_time), headline = nz(headline), author = nz(author),
                          text = nz(text), paywall = as.logical(paywall), html = html_content, source_file)]
  pf <- pf[!duplicated(nurl) & !is.na(html) & nzchar(html)]
  pf[, reason := fifelse(is.na(paywall), "raw_fetch_unparsed", "parsing_failed_no_paywall")]
  pf[reason == "parsing_failed_no_paywall" & !(paywall %in% FALSE), reason := "raw_fetch_unparsed"]
  pf[!is.na(published_at) & !is.na(text), text := NA_character_]   # would have been an article (A-30)
  pf[, resolved := nurl %in% art[is_current & ok, nurl]]
  B$parse_failures <- pf

  # ---- link status (precedence done > parse_failure > error > retry > pending) ------------
  rank <- c(pending = 0L, retry = 1L, error = 2L, parse_failure = 3L, done = 4L)
  ev <- rbindlist(list(
    art[ok == TRUE, .(nurl, st = "done", reason = "valid")],
    pf[resolved == FALSE & reason == "parsing_failed_no_paywall", .(nurl, st = "parse_failure", reason = "parsing_failed_no_paywall")],
    input[parse_error == TRUE, .(nurl = norm_url(url), st = "parse_failure", reason = "parsing_failed_no_paywall")],
    err[, .(nurl = norm_url(url), st = "error", reason = error_reason)],
    disc[source_file == "error.rds", .(nurl = norm_url(url), st = "error", reason = "legacy_error")],
    input[error == TRUE, .(nurl = norm_url(url), st = "error", reason = "legacy_error")],
    retry[, .(nurl = norm_url(url), st = "retry", reason = retry_reason)],
    disc[source_file == "retry.rds", .(nurl = norm_url(url), st = "retry", reason = "legacy_retry")],
    input[retry == TRUE, .(nurl = norm_url(url), st = "retry", reason = "legacy_retry")],
    # a logged parse failure whose HTML was not kept counts as retry (the old code made such links eligible again)
    req[route %in% c("article", "parse_failure", "error", "retry"),
        .(nurl, st = c(article = "done", parse_failure = "retry", error = "error", retry = "retry")[route],
          reason = fifelse(route == "parse_failure", "parsing_failed_no_paywall (HTML not kept)", outcome))]))
  ev[, r := rank[st]]
  # an article logged as valid but not in the corpus files (removed by cleaning) is not 'done' without its text
  ev <- ev[!(st == "done" & !nurl %in% art[ok == TRUE, nurl])]
  setorder(ev, nurl, -r)
  best <- ev[!duplicated(nurl)]
  links <- merge(links, best[, .(nurl, status = st, status_reason = reason)], by = "nurl", all.x = TRUE)
  links[is.na(status), status := "pending"]
  n_req <- req[!is.na(nurl), .N, by = nurl]   # every logged request counts as an attempt
  links <- merge(links, n_req, by = "nurl", all.x = TRUE)
  links[, attempts := fifelse(status == "pending", 0L, pmax(1L, fcoalesce(N, 0L)))]
  links[status == "pending" & !is.na(N), attempts := N]
  links[, N := NULL]
  B$links <- links

  # ---- sightings -------------------------------------------------------------------------
  s1 <- al[!is.na(crawl_key), .(nurl, crawl_key, urlset, url_as_found = url_raw, lastmod, pub)]
  s1 <- unique(s1, by = c("nurl", "crawl_key", "urlset"))
  B$sightings <- s1
  B$links_without_sighting <- links[!nurl %in% al$nurl, .N]

  # ---- chunks -> run_links -----------------------------------------------------------------
  rl <- chunks[, .(chunk, position, nurl = norm_url(url))][!is.na(nurl)]
  rl <- rl[!duplicated(paste(chunk, nurl))]
  B$run_links <- rl

  # ---- exclusion labels ----------------------------------------------------------------------
  gone410 <- unique(c(reslog[status_code == 410, norm_url(url)], req[outcome == "http_error_410", nurl]))
  lab <- disc[, .(nurl = norm_url(url), source = sub("[.]rds$", "", source_file), reason = nz(reason), deleted_at = as.POSIXct(deleted_at))]
  lab[, rule_kind := fcase(is.na(reason), "legacy_unrecorded",
                           reason == "exact_match" & nurl %in% gone410, "http_410",
                           reason == "exact_match", "exact_url",
                           reason == "path_rule", "path_rule",
                           reason == "special_rule", "special_rule", default = "legacy_unrecorded")]
  lab[, rule_key := fcase(rule_kind == "exact_url", nurl, rule_kind == "http_410", "http_410",
                          rule_kind == "path_rule", "legacy:path_rule", rule_kind == "special_rule", "legacy:special_rule",
                          default = "legacy:unrecorded")]
  lab <- unique(lab, by = c("nurl", "rule_kind", "rule_key", "source"))
  B$labels <- lab

  # ---- Phase 1 discovery -------------------------------------------------------------------------
  cat_reason <- function(fb) fcase(is.na(fb) | fb == "", "accepted",
                                   fb == "missing sitemap URL", "no_sitemap",
                                   fb == "missing sitemap content", "failed", default = "excluded")
  disc1 <- p1_all[, .(domain = sub("^www\\.", "", domain_url), robots_url = nz(robots_txt), candidate_url = nz(sitemap_URL),
                      source = fifelse(sitemap_check %in% "found typical sitemap", "fallback_path", "robots"),
                      http_status = as.character(http_status), decision = cat_reason(filtered_because), reason = nz(filtered_because))]
  extra1 <- p1_excl[type == "sitemap" & grepl("^https?://", link) & !link %in% p1_all$sitemap_URL,
                    .(domain = sub("^www\\.", "", domain), robots_url = NA_character_, candidate_url = link, source = NA_character_,
                      http_status = NA_character_, decision = "excluded", reason)]
  disc1 <- rbind(disc1, extra1)
  disc1[decision == "no_sitemap", `:=`(candidate_url = NA_character_, source = NA_character_)]
  disc1[decision != "no_sitemap" & is.na(candidate_url), `:=`(decision = "no_sitemap", source = NA_character_)]
  disc1[decision != "accepted" & is.na(reason), reason := decision]
  disc1 <- unique(disc1, by = c("domain", "candidate_url"))
  disc1[, outlet_id := outlet_of(domain)]
  B$discovery <- disc1

  B$meta <- list(input = input, final = final, alllinks_unique = uniqueN(al$nurl),
                 filtered = readRDS(D("get_articles_data", "input", "all_links_filtered_by_date.rds")))
  B
}

# ==============================================================================
# 2. Report (dry run and after the import)
# ==============================================================================
import_report <- function(B) {
  f <- function(x) format(x, big.mark = ",")
  say("\n=== Dry-run report: what the import would write ===")
  say("runs: %s (1 discovery, 1 links, 1 cleaning, %s chunk runs, up to 8 for later versions of duplicate rows) + the import run",
      f(nrow(B$runs)), f(sum(!is.na(B$runs$legacy_chunk))))
  say("identities: %s (%s)", f(nrow(B$identities)), paste(names(table(B$identities$kind)), table(B$identities$kind), collapse = ", "))
  say("sitemap crawls: %s (%s); without a config sitemap: %s", f(nrow(B$crawls)), paste(names(table(B$crawls$status)), table(B$crawls$status), collapse = ", "),
      f(sum(is.na(B$crawls$sitemap_id))))
  if (any(is.na(B$links$outlet_id))) say("  links of unknown outlets: %s", paste(head(unique(B$links$domain[is.na(B$links$outlet_id)]), 10), collapse = ", "))
  dup <- B$articles[ok == TRUE, .N, by = .(nurl, run_key)][N > 1]
  say("  article rows that would collide (same link, same run): %s", f(nrow(dup)))
  say("sitemap nodes: %s; urlset XML files: %s; links-stage requests: %s", f(nrow(B$nodes)), f(nrow(B$urlset_xml)), f(nrow(B$p2_requests)))
  st <- table(B$links$status)
  say("links: %s (%s); without outlet: %s; with old input id: %s", f(nrow(B$links)),
      paste(names(st), f(as.integer(st)), collapse = ", "), f(sum(is.na(B$links$outlet_id))), f(sum(!is.na(B$links$id))))
  say("sightings: %s; links without any sitemap sighting: %s", f(nrow(B$sightings)), f(B$links_without_sighting))
  say("requests: %s (%s without response); outcomes: %s", f(nrow(B$requests)), f(sum(B$requests$outcome == "legacy_no_response")),
      paste(names(sort(table(B$requests$outcome), decreasing = TRUE)), sort(table(B$requests$outcome), decreasing = TRUE), collapse = ", "))
  say("  requests without a link: %s; with identity: %s; sessions: %s", f(sum(is.na(B$requests$nurl))),
      f(sum(!is.na(B$requests$ip_address))), f(nrow(B$sessions)))
  a <- B$articles
  say("articles: %s (%s from final_data, %s from discarded); current: %s; mapped to a chunk run: %s; unusable (no date/text): %s",
      f(nrow(a)), f(sum(a$from == "final_data")), f(sum(a$from == "discarded")), f(sum(a$is_current)), f(sum(!a$run_key %in% c("import", "duplicates"))),
      f(sum(!a$ok)))
  say("  second versions of duplicate URLs: %s; paywall flag assumed FALSE by 14_try_paperboy.R (Q-38): %s",
      f(sum(!a$is_current)), f(sum(a$paywall_source == "assumed_false_paperboy")))
  say("parse failures: %s (%s)", f(nrow(B$parse_failures)), paste(names(table(B$parse_failures$reason)), table(B$parse_failures$reason), collapse = ", "))
  say("chunk links (run_links): %s; exclusion labels: %s (%s)", f(nrow(B$run_links)), f(nrow(B$labels)),
      paste(names(table(B$labels$rule_kind)), f(as.integer(table(B$labels$rule_kind))), collapse = ", "))
  say("Phase 1 discovery rows: %s (%s)", f(nrow(B$discovery)), paste(names(table(B$discovery$decision)), table(B$discovery$decision), collapse = ", "))
  # the inventory check (CLAUDE.md section 8) on the input.rds links
  inp <- B$links[nurl %in% norm_url(B$meta$input$url)]
  say("\nCheck against the inventory (links of input.rds, after the cleaning labels):")
  ex <- unique(B$labels$nurl)
  ii <- inp[!nurl %in% ex]
  say("  done %s (expected 319,609) · error %s (2,720) · retry %s (401) · parse_failure %s (2) · pending %s (139)",
      f(sum(ii$status == "done")), f(sum(ii$status == "error")), f(sum(ii$status == "retry")), f(sum(ii$status == "parse_failure")), f(sum(ii$status == "pending")))
  say("  discarded rows labelled: %s (expected 62,632 rows)", f(nrow(B$labels)))
  old <- B$meta$input[, .(nurl = norm_url(url), old = fcase(processed, "done", parse_error, "parse_failure", error, "error", retry, "retry", default = "pending"))]
  cmp <- merge(old, B$links[, .(nurl, new = status)], by = "nurl")
  say("  old flag (input.rds) vs imported status, where they differ:")
  print(cmp[old != new, .N, by = .(old, new)][order(-N)])
  say("  unique URLs in all_links.rds: %s; in the filtered thesis population: %s", f(B$meta$alllinks_unique), f(uniqueN(norm_url(B$meta$filtered$result_link))))
}

# ==============================================================================
# 3. Write (one transaction)
# ==============================================================================
import_write <- function(con, B) {
  written_files <- character()
  on.exit(if (length(written_files) && !isTRUE(attr(written_files, "committed"))) unlink(written_files), add = TRUE)
  temp <- function(name, df) DBI::dbWriteTable(con, name, as.data.frame(df), temporary = TRUE, overwrite = TRUE)
  ids <- function(sql) as.data.table(DBI::dbGetQuery(con, sql))
  t0 <- Sys.time()
  step <- function(msg) say("  [%5.0fs] %s", as.numeric(difftime(Sys.time(), t0, units = "secs")), msg)

  DBI::dbWithTransaction(con, {
    DBI::dbExecute(con, "SET LOCAL synchronous_commit = off")
    git <- tryCatch(system2("git", c("-C", shQuote(here::here()), "rev-parse", "HEAD"), stdout = TRUE), error = function(e) NA)
    imp <- DBI::dbGetQuery(con, "
      INSERT INTO ops.runs (kind, status, label, parameters, git_commit, host, pid, r_version, started_by, started_at, heartbeat_at)
      VALUES ('import', 'running', $1, '{\"source\": \"tools/import_thesis_data.R\"}', $2, $3, $4, $5, 'import', now(), now())
      RETURNING run_id", params = list(import_label, if (length(git) == 1 && grepl("^[0-9a-f]{40}$", git)) git else NA,
                                       Sys.info()[["nodename"]], Sys.getpid(), R.version.string))$run_id

    # runs
    temp("imp_runs", B$runs[, .(rkey, kind, label, legacy_chunk, window_from, window_to, started_at, finished_at, parameters)])
    runs <- ids(sprintf("
      INSERT INTO ops.runs (kind, status, label, window_from, window_to, parameters, started_by, parent_run_id, started_at, finished_at, legacy_chunk)
      SELECT kind, 'done', label, window_from, window_to, parameters::jsonb, 'import', %s, started_at, finished_at, legacy_chunk FROM imp_runs
      RETURNING run_id, legacy_chunk, label", imp))
    runs <- merge(runs, B$runs[, .(rkey, label)], by = "label")
    run_id <- function(k) runs$run_id[match(k, runs$rkey)]
    run_id_or_import <- function(k) { r <- run_id(k); r[is.na(r)] <- imp; r }
    step(sprintf("%d runs", nrow(runs)))

    # identities
    temp("imp_ids", B$identities)
    DBI::dbExecute(con, "INSERT INTO ops.identities (ip_address, kind, first_seen_at, last_seen_at, legacy_vpn_log_id)
                         SELECT ip_address::inet, kind, first_seen_at, last_seen_at, legacy_vpn_log_id FROM imp_ids")
    idents <- ids("SELECT identity_id, host(ip_address) AS ip_address FROM ops.identities")

    # crawls and nodes
    links_run <- run_id("links")
    temp("imp_crawls", B$crawls)
    crawls <- ids(sprintf("
      INSERT INTO links.sitemap_crawls (run_id, sitemap_id, pass, status, processing_flag, request_count, urlsets_kept,
                                        current_user_agent_id, started_at, last_checked_at, finished_at, legacy_layer_1_url_id, legacy_domain_id)
      SELECT %s, sitemap_id, 'main', status, processing_flag, request_count, urlsets_kept, current_user_agent_id::bigint,
             started_at, last_checked_at, finished_at, legacy_layer_1_url_id, legacy_domain_id FROM imp_crawls
      RETURNING crawl_id, sitemap_id", links_run))
    crawls <- merge(crawls, B$crawls[, .(key, sitemap_id)], by = "sitemap_id")
    nodes <- copy(B$nodes)[, crawl_id := crawls$crawl_id[match(crawl_key, crawls$key)]]
    if (anyNA(nodes$crawl_id)) stop("sitemap nodes without a crawl: ", sum(is.na(nodes$crawl_id)))
    # urlset XML -> compressed files + ops.raw_files
    xml <- copy(B$urlset_xml)
    xml[, sha256 := vapply(content, function(x) digest::digest(x, algo = "sha256", serialize = FALSE), "")]
    xml[, rel_path := file.path("urlset_xml", sha256, paste0(sha256, ".xml.gz"))]
    xml[, rel_path := file.path("urlset_xml", substr(sha256, 1, 2), paste0(sha256, ".xml.gz"))]
    uniq <- xml[!duplicated(sha256)]
    for (i in seq_len(nrow(uniq))) {
      p <- file.path(raw_root, uniq$rel_path[i])
      dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
      if (!file.exists(p)) { gz <- gzfile(p, "wb"); writeChar(uniq$content[i], gz, eos = NULL, useBytes = TRUE); close(gz); written_files <- c(written_files, p) }
    }
    uniq[, `:=`(bytes = nchar(content, type = "bytes"), stored = file.size(file.path(raw_root, rel_path)))]
    temp("imp_xml", uniq[, .(rel_path, sha256, bytes, stored)])
    files <- ids(sprintf("INSERT INTO ops.raw_files (kind, run_id, rel_path, sha256, bytes, stored_bytes)
                          SELECT 'urlset_xml', %s, rel_path, sha256, bytes, stored FROM imp_xml RETURNING file_id, sha256", links_run))
    xml[, file_id := files$file_id[match(sha256, files$sha256)]]
    nodes <- merge(nodes, xml[, .(crawl_key, url, xml_file_id = file_id)], by = c("crawl_key", "url"), all.x = TRUE)
    temp("imp_nodes", nodes[, .(crawl_id, url, root_tag, processing_status, excluded_by, range_check, in_range_min, in_range_max,
                                link_count, sort_place, pagination_group, pagination_index, pagination_group_status, source,
                                error_category, xml_file_id, first_seen_at, processed_at, legacy_current_url_id, legacy_parent_url_id)])
    nid <- ids("
      INSERT INTO links.sitemap_nodes (crawl_id, url, root_tag, processing_status, excluded_by, range_check, in_range_min, in_range_max,
                                       link_count, sort_place, pagination_group, pagination_index, pagination_group_status, source,
                                       error_category, xml_file_id, first_seen_at, processed_at, legacy_current_url_id, legacy_parent_url_id)
      SELECT crawl_id, url, root_tag, processing_status, excluded_by, range_check, in_range_min, in_range_max, link_count, sort_place,
             pagination_group, pagination_index, pagination_group_status, source, error_category, xml_file_id::bigint,
             first_seen_at, processed_at, legacy_current_url_id, legacy_parent_url_id FROM imp_nodes
      RETURNING node_id, crawl_id, url, legacy_current_url_id")
    # parents: the old parent_url_id names the parent's row in the same progression table; matched by its URL
    par <- merge(nodes[!is.na(parent_url), .(crawl_id, url, parent_url)],
                 nid[, .(crawl_id, parent_url = url, parent_node_id = node_id)], by = c("crawl_id", "parent_url"))
    par <- merge(par, nid[, .(crawl_id, url, node_id)], by = c("crawl_id", "url"))
    par <- par[node_id != parent_node_id]
    temp("imp_parents", par[, .(node_id, parent_node_id)])
    DBI::dbExecute(con, "UPDATE links.sitemap_nodes n SET parent_node_id = p.parent_node_id FROM imp_parents p WHERE n.node_id = p.node_id")
    step(sprintf("%d crawls, %d nodes, %d urlset files", nrow(crawls), nrow(nid), nrow(files)))

    # links (status set below once the requests exist)
    links <- copy(B$links)
    links[, first_run := links_run]
    lt <- B$runs[rkey == "links"]
    temp("imp_links", links[, .(url = nurl, outlet_id, status, status_reason, attempts, legacy_input_id = id,
                                publication_date, lastmod_first, lastmod_latest)])
    DBI::dbExecute(con, sprintf("
      INSERT INTO links.links (url, outlet_id, status, status_reason, attempts, first_seen_run_id, first_seen_at,
                               last_seen_run_id, last_seen_at, publication_date, lastmod_first, lastmod_latest, legacy_input_id)
      SELECT url, outlet_id::bigint, status, status_reason, attempts, %1$s, '%2$s'::timestamptz, %1$s, '%2$s'::timestamptz,
             publication_date, lastmod_first, lastmod_latest, legacy_input_id FROM imp_links",
      links_run, format(lt$started_at, "%Y-%m-%d %H:%M:%S%z")))
    link_ids <- ids("SELECT link_id, url FROM links.links")
    lid <- function(u) link_ids$link_id[match(u, link_ids$url)]
    step(sprintf("%d links", nrow(link_ids)))

    # sightings
    s <- copy(B$sightings)
    s[, crawl_id := crawls$crawl_id[match(crawl_key, crawls$key)]]
    s <- merge(s, nid[, .(crawl_id, urlset = url, node_id)], by = c("crawl_id", "urlset"), all.x = TRUE)
    if (anyNA(s$node_id)) stop("sightings without their urlset node: ", sum(is.na(s$node_id)))
    s[, link_id := lid(nurl)]
    s <- s[!duplicated(paste(link_id, node_id))]
    temp("imp_sight", s[, .(link_id, node_id, url_as_found, lastmod_raw = format(lastmod), lastmod_date = lastmod,
                            publication_raw = format(pub), publication_date = pub)])
    DBI::dbExecute(con, sprintf("
      INSERT INTO links.link_sightings (link_id, run_id, node_id, url_as_found, lastmod_raw, lastmod_date, publication_raw, publication_date, seen_at)
      SELECT link_id, %1$s, node_id, url_as_found, lastmod_raw, lastmod_date, publication_raw, publication_date, '%2$s'::timestamptz
      FROM imp_sight", links_run, format(lt$finished_at, "%Y-%m-%d %H:%M:%S%z")))
    step(sprintf("%d sightings", nrow(s)))

    # links-stage requests (Phase 2 non-200 responses)
    p2r <- copy(B$p2_requests)
    p2r[, crawl_id := crawls$crawl_id[match(crawl_key, crawls$key)]]
    p2r <- merge(p2r, nid[, .(crawl_id, url, node_id)], by = c("crawl_id", "url"), all.x = TRUE)
    p2r[, local_seq := seq_len(.N)]
    temp("imp_p2r", p2r[, .(local_seq, url, node_id, user_agent_id, requested_at, status_code, outcome, route, block_category,
                            action_taken, response_headers = vapply(header_snippet, function(h) as.character(jsonlite::toJSON(list(legacy_header_snippet = h), auto_unbox = TRUE)), ""),
                            response_snippet = body_snippet, sitemap_url = crawl_key)])
    DBI::dbExecute(con, sprintf("
      INSERT INTO ops.requests (run_id, local_seq, stage, url, outlet_id, node_id, user_agent_id, requested_at, status_code,
                                outcome, route, block_category, action_taken, response_headers, response_snippet)
      SELECT %s, r.local_seq, 'links', r.url, sm.outlet_id, r.node_id::bigint, r.user_agent_id::bigint, r.requested_at, r.status_code,
             r.outcome, r.route, r.block_category, r.action_taken, r.response_headers::jsonb, r.response_snippet
      FROM imp_p2r r LEFT JOIN config.sitemaps sm ON sm.url = r.sitemap_url", links_run))

    # sessions
    ses <- copy(B$sessions)[, run_id := run_id_or_import(chunk)]
    temp("imp_ses", ses[, .(run_id, outlet_id, slot, user_agent_id, browser_type, is_mobile, accept, accept_language, accept_encoding,
                            upgrade = upgrade %in% "1", created_at, requests_made, legacy_session_name = session_name)])
    ses_ids <- ids("
      INSERT INTO ops.sessions (run_id, outlet_id, slot, user_agent_id, browser_type, is_mobile, accept, accept_language, accept_encoding,
                                upgrade_insecure_requests, created_at, requests_made, legacy_session_name)
      SELECT run_id, outlet_id::bigint, slot, user_agent_id::bigint, browser_type, is_mobile, accept, accept_language, accept_encoding,
             upgrade, created_at, requests_made, legacy_session_name FROM imp_ses
      RETURNING session_id, run_id, legacy_session_name")

    # articles-stage requests, in batches
    rq <- copy(B$requests)
    rq[, run_id := run_id_or_import(chunk)]
    rq[, link_id := lid(nurl)]
    rq[, session_id := ses_ids$session_id[match(paste(run_id, session_name), paste(ses_ids$run_id, ses_ids$legacy_session_name))]]
    rq[, identity_id := idents$identity_id[match(ip_address, idents$ip_address)]]
    rq[, hdr := NA_character_]
    nh <- which(!(rq$status_code %in% 200L) & lengths(rq$headers) > 0)
    rq[nh, hdr := vapply(headers, function(h) as.character(jsonlite::toJSON(lapply(as.list(unclass(h)), as.character), auto_unbox = TRUE)), "")]
    if (anyNA(rq$link_id[rq$stage == "articles"])) stop("article requests without a link: ", sum(is.na(rq$link_id[rq$stage == "articles"])))
    cols <- c("run_id", "local_seq", "stage", "nurl", "outlet_id", "link_id", "session_id", "identity_id", "user_agent_id", "referer",
              "connection", "sec_fetch_site", "is_first_request", "session_request_count", "aggressiveness_level", "requested_at",
              "status_code", "outcome", "route", "total_ms", "dns_ms", "connect_ms", "response_bytes", "content_type", "server",
              "server_date", "retry_after", "redirect_count", "hdr", "chunk", "legacy_request_id", "legacy_response_id")
    for (b in split(seq_len(nrow(rq)), ceiling(seq_len(nrow(rq)) / 200000))) {
      temp("imp_req", rq[b, ..cols])
      DBI::dbExecute(con, "
        INSERT INTO ops.requests (run_id, local_seq, stage, url, outlet_id, link_id, session_id, identity_id, user_agent_id, referer,
                                  connection, sec_fetch_site, is_first_request, session_request_count, aggressiveness_level, requested_at,
                                  status_code, outcome, route, total_ms, dns_ms, connect_ms, response_bytes, content_type, server,
                                  server_date, retry_after, redirect_count, response_headers, legacy_chunk, legacy_request_id, legacy_response_id)
        SELECT run_id, local_seq, stage, nurl, outlet_id::bigint, link_id::bigint, session_id::bigint, identity_id::bigint, user_agent_id::bigint,
               referer, connection, sec_fetch_site, is_first_request, session_request_count,
               CASE WHEN aggressiveness_level BETWEEN 1 AND 5 THEN aggressiveness_level END,
               requested_at, status_code, outcome, route, total_ms, dns_ms, connect_ms, response_bytes::bigint, content_type, server,
               server_date, retry_after, redirect_count, hdr::jsonb, chunk, legacy_request_id, legacy_response_id
        FROM imp_req")
    }
    req_ids <- ids("SELECT request_id, run_id, local_seq, link_id, requested_at FROM ops.requests WHERE stage <> 'links'")
    step(sprintf("%d sessions, %d requests", nrow(ses_ids), nrow(req_ids) + nrow(p2r)))

    # last request per link
    DBI::dbExecute(con, "
      UPDATE links.links l SET last_request_id = q.request_id, last_attempt_at = q.requested_at
      FROM (SELECT DISTINCT ON (link_id) link_id, request_id, requested_at FROM ops.requests
            WHERE link_id IS NOT NULL AND route <> 'none' ORDER BY link_id, requested_at DESC, request_id DESC) q
      WHERE l.link_id = q.link_id")

    # chunks
    rl <- copy(B$run_links)[, `:=`(run_id = run_id(chunk), link_id = lid(nurl))]
    rl <- rl[!is.na(run_id) & !is.na(link_id)][!duplicated(paste(run_id, link_id))]
    temp("imp_rl", rl[, .(run_id, link_id, position)])
    DBI::dbExecute(con, "
      INSERT INTO ops.run_links (run_id, link_id, position, claimed_at, released_at)
      SELECT x.run_id, x.link_id, x.position, r.started_at, r.finished_at FROM imp_rl x JOIN ops.runs r USING (run_id)")
    step(sprintf("%d chunk links", nrow(rl)))

    # articles
    a <- copy(B$articles)[ok == TRUE]
    a[, `:=`(link_id = lid(nurl), run_id = run_id_or_import(run_key))]
    a[run_key == "import", run_id := imp]
    a <- merge(a, req_ids[, .(run_id, req_seq = local_seq, request_id)], by = c("run_id", "req_seq"), all.x = TRUE)
    a[duplicated(request_id) & !is.na(request_id), request_id := NA]
    for (b in split(seq_len(nrow(a)), ceiling(seq_len(nrow(a)) / 50000))) {
      temp("imp_art", a[b, .(link_id, run_id, request_id, accessed_at, published_at, headline, author, text, paywall, paywall_source,
                             is_current, legacy_id, legacy_row)])
      DBI::dbExecute(con, "
        INSERT INTO articles.articles (link_id, run_id, request_id, accessed_at, published_at, headline, author, text, paywall,
                                       paywall_source, source, is_current, legacy_id, legacy_row)
        SELECT link_id, run_id, request_id::bigint, accessed_at, published_at, headline, author, text, paywall, paywall_source,
               'thesis_import', is_current, legacy_id, legacy_row FROM imp_art")
    }
    step(sprintf("%d articles", nrow(a)))

    # parse failures (+ stored HTML)
    pf <- copy(B$parse_failures)
    pf[, sha256 := vapply(html, function(x) digest::digest(x, algo = "sha256", serialize = FALSE), "")]
    pf[, rel_path := file.path("article_html", substr(sha256, 1, 2), paste0(sha256, ".html.gz"))]
    for (i in which(!duplicated(pf$sha256))) {
      p <- file.path(raw_root, pf$rel_path[i])
      dir.create(dirname(p), recursive = TRUE, showWarnings = FALSE)
      if (!file.exists(p)) { gz <- gzfile(p, "wb"); writeChar(pf$html[i], gz, eos = NULL, useBytes = TRUE); close(gz); written_files <- c(written_files, p) }
    }
    pu <- pf[!duplicated(sha256)]
    temp("imp_pf_files", pu[, .(rel_path, sha256, bytes = nchar(html, type = "bytes"), stored = file.size(file.path(raw_root, rel_path)))])
    pfiles <- ids(sprintf("INSERT INTO ops.raw_files (kind, run_id, rel_path, sha256, bytes, stored_bytes)
                           SELECT 'article_html', %s, rel_path, sha256, bytes, stored FROM imp_pf_files RETURNING file_id, sha256", imp))
    pf[, `:=`(link_id = lid(nurl), html_file_id = pfiles$file_id[match(sha256, pfiles$sha256)])]
    cur <- ids("SELECT article_id, link_id FROM articles.articles WHERE is_current")
    pf[, resolved_article_id := cur$article_id[match(link_id, cur$link_id)]]
    temp("imp_pf", pf[, .(link_id, reason, published_at, headline, author, text, paywall, html_file_id, resolved_article_id, source_file)])
    DBI::dbExecute(con, sprintf("
      INSERT INTO articles.parse_failures (link_id, run_id, reason, published_at, headline, author, text, paywall, html_file_id,
                                           resolved_article_id, resolved_at, legacy_source_file)
      SELECT link_id, %s, reason, published_at, headline, author, text, paywall, html_file_id, resolved_article_id::bigint,
             CASE WHEN resolved_article_id IS NOT NULL THEN now() END, source_file FROM imp_pf", imp))
    step(sprintf("%d parse failures", nrow(pf)))

    # exclusion labels
    lab <- copy(B$labels)[, link_id := lid(nurl)]
    temp("imp_lab", lab[, .(link_id, rule_kind, rule_key, source, reason, deleted_at)])
    DBI::dbExecute(con, sprintf("
      INSERT INTO cleaning.exclusion_labels (link_id, rule_kind, rule_key, run_id, labeled_at, legacy_source_file, legacy_reason, legacy_deleted_at)
      SELECT link_id, rule_kind, rule_key, %s, coalesce(deleted_at, now()), source, reason, deleted_at FROM imp_lab", run_id("cleaning")))
    step(sprintf("%d exclusion labels", nrow(lab)))

    # Phase 1 discovery
    temp("imp_disc", B$discovery)
    DBI::dbExecute(con, sprintf("
      INSERT INTO links.sitemap_discovery (run_id, domain, outlet_id, robots_url, candidate_url, source, http_status, decision, reason, checked_at)
      SELECT %s, domain, outlet_id::bigint, robots_url, candidate_url, source, http_status, decision, reason, '2025-06-01 12:00:00+00'
      FROM imp_disc", run_id("discovery")))

    # integrity before committing: errors abort, warnings are reported
    problems <- as.data.table(DBI::dbGetQuery(con, "SELECT check_name, severity, count(*) AS n FROM dashboard.integrity_checks GROUP BY 1, 2 ORDER BY 2, 3 DESC"))
    if (nrow(problems)) { say("Integrity checks:"); print(problems) }
    if (any(problems$severity == "error")) stop("integrity errors: the import is rolled back")
    counts <- DBI::dbGetQuery(con, "
      SELECT (SELECT count(*) FROM links.links) AS links, (SELECT count(*) FROM links.link_sightings) AS sightings,
             (SELECT count(*) FROM articles.articles) AS articles, (SELECT count(*) FROM ops.requests) AS requests,
             (SELECT count(*) FROM cleaning.exclusion_labels) AS labels, (SELECT count(*) FROM ops.run_links) AS run_links")
    DBI::dbExecute(con, "UPDATE ops.runs SET status = 'done', finished_at = now(), heartbeat_at = now(), counts = $2::jsonb WHERE run_id = $1",
                   params = list(imp, as.character(jsonlite::toJSON(as.list(counts), auto_unbox = TRUE))))
    step("checks passed, committing")
  })
  attr(written_files, "committed") <- TRUE
  invisible(TRUE)
}

run_import <- function() {
  con <- db_connect("owner", target)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  if (DBI::dbGetQuery(con, "SELECT count(*) AS n FROM ops.runs WHERE kind = 'import' AND label = $1 AND status = 'done'",
                      params = list(import_label))$n > 0) stop("The thesis data is already imported into this database.")
  config_sync(con)
  config_sync_user_agents(con)
  B <- import_build(con)
  import_report(B)
  if (dry_run) { say("\nDry run: nothing written."); return(invisible(B)) }
  say("\nWriting into %s (raw files under %s) ...", target, raw_root)
  import_write(con, B)
  say("\nDone. Verify: Rscript tools/db_check.R --db %s", target)
  invisible(B)
}

status <- tryCatch({ run_import(); 0L }, error = function(e) { message("Import failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
