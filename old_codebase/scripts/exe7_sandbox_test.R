# EXE-7: end-to-end sandbox scrape test.
#
# Goal: verify that after the EXE-1..6 refactor, Phase 3 can run a real
# request -> parse -> route -> store cycle end-to-end with ZERO writes to
# `data/`. Everything writes under `NEWS_SCRAPER_DATA_ROOT`.
#
# Design:
#   * Sandbox lives in a temp directory, created fresh on every run.
#   * We copy config files (parser rules, paywall rules, bot rules,
#     user_agents, header_params, codebook) from the real `data/` into the
#     sandbox. These are read-only inputs the pipeline treats as fixed.
#   * We seed a tiny `input.rds` with 10 URLs (5 each from 2 safe domains).
#     The chosen URLs are already in the real corpus, so the output can be
#     compared against known-good rows.
#   * Aggressiveness level 5 -> never block a domain mid-run.
#   * Real data/ folder is never touched (verified via mtime snapshots).
#
# Usage:
#   Rscript --vanilla old_codebase/scripts/exe7_sandbox_test.R

suppressPackageStartupMessages({
  library(here)
  library(data.table)
})

# --- 1. Sandbox setup -------------------------------------------------------

project_root <- here::here()
real_data    <- file.path(project_root, "data")
sandbox      <- tempfile(pattern = "newsmedia_sandbox_")
sandbox_data <- file.path(sandbox, "data")
dir.create(sandbox_data, recursive = TRUE)
# On macOS /var -> /private/var; normalize so later comparison lines up.
sandbox      <- normalizePath(sandbox, mustWork = TRUE)
sandbox_data <- normalizePath(sandbox_data, mustWork = TRUE)

# Mirror the real layout
layout <- c(
  "get_articles_data/input",
  "get_articles_data/config",
  "get_articles_data/logs",
  "get_articles_data/logs/chunks",
  "get_articles_data/output/final_data",
  "get_articles_data/output/discarded",
  "parsing_debug_error",
  "get_links_data/01_sitemap_scraper_data",
  "get_links_data/02_urlset_scraper_data",
  "get_links_data/03_urlset_scraper_post_processing"
)
for (p in layout) dir.create(file.path(sandbox_data, p), recursive = TRUE)

message("Sandbox: ", sandbox_data)

# --- 2. Copy read-only configs into the sandbox -----------------------------

copy_one <- function(rel_path) {
  src <- file.path(real_data, rel_path)
  dst <- file.path(sandbox_data, rel_path)
  if (!file.exists(src)) {
    message("  SKIP (missing): ", rel_path)
    return(invisible(FALSE))
  }
  if (file.info(src)$isdir) {
    # Recursive copy
    dir.create(dst, recursive = TRUE, showWarnings = FALSE)
    file.copy(src, dirname(dst), recursive = TRUE, overwrite = TRUE)
  } else {
    file.copy(src, dst, overwrite = TRUE)
  }
}

copies <- c(
  "get_articles_data/config/06_parser_rules_fetched.rds",
  "get_articles_data/config/06_paywall_rules_generated.rds",
  "get_articles_data/config/06_bot_detection_rules.rds",
  "get_articles_data/config/06_parser_overview.rds",
  "get_articles_data/config/06_paywall_overview.rds",
  "get_articles_data/config/06_paywall_rules_overview.rds",
  "get_articles_data/config/user_agents.rds",
  "get_articles_data/config/header_params.rds",
  "get_articles_data/logs/codebook.xlsx"
)
for (c in copies) copy_one(c)

# --- 3. Seed a tiny input.rds -----------------------------------------------
# Pick URLs that already exist in the real final_data.rds so we can diff.

real_input      <- readRDS(file.path(real_data, "get_articles_data", "input", "input.rds"))
real_final_data <- readRDS(file.path(real_data, "get_articles_data", "output", "final_data", "final_data.rds"))
setDT(real_input); setDT(real_final_data)

SANDBOX_DOMAINS <- c("heise.de", "kreiszeitung.de")
URLS_PER_DOMAIN <- 5

# For each sandbox domain, pick URLs that are both in input.rds (processed=T)
# and in final_data.rds (so we have a ground-truth parsed row).
set.seed(42)  # reproducible pick
seed_rows <- rbindlist(lapply(SANDBOX_DOMAINS, function(d) {
  candidates <- real_input[domain == d & processed == TRUE &
                             url %in% real_final_data$url]
  if (nrow(candidates) < URLS_PER_DOMAIN) {
    stop(sprintf("Not enough comparable URLs for %s (have %d, need %d).",
                 d, nrow(candidates), URLS_PER_DOMAIN))
  }
  candidates[sample(.N, URLS_PER_DOMAIN)]
}))

# Reset flags so the sandbox treats them as fresh work
seed_rows[, `:=`(processed = FALSE, error = FALSE, retry = FALSE,
                 parse_error = FALSE)]
setDT(seed_rows)
saveRDS(seed_rows, file.path(sandbox_data, "get_articles_data", "input", "input.rds"))

# Pre-create empty parse_error.rds so func_09_process_parse_errors() has a file
empty_pe <- data.table(
  id = integer(), domain = character(), url = character(),
  timestamp_scraped = as.POSIXct(character()),
  date_time = as.POSIXct(character()),
  author = character(), headline = character(), text = character(),
  paywall = logical(), html_content = character()
)
saveRDS(empty_pe, file.path(sandbox_data, "parsing_debug_error", "parse_error.rds"))
message("Seeded input.rds with ", nrow(seed_rows), " URLs across ",
        length(SANDBOX_DOMAINS), " domains.")
print(seed_rows[, .N, by = domain])

# --- 4. Snapshot real data/ mtimes for a write-safety check -----------------

real_file_mtimes <- function() {
  all_files <- list.files(real_data, recursive = TRUE, full.names = TRUE)
  structure(file.info(all_files)$mtime, names = all_files)
}
mtimes_before <- real_file_mtimes()

# --- 5. Point the config layer at the sandbox -------------------------------

Sys.setenv(NEWS_SCRAPER_DATA_ROOT = sandbox_data)
source(here::here("old_codebase", "R", "00_config.R"))
paths <- get_module_paths()
stopifnot("data root did not switch to sandbox" = identical(paths$data, sandbox_data))
message("Config now sees data root as: ", paths$data)

# --- 6. Load the pipeline ---------------------------------------------------

source(here::here("old_codebase", "R", "01_load_pipeline.R"))
message("Loaded ", length(ls(pattern = "^func_", envir = globalenv())),
        " func_* functions.")

# --- 7. Build a chunk, initialise structures, run the loop ------------------

aggressiveness_level <- 5
current_chunk <- func_02_build_chunk(
  domains        = SANDBOX_DOMAINS,
  absolute_links = nrow(seed_rows)
)
chunk_dt <- get(current_chunk, envir = .GlobalEnv)
message("Chunk: ", current_chunk, " with ", nrow(chunk_dt), " URLs.")

func_09_init_data_structures(current_chunk)
func_04_initialize_session_pool()
func_08_initialize_tracker(unique(chunk_dt$domain))

# Skip func_03_initialzie_vpn_connnection(): no VPN in the sandbox. The IP
# that lands in logs will be whatever the request_log picks up from the vpn
# log (likely NA or the newest entry); that's fine for a smoke test.

# --- 8. Scrape loop ---------------------------------------------------------

message("\n=== Starting scrape loop ===")
for (i in seq_len(nrow(chunk_dt))) {
  link_info <- chunk_dt[i]
  message(sprintf("[%d/%d] %s", i, nrow(chunk_dt), link_info$url))

  request_package <- func_04_prepare_request(
    id = link_info$id, url = link_info$url, domain = link_info$domain,
    chunk_dt = chunk_dt, aggressiveness_level = aggressiveness_level
  )

  if (isTRUE(request_package$success)) {
    response_result <- func_05_execute_request(
      request_package = request_package,
      chunk_name = current_chunk,
      worker_id = 1
    )
    analysis_result <- func_07_analyze_response(
      response_result = response_result,
      chunk_name = current_chunk
    )
    message(sprintf("  -> %s (%s)",
                    toupper(analysis_result$action),
                    analysis_result$response_analysis))
  } else {
    message("  -> SKIPPED (", request_package$message, ")")
  }
  Sys.sleep(2)  # ethics: be polite
}

# --- 9. Persist chunk results ----------------------------------------------

func_09_clean_dupes()
func_09_fill_output(current_chunk)
func_09_process_parse_errors()
func_09_update_input()

# --- 10. Verification -------------------------------------------------------

sandbox_final <- file.path(sandbox_data, "get_articles_data", "output",
                           "final_data", "final_data.rds")

cat("\n", paste(rep("=", 70), collapse = ""), "\n", sep = "")
cat("=== VERIFICATION ===\n")

if (!file.exists(sandbox_final)) {
  cat("FAIL: sandbox final_data.rds was never created.\n")
} else {
  sand_fd <- as.data.table(readRDS(sandbox_final))
  cat(sprintf("Sandbox final_data: %d rows across %d domains.\n",
              nrow(sand_fd), length(unique(sand_fd$domain))))

  # Compare each sandbox row with the real-corpus row for the same URL
  compared <- merge(
    sand_fd[, .(url, s_headline = headline, s_text = text,
                s_date = date_time, s_paywall = paywall)],
    real_final_data[, .(url, r_headline = headline, r_text = text,
                        r_date = date_time, r_paywall = paywall)],
    by = "url"
  )

  compared[, text_match     := !is.na(s_text) & !is.na(r_text) & s_text == r_text]
  compared[, headline_match := !is.na(s_headline) & !is.na(r_headline) &
                                s_headline == r_headline]
  compared[, date_match     := identical(s_date, r_date) |
                                abs(as.numeric(s_date) - as.numeric(r_date)) < 1]

  cat(sprintf("\nMatched %d sandbox rows with real corpus:\n", nrow(compared)))
  cat(sprintf("  text identical:     %d / %d\n",
              sum(compared$text_match, na.rm = TRUE), nrow(compared)))
  cat(sprintf("  headline identical: %d / %d\n",
              sum(compared$headline_match, na.rm = TRUE), nrow(compared)))

  if (nrow(compared) > 0) {
    cat("\nSample row (first match):\n")
    r <- compared[1]
    cat("  url:        ", r$url, "\n", sep = "")
    cat("  sandbox HL: ", substr(r$s_headline, 1, 80), "\n", sep = "")
    cat("  corpus  HL: ", substr(r$r_headline, 1, 80), "\n", sep = "")
    cat("  text match: ", r$text_match,
        " (sandbox ", nchar(r$s_text %||% ""), " bytes vs corpus ",
        nchar(r$r_text %||% ""), " bytes)\n", sep = "")
  }
}

# --- 11. Write-safety: real data/ must be byte-untouched --------------------

mtimes_after <- real_file_mtimes()
changed_real <- names(mtimes_before)[!is.na(mtimes_after[names(mtimes_before)]) &
                                     mtimes_before != mtimes_after[names(mtimes_before)]]

cat("\n", paste(rep("=", 70), collapse = ""), "\n", sep = "")
if (length(changed_real) == 0) {
  cat("WRITE-SAFETY: real data/ is UNTOUCHED (no file mtimes changed).\n")
} else {
  cat("WRITE-SAFETY FAIL: ", length(changed_real), " files in real data/ changed!\n",
      sep = "")
  for (f in head(changed_real, 10)) cat("  ", f, "\n", sep = "")
}

cat("\nSandbox left at: ", sandbox, "\n", sep = "")
cat("(delete with: rm -rf '", sandbox, "')\n", sep = "")
