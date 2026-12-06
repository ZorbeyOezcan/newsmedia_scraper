# ==============================================================================
# tools/paperboy_vendor.R: copy paperboy's parser files into config/parsers/
# ==============================================================================
#
# Purpose:   Every parsing rule of the project comes from the paperboy package
#            (github.com/JBGruber/paperboy, GPL-3, by Johannes B. Gruber and
#            contributors). This tool copies a snapshot of it into git:
#              config/parsers/paperboy/deliver/deliver_*.R   all parser files, unchanged
#              config/parsers/paperboy/helpers/              utils.R, html_search.R
#              config/parsers/paperboy/COPYING               the GPL-3 licence text
#              config/parsers/paperboy/UPSTREAM.yaml         commit, date, every parser
#                                                            and README entry
#            The snapshot is what pipeline/2_articles/parsers.R runs and what
#            the robustness check (jobs/run_parser_check.R) compares with.
#            Re-vendoring is a deliberate step: which version an outlet uses is
#            set per outlet in config/outlets.yaml (parser:), and switching a
#            thesis outlet to a newer upstream parser is a methodological
#            change (TODO ART-7).
# Inputs:    --source <dir>  use an existing paperboy clone instead of fetching
#            --dry-run       only report what would change
# Outputs:   the files above; a report of changed/new/removed parsers.
# Run:       Rscript tools/paperboy_vendor.R [--dry-run] [--source <dir>]
# ==============================================================================

source(here::here("pipeline", "2_articles", "parsers.R"))
source(here::here("pipeline", "2_articles", "parser_check.R"))

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0 || is.na(x[1])) y else x

args    <- commandArgs(trailingOnly = TRUE)
dry_run <- "--dry-run" %in% args
src_arg <- if ("--source" %in% args) args[which(args == "--source") + 1] else NA_character_

vendor_paperboy <- function(source_dir, dry_run) {
  if (is.na(source_dir)) {
    up <- articles_fetch_paperboy()
  } else {
    git <- function(...) system2("git", c("-C", shQuote(source_dir), ...), stdout = TRUE)
    up <- list(dir = source_dir, commit = git("rev-parse", "HEAD"), commit_date = git("log", "-1", "--format=%cI"))
  }
  cat(sprintf("paperboy %s (%s)\n", substr(up$commit, 1, 7), up$commit_date))

  target  <- articles_paperboy_dir()
  up_inv  <- articles_parser_inventory(file.path(up$dir, "R"))
  readme  <- articles_paperboy_readme_table(file.path(up$dir, "README.md"))
  readme$class <- articles_paperboy_class(readme$domain)

  if (anyNA(up_inv$class) || any(up_inv$n_methods != 1)) {
    stop("Upstream files without exactly one pb_deliver_paper method: ",
         paste(up_inv$file[is.na(up_inv$class) | up_inv$n_methods != 1], collapse = ", "))
  }
  all_classes <- unlist(up_inv$classes)
  if (anyDuplicated(all_classes)) stop("Two upstream files define the same class: ",
                                       paste(unique(all_classes[duplicated(all_classes)]), collapse = ", "))

  if (dir.exists(file.path(target, "deliver"))) {
    cmp <- articles_compare_upstream(articles_parser_inventory(file.path(target, "deliver")), up_inv)
    tab <- table(cmp$upstream_status)
    cat("Compared with the vendored snapshot:", paste(names(tab), tab, sep = " ", collapse = ", "), "\n")
    for (st in c("changed_upstream", "new_upstream", "missing_upstream")) {
      if (any(cmp$upstream_status == st)) cat(" ", st, ":", paste(cmp$class[cmp$upstream_status == st], collapse = ", "), "\n")
    }
  } else {
    cat("No vendored snapshot yet:", nrow(up_inv), "parser files would be added.\n")
  }
  if (dry_run) return(invisible(NULL))

  # Mirror the upstream snapshot (the previous one stays in git history).
  dir.create(file.path(target, "deliver"), recursive = TRUE, showWarnings = FALSE)
  dir.create(file.path(target, "helpers"), recursive = TRUE, showWarnings = FALSE)
  old <- list.files(file.path(target, "deliver"), pattern = "^deliver_.*[.]R$", full.names = TRUE)
  unlink(old[!basename(old) %in% up_inv$file])
  stopifnot(all(file.copy(file.path(up$dir, "R", up_inv$file), file.path(target, "deliver"), overwrite = TRUE)))
  stopifnot(all(file.copy(file.path(up$dir, "R", c("utils.R", "html_search.R")), file.path(target, "helpers"), overwrite = TRUE)))
  gpl <- file.path(R.home("share"), "licenses", "GPL-3")
  if (file.exists(gpl)) file.copy(gpl, file.path(target, "COPYING"), overwrite = TRUE)

  parsers <- lapply(seq_len(nrow(up_inv)), function(i) {
    r  <- up_inv[i, ]
    classes <- r$classes[[1]]
    rd <- readme[readme$class %in% classes, ]
    list(
      file              = r$file,
      class             = r$class,
      aliases           = as.list(setdiff(classes, r$class)),
      domains           = as.list(rd$domain),
      readme_status     = if (nrow(rd)) rd$readme_status[match(r$class, rd$class)] %||% rd$readme_status[1] else NA,
      readme_author     = if (nrow(rd)) rd$author[1] else NA,
      sha256            = r$sha256,
      uses_json         = r$uses_json,
      has_complex_logic = r$has_complex_logic,
      extra_outputs     = as.list(r$extra_outputs[[1]]),
      needs             = as.list(r$needs[[1]]),
      old_extraction_issues = as.list(r$static_issues[[1]])
    )
  })
  without_parser <- readme[!readme$class %in% unlist(up_inv$classes), ]
  manifest <- list(
    source       = list(repository = "https://github.com/JBGruber/paperboy", commit = up$commit,
                        commit_date = up$commit_date, vendored_at = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z")),
    licence      = "GPL-3 (see COPYING). paperboy: Johannes B. Gruber and contributors. Files under deliver/ and helpers/ are unchanged copies.",
    how_to_update = "Rscript tools/paperboy_vendor.R [--dry-run]; never edit the files here. Outlet-specific fixes go to config/parsers/custom/<clean_name>.R.",
    parsers      = parsers,
    readme_without_parser = lapply(seq_len(nrow(without_parser)), function(i) as.list(without_parser[i, c("domain", "readme_status", "author")]))
  )
  yaml::write_yaml(manifest, file.path(target, "UPSTREAM.yaml"))
  cat(sprintf("Vendored %d parser files and %d helpers into %s; %d README entries have no parser.\n",
              nrow(up_inv), 2, sub(paste0(here::here(), "/"), "", target), nrow(without_parser)))
  invisible(NULL)
}

status <- tryCatch({ vendor_paperboy(src_arg, dry_run); 0L },
                   error = function(e) { message("Vendoring failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
