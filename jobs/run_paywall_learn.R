# ==============================================================================
# jobs/run_paywall_learn.R: learn paywall markers from sample pages (TODO ART-10; old setup_paywall_rules, A-51)
# ==============================================================================
#
# Purpose:   Entry point of a paywall learning run (pipeline/2_articles/paywall_learn.R):
#            the sample pages of config/rules/paywall_samples.yaml (live, or the
#            pages the thesis learner stored), the markers found only on paywalled
#            pages, a proposal per outlet and a comparison with the current rules
#            (does each rule flag every paywalled sample and no free one?). It never
#            edits config/rules/paywall.yaml: it writes a proposal
#            (data/logs/paywall/run_<id>_proposal.yaml) and prints the comparison;
#            adopting a rule is Zorbey's decision. Use it when an outlet is added,
#            or when articles of an outlet are suddenly all free or all paywalled.
#            Live mode sends requests to news sites: refuses to start without a confirmed VPN.
# Inputs:    --outlets a.de,b.de   (default: every outlet of the sample list)
#            --from-thesis         learn from the thesis's stored sample pages (offline, no request)
#            --dry-run             show the sample counts, send nothing
#            --db main|test
# Outputs:   one run in ops.runs (kind paywall_setup); exit status 0 if done, 1 otherwise.
# ==============================================================================

source(here::here("core", "load.R"))
project_load()

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(name, default = NULL) if (name %in% args) args[which(args == name) + 1] else default

main <- function() {
  con <- db_connect("writer", arg_value("--db", "main"))
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  outlets <- if (is.null(arg_value("--outlets"))) NULL else strsplit(arg_value("--outlets"), ",", fixed = TRUE)[[1]]
  source <- if ("--from-thesis" %in% args) "thesis" else "live"
  res <- articles_paywall_learn_run(con, source = source, outlets = outlets, dry_run = "--dry-run" %in% args,
                                    started_by = Sys.getenv("NEWS_STARTED_BY", "terminal"))
  if ("--dry-run" %in% args) {
    cat(sprintf("%d outlet(s), %d request(s) (%s):\n", nrow(res$plan), res$requests, source))
    print(res$plan, row.names = FALSE)
    return(0L)
  }
  if (res$status == "done") {
    cat("\nSample pages:\n"); print(table(res$pages$outcome))
    cat("\nPer outlet (now / proposed = how many paywalled and free samples the current / proposed rule flags):\n")
    cmp <- res$comparison
    cmp$now <- sprintf("%s/%s of %s/%s", cmp$now_flags_paywalled, cmp$now_flags_free, cmp$samples_paywalled, cmp$samples_free)
    cmp$proposed <- ifelse(is.na(cmp$proposed_flags_paywalled), "-",
                           sprintf("%s/%s", cmp$proposed_flags_paywalled, cmp$proposed_flags_free))
    print(cmp[, c("domain", "decision", "state", "markers_now", "markers_proposed", "now", "proposed")], row.names = FALSE)
    cat("\nProposal (nothing was changed):", res$file, "\n")
  } else {
    cat("Failed:", res$error, "\n")
  }
  cat(sprintf("Run %s: %s.\n", res$run_id, res$status))
  if (res$status == "done") 0L else 1L
}

status <- tryCatch(main(), error = function(e) { message("Paywall learning run failed: ", conditionMessage(e)); 1L })
quit(save = "no", status = status)
