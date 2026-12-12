# ==============================================================================
# pipeline/3_cleaning/run.R: one cleaning run (CLEAN-2)
# ==============================================================================
#
# Purpose:   Local cleaning, no requests:
#            1. exclusion labels: every link in links.links that a rule of
#               config/rules/exclusions.yaml hits gets one label per hit, with
#               the rule file's version (cleaning.exclusion_labels). A label keeps
#               the link out of the articles queue and the corpus; nothing is
#               deleted (A-43, A-44). Existing labels are never duplicated.
#               New (CLEAN-3, Q-35 fixed 2026-12-11): a label the rules no longer
#               give is lifted (lifted_at, lift_reason; the row stays): a label of
#               this code whose rule no longer hits, and a thesis path-rule label
#               (legacy) of a link the thesis matcher hits but the fixed matcher
#               does not (legacy labels the old rules cannot explain stay);
#            2. duplicate texts: a current article whose text (sha256) equals an
#               earlier one gets the label duplicate_text, pointing to the
#               original (cleaning.article_labels, method text_sha256_v1). The
#               original is the earliest published one, links without an
#               exclusion first.
#            3. in_window needs no labels: cleaning.article_windows computes it
#               from the publication date in Europe/Berlin (G-08).
#            A dry run reports what would be labelled and writes nothing.
# Inputs:    a writer connection.
# Outputs:   list(run_id, status, summary) or, for a dry run, the report.
# Side effects: database writes (labels, run record).
# ==============================================================================

#' Labels a run would add, compared with the labels already there
clean_plan <- function(con, rules = exclusion_load_rules()) {
  links <- DBI::dbGetQuery(con, "SELECT l.link_id, l.url, o.domain FROM links.links l JOIN config.outlets o USING (outlet_id)")
  gone410 <- DBI::dbGetQuery(con, "SELECT DISTINCT link_id FROM ops.requests WHERE outcome = 'http_error_410' AND link_id IS NOT NULL")$link_id
  hits <- exclusion_rule_hits(links, rules, gone410)
  labels <- DBI::dbGetQuery(con, "SELECT label_id, link_id, rule_kind, rule_key, legacy_source_file IS NOT NULL AS legacy
                                  FROM cleaning.exclusion_labels WHERE lifted_at IS NULL")
  have <- labels[!labels$legacy, , drop = FALSE]
  key <- function(d) paste(d$link_id, d$rule_kind, d$rule_key)
  new <- hits[!key(hits) %in% key(have), , drop = FALSE]
  excluded_before <- unique(labels$link_id)
  newly_excluded <- setdiff(unique(new$link_id), excluded_before)
  # labels the rules no longer give (Q-35 fixed): own labels whose rule does not hit any more; thesis path-rule labels
  # of links that the thesis matcher hits and the fixed one does not
  legacy_path <- labels$legacy & labels$rule_kind == "path_rule"
  old_hit <- if (any(legacy_path)) {
    lp <- links[links$link_id %in% labels$link_id[legacy_path], , drop = FALSE]
    oh <- exclusion_rule_hits(lp, rules, thesis_paths = TRUE)
    unique(oh$link_id[oh$rule_kind == "path_rule"])
  } else numeric()
  path_now <- unique(hits$link_id[hits$rule_kind == "path_rule"])
  lift <- labels[(!labels$legacy & labels$rule_kind %in% c("exact_url", "path_rule", "special_rule", "http_410") &
                    !key(labels) %in% key(hits)) |
                   (legacy_path & labels$link_id %in% old_hit & !labels$link_id %in% path_now), , drop = FALSE]
  still <- unique(c(labels$link_id[!labels$label_id %in% lift$label_id], new$link_id))
  restored <- setdiff(unique(lift$link_id), still)
  list(hits = hits, new = new, newly_excluded = newly_excluded, links = links, lift = lift, restored = restored)
}

#' Run (or plan, with dry_run = TRUE) one cleaning run
clean_run <- function(con, dry_run = FALSE, started_by = "terminal", label = NULL) {
  config_sync(con)
  plan <- clean_plan(con)
  dom <- plan$links$domain[match(plan$newly_excluded, plan$links$link_id)]
  rdom <- plan$links$domain[match(plan$restored, plan$links$link_id)]
  report <- list(rule_hits = nrow(plan$hits), new_labels = nrow(plan$new),
                 new_labels_by_kind = as.list(table(plan$new$rule_kind)),
                 links_newly_excluded = length(plan$newly_excluded),
                 newly_excluded_by_outlet = sort(table(dom), decreasing = TRUE),
                 labels_lifted = nrow(plan$lift), links_restored = length(plan$restored),
                 restored_by_outlet = sort(table(rdom), decreasing = TRUE))
  if (dry_run) return(report)

  r <- run_start(con, "cleaning", label = label %||% "Cleaning", parameters = list(rules = "config/rules/exclusions.yaml"),
                 started_by = started_by)
  rv <- r$versions$rule_version_id[r$versions$path == "config/rules/exclusions.yaml"]
  if (length(rv) != 1) stop("config/rules/exclusions.yaml has no registered version")
  res <- tryCatch(DBI::dbWithTransaction(con, {
    n_labels <- 0L
    if (nrow(plan$new)) {
      DBI::dbWriteTable(con, "cl_new", plan$new, temporary = TRUE, overwrite = TRUE,
                        field.types = c(link_id = "bigint", rule_kind = "text", rule_key = "text"))
      n_labels <- DBI::dbExecute(con, "
        INSERT INTO cleaning.exclusion_labels (link_id, rule_kind, rule_key, rule_version_id, run_id, labeled_at)
        SELECT link_id, rule_kind, rule_key, $1, $2, now() FROM cl_new
        ON CONFLICT DO NOTHING", params = list(rv, r$run_id))
    }
    n_dup <- DBI::dbExecute(con, "
      WITH base AS (
        SELECT a.article_id, a.text_sha256, a.published_at,
               EXISTS (SELECT 1 FROM cleaning.exclusion_labels e WHERE e.link_id = a.link_id AND e.lifted_at IS NULL) AS excluded
        FROM articles.articles a
        WHERE a.is_current),
      cur AS (
        SELECT article_id, text_sha256, first_value(article_id) OVER w AS original_id, row_number() OVER w AS rn
        FROM base
        WINDOW w AS (PARTITION BY text_sha256 ORDER BY excluded, published_at, article_id))
      INSERT INTO cleaning.article_labels (article_id, label, related_article_id, method_version, run_id, labeled_at, details)
      SELECT article_id, 'duplicate_text', original_id, 'text_sha256_v1', $1, now(), jsonb_build_object('text_sha256', text_sha256)
      FROM cur WHERE rn > 1
      ON CONFLICT (article_id, label, method_version) DO NOTHING", params = list(r$run_id))
    n_lifted <- 0L
    if (nrow(plan$lift)) {                                            # Q-35 fixed: labels the rules no longer give
      n_lifted <- DBI::dbExecute(con, "
        UPDATE cleaning.exclusion_labels SET lifted_at = now(), lifted_by_run_id = $2,
               lift_reason = format('the exclusion rules no longer hit this link (rule file version %s)', $3::bigint)
        WHERE label_id = ANY ($1::bigint[]) AND lifted_at IS NULL",
        params = list(paste0("{", paste(plan$lift$label_id, collapse = ","), "}"), r$run_id, rv))
    }
    list(labels = n_labels, duplicates = n_dup, lifted = n_lifted)
  }), error = function(e) e)
  if (inherits(res, "error")) {
    run_finish(con, r$run_id, "failed", error_message = conditionMessage(res))
    return(list(run_id = r$run_id, status = "failed", summary = report, error = conditionMessage(res)))
  }
  summary <- c(report[c("rule_hits", "new_labels", "new_labels_by_kind", "links_newly_excluded", "labels_lifted", "links_restored")],
               list(labels_written = res$labels, duplicate_labels_written = res$duplicates, labels_lifted_written = res$lifted))
  run_finish(con, r$run_id, "done", counts = list(summary = summary))
  list(run_id = r$run_id, status = "done", summary = summary, newly_excluded_by_outlet = report$newly_excluded_by_outlet,
       restored_by_outlet = report$restored_by_outlet)
}
