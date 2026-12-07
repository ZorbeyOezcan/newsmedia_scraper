# ==============================================================================
# core/claims.R: claim work for a run, release it afterwards (TODO CORE-3)
# ==============================================================================
#
# Purpose:   A claim is a row in ops.run_links (the run's chunk, with the
#            request order). The database allows one open claim per link, so
#            two runs can never take the same link. Which links to take is the
#            stage's decision (pipeline/2_articles/, starting from
#            links.eligible_links()); this file only claims and releases.
# Inputs:    a writer connection, a run id, link ids in request order.
# Outputs:   the claimed links (a link another run holds is left out).
# Side effects: none when sourced; the functions write ops.run_links.
# ==============================================================================

#' Claim links for a run, in the given order (position 1, 2, ...)
#' @return data.frame(link_id, position) of the links actually claimed
claim_links <- function(con, run_id, link_ids) {
  if (length(link_ids) == 0) return(data.frame(link_id = numeric(), position = integer()))
  df <- data.frame(link_id = as.numeric(link_ids), position = seq_along(link_ids))
  DBI::dbWithTransaction(con, {
    DBI::dbWriteTable(con, "claim_input", df, temporary = TRUE, overwrite = TRUE)
    got <- DBI::dbGetQuery(con, "
      INSERT INTO ops.run_links (run_id, link_id, position)
      SELECT $1, link_id::bigint, position FROM claim_input ORDER BY position
      ON CONFLICT DO NOTHING
      RETURNING link_id, position", params = list(run_id))
    DBI::dbExecute(con, "DROP TABLE claim_input")
    got[order(got$position), ]
  })
}

#' Release a run's claims; each link's result is its status now, or
#' 'skipped' if the run sent no request for it (old rule A-20: a skipped link
#' stays untouched and comes back in a later chunk)
claim_release_run <- function(con, run_id) {
  DBI::dbExecute(con, "
    UPDATE ops.run_links rl
    SET released_at = now(),
        result_status = CASE WHEN EXISTS (SELECT 1 FROM ops.requests q WHERE q.run_id = rl.run_id AND q.link_id = rl.link_id)
                             THEN (SELECT status FROM links.links l WHERE l.link_id = rl.link_id)
                             ELSE 'skipped' END
    WHERE rl.run_id = $1 AND rl.released_at IS NULL", params = list(run_id))
}
