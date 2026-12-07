# ==============================================================================
# core/blocks.R: block records (TODO CORE-6)
# ==============================================================================
#
# Purpose:   Which outlet blocked which identity (VPN IP), when, with what
#            evidence (G-03). The stages call block_record() when a session is
#            killed, an outlet is stopped for the run or all sessions are
#            exhausted (old 04/08, A-16...A-19), and in the links stage on
#            slow mode or hard-block handling (L-22, L-23). block_recent()
#            answers "was this IP blocked by these outlets recently?".
# Inputs:    the run's buffer; a connection for the lookup.
# Outputs:   buffer rows (uploaded to ops.blocks); a data frame of blocks.
# Side effects: none when sourced.
# ==============================================================================

#' Record a block in the buffer
#' @param kind http_403, http_429, bot_page, network_errors, session_killed,
#'   outlet_stopped, sessions_exhausted, soft_block_mode, hard_block
#' @param evidence a named list (counts, last reason, level, ...)
block_record <- function(buf, outlet_id, ip_address, kind, evidence = list(), session_slot = NA_integer_,
                         first_request_seq = NA_integer_, last_request_seq = NA_integer_) {
  buffer_write(buf, "blocks", data.frame(
    outlet_id = outlet_id, ip_address = ip_address %||% NA_character_, session_slot = session_slot,
    detected_at = buffer_time(Sys.time()), kind = kind,
    evidence = as.character(jsonlite::toJSON(evidence, auto_unbox = TRUE, null = "null")),
    first_request_seq = first_request_seq, last_request_seq = last_request_seq))
}

#' Blocks of this IP by these outlets within the last `days` days
#' @return data.frame(domain, kind, n, last_detected_at)
block_recent <- function(con, ip_address, outlet_ids = NULL, days = 7) {
  ids <- if (is.null(outlet_ids)) NA_character_ else paste0("{", paste(outlet_ids, collapse = ","), "}")
  DBI::dbGetQuery(con, "
    SELECT o.domain, b.kind, count(*) AS n, max(b.detected_at) AS last_detected_at
    FROM ops.blocks b
    JOIN ops.identities i ON i.identity_id = b.identity_id
    JOIN config.outlets o ON o.outlet_id = b.outlet_id
    WHERE i.ip_address = $1::inet AND b.detected_at > now() - make_interval(days => $2)
      AND ($3::bigint[] IS NULL OR b.outlet_id = ANY ($3::bigint[]))
    GROUP BY o.domain, b.kind ORDER BY max(b.detected_at) DESC",
    params = list(ip_address, as.integer(days), ids))
}
