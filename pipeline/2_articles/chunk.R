# ==============================================================================
# pipeline/2_articles/chunk.R: which links a run takes, in which order (old 02)
# ==============================================================================
#
# Purpose:   Translates func_02_build_chunk() (A-12, A-13): from the eligible
#            links (links.eligible_links(): pending + retry, not excluded, not
#            claimed) take `size` links, split over the outlets by
#            quota_allocate() (core/quotas.R), pick the links within each
#            outlet, then interleave them round-robin in a shuffled outlet
#            order, so consecutive requests go to different outlets.
#            The thesis rule is the default: proportional split, a random
#            sample within each outlet. Since ART-11 (Zorbey, 2026-12-11) a run
#            can also split equally or by a number per outlet, and take an
#            outlet's oldest or newest links first (by the date the sitemaps
#            gave them; undated links last). Neither changes which links
#            belong to the corpus, only which are scraped first.
# Inputs:    data.frame(link_id, outlet_id, ...) of eligible links; for the
#            oldest / newest order also link_date.
# Outputs:   the chosen rows in request order.
# Side effects: none when sourced; uses the random number generator.
# ==============================================================================

#' The orders within an outlet that articles_pick_links() knows
articles_link_orders <- function() c("random", "oldest", "newest")

#' Choose and order a chunk
#' @param eligible data.frame with at least link_id and outlet_id (and link_date for oldest / newest)
#' @param size number of links (NULL: ceiling(n * proportion)); not used by spread = "custom"
#' @param spread "proportional" (thesis), "equal" or "custom" (core/quotas.R)
#' @param custom spread = "custom": named numbers per outlet_id (as character)
#' @param link_order which links of an outlet first: "random" (thesis), "oldest", "newest"
articles_build_chunk <- function(eligible, size = NULL, proportion = 0.1, spread = "proportional", custom = NULL,
                                 link_order = "random") {
  n_total <- nrow(eligible)
  if (n_total == 0) stop("No eligible links for this window and these outlets.")
  link_order <- match.arg(link_order, articles_link_orders())
  if (spread != "custom") {
    size <- if (is.null(size)) ceiling(n_total * proportion) else min(size, n_total)
    if (size < 1) stop("Chunk size must be at least 1.")
  }
  counts <- table(eligible$outlet_id)
  if (spread == "custom") {                      # an outlet without open links takes none
    custom <- custom[names(custom) %in% names(counts)]
    if (!length(custom)) stop("None of the domains with a number has open links.")
  }
  quota <- quota_allocate(stats::setNames(as.numeric(counts), names(counts)), size, spread, custom)
  if (sum(quota) == 0) stop("The numbers per domain take no link.")
  parts <- lapply(names(quota)[quota > 0], function(o) {
    rows <- eligible[as.character(eligible$outlet_id) == o, , drop = FALSE]
    rows <- articles_pick_links(rows, quota[[o]], link_order)
    rows$seq_in_outlet <- seq_len(nrow(rows))
    rows
  })
  chunk <- do.call(rbind, parts)
  order_of_outlets <- sample(unique(as.character(chunk$outlet_id)))
  chunk$outlet_rank <- match(as.character(chunk$outlet_id), order_of_outlets)
  chunk <- chunk[order(chunk$seq_in_outlet, chunk$outlet_rank), , drop = FALSE]
  chunk$seq_in_outlet <- NULL; chunk$outlet_rank <- NULL
  rownames(chunk) <- NULL
  chunk
}

#' Pick n links of one outlet: a random sample (thesis), or the oldest / newest by
#' link_date (undated links last, ties by link_id), in that order
articles_pick_links <- function(rows, n, link_order = "random") {
  if (link_order == "random") return(rows[sample.int(nrow(rows), n), , drop = FALSE])
  if (!"link_date" %in% names(rows)) stop("The order '", link_order, "' needs the links' dates (column link_date).")
  d <- as.numeric(as.Date(rows$link_date))
  key <- if (link_order == "oldest") order(is.na(d), d, rows$link_id) else order(is.na(d), -d, rows$link_id)
  rows[key[seq_len(n)], , drop = FALSE]
}
