# ==============================================================================
# pipeline/2_articles/chunk.R: which links a run takes, in which order (old 02)
# ==============================================================================
#
# Purpose:   Translates func_02_build_chunk() (A-12, A-13): from the eligible
#            links (links.eligible_links(): pending + retry, not excluded, not
#            claimed) take `size` links, each outlet's quota proportional to its
#            eligible links (rounding gap filled by a weighted draw among
#            outlets with spare links), a random sample within each outlet,
#            then interleaved round-robin in a shuffled outlet order, so
#            consecutive requests go to different outlets.
# Inputs:    data.frame(link_id, outlet_id, ...) of eligible links.
# Outputs:   the chosen rows in request order.
# Side effects: none when sourced; uses the random number generator.
# ==============================================================================

#' Choose and order a chunk
#' @param eligible data.frame with at least link_id and outlet_id
#' @param size number of links (NULL: ceiling(n * proportion))
articles_build_chunk <- function(eligible, size = NULL, proportion = 0.1) {
  n_total <- nrow(eligible)
  if (n_total == 0) stop("No eligible links for this window and these outlets.")
  size <- if (is.null(size)) ceiling(n_total * proportion) else min(size, n_total)
  if (size < 1) stop("Chunk size must be at least 1.")
  counts <- table(eligible$outlet_id)
  quota <- pmin(round(as.numeric(counts) / n_total * size), as.numeric(counts))
  names(quota) <- names(counts)
  gap <- size - sum(quota)
  while (gap > 0) {
    spare <- as.numeric(counts) - quota
    if (sum(spare) == 0) break
    pick <- sample(names(quota), 1, prob = spare / sum(spare))
    quota[pick] <- quota[pick] + 1
    gap <- gap - 1
  }
  parts <- lapply(names(quota)[quota > 0], function(o) {
    rows <- eligible[as.character(eligible$outlet_id) == o, , drop = FALSE]
    rows <- rows[sample.int(nrow(rows), quota[[o]]), , drop = FALSE]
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
