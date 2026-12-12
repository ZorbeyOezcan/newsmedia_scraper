# ==============================================================================
# core/quotas.R: how many links each outlet gets in an articles run (ART-11)
# ==============================================================================
#
# Purpose:   The one rule that splits a run's size over its outlets. The
#            articles stage uses it to build the chunk
#            (pipeline/2_articles/chunk.R) and the dashboard uses it for the
#            preview of a run (app/tabs/scrape_articles.R), so the preview
#            shows what the run will take. Three spreads (Zorbey, 2026-12-11):
#            - proportional (the thesis rule, A-13, old func_02_build_chunk):
#              each outlet's share follows its open links, rounded; the
#              rounding gap goes to outlets with spare links, drawn at random
#              weighted by their spare links. As in the old code a rounding
#              surplus is not taken back (the run can take a link or two more);
#            - equal: the same number for every outlet; an outlet with fewer
#              open links gives all of them and the rest is shared among the
#              others, so the run still takes `size` links when it can;
#            - custom: a number per outlet, capped at its open links.
#            Which links within an outlet, and the order of the requests, stay
#            the stage's decision (chunk.R).
# Inputs:    open links per outlet (named numbers), the size, the spread.
# Outputs:   a named integer vector: links per outlet.
# Side effects: none when sourced; the proportional spread draws random
#            numbers unless random = FALSE.
# ==============================================================================

#' The spreads quota_allocate() knows
quota_spreads <- function() c("proportional", "equal", "custom")

#' Links per outlet for one run
#'
#' @param counts named numbers: open links per outlet (names = outlet keys)
#' @param size links in the run (not used by spread = "custom"); capped at sum(counts)
#' @param spread "proportional", "equal" or "custom"
#' @param custom named numbers for spread = "custom" (names among names(counts));
#'   an outlet without a number gets none
#' @param random proportional only: TRUE fills the rounding gap by a weighted
#'   draw (the thesis rule); FALSE gives it to the outlets with the most spare
#'   links (a stable preview)
#' @return named integer vector in the order of counts
quota_allocate <- function(counts, size = NULL, spread = "proportional", custom = NULL, random = TRUE) {
  spread <- match.arg(spread, quota_spreads())
  keys <- names(counts)
  counts <- stats::setNames(as.numeric(counts), keys)
  if (is.null(keys) || anyNA(keys) || anyNA(counts) || any(counts < 0)) {
    stop("counts must be named numbers of 0 or more")
  }
  if (spread == "custom") return(quota_custom(counts, custom))

  if (is.null(size) || length(size) != 1 || is.na(size) || size < 1) stop("The number of links must be at least 1.")
  size <- min(floor(as.numeric(size)), sum(counts))
  quota <- if (spread == "equal") quota_equal(counts, size) else quota_proportional(counts, size, random)
  stats::setNames(as.integer(quota), keys)
}

#' Proportional shares (thesis rule A-13); see the file header
quota_proportional <- function(counts, size, random = TRUE) {
  total <- sum(counts)
  if (total == 0) return(counts * 0)
  quota <- pmin(round(counts / total * size), counts)
  gap <- size - sum(quota)
  while (gap > 0) {
    spare <- counts - quota
    if (sum(spare) == 0) break
    pick <- if (random) sample(names(quota), 1, prob = spare / sum(spare)) else names(spare)[order(-spare, names(spare))][1]
    quota[pick] <- quota[pick] + 1
    gap <- gap - 1
  }
  quota
}

#' Equal shares: every outlet the same number, capped at its open links; what a
#' small outlet cannot take is shared among the others. The last few links (fewer
#' than outlets left) go to the outlets with the most spare links.
quota_equal <- function(counts, size) {
  quota <- counts * 0
  left <- size
  while (left > 0) {
    active <- names(counts)[counts - quota > 0]
    if (!length(active)) break
    share <- floor(left / length(active))
    if (share == 0) {
      spare <- (counts - quota)[active]
      take <- names(spare)[order(-spare, names(spare))][seq_len(left)]
      quota[take] <- quota[take] + 1
      break
    }
    add <- pmin(share, counts[active] - quota[active])
    quota[active] <- quota[active] + add
    left <- left - sum(add)
  }
  quota
}

#' Numbers chosen per outlet, capped at its open links
quota_custom <- function(counts, custom) {
  if (is.null(custom) || !length(custom) || is.null(names(custom))) {
    stop("A number per domain is needed for the custom spread.")
  }
  unknown <- setdiff(names(custom), names(counts))
  if (length(unknown)) stop("Not among the chosen domains: ", paste(unknown, collapse = ", "))
  want <- stats::setNames(rep(0, length(counts)), names(counts))
  want[names(custom)] <- suppressWarnings(as.numeric(custom))
  if (anyNA(want) || any(want < 0)) stop("The number per domain must be 0 or more.")
  pmin(floor(want), counts)
}

#' Parse "a.de=500,b.de=200" (the job option --per-outlet) into named numbers
#' @param x one string, or a character vector of "domain=n" parts
quota_parse <- function(x) {
  parts <- trimws(unlist(strsplit(x, ",", fixed = TRUE)))
  parts <- parts[nzchar(parts)]
  ok <- grepl("^[^=[:space:]]+=[0-9]+$", parts)
  if (!length(parts) || !all(ok)) {
    stop("Write the numbers per domain as domain=number, separated by commas (e.g. taz.de=500,zeit.de=200); not: ",
         paste(parts[!ok], collapse = ", "))
  }
  key <- sub("=.*$", "", parts)
  if (anyDuplicated(key)) stop("A domain is named twice: ", paste(unique(key[duplicated(key)]), collapse = ", "))
  stats::setNames(as.numeric(sub("^[^=]*=", "", parts)), key)
}

#' Named numbers back into c("a.de=500", "b.de=200") (the launch option), leaving out zeros
quota_format <- function(quota) {
  quota <- quota[!is.na(quota) & quota > 0]
  sprintf("%s=%d", names(quota), as.integer(quota))
}
