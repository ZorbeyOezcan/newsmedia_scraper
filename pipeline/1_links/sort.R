# ==============================================================================
# pipeline/1_links/sort.R: children of a sitemapindex (old Step 6, L-12...L-14)
# ==============================================================================
#
# Purpose:   Translates step_6_sorting_func + step_6_1_grouping_func:
#            1. string exclusion (case-sensitive regex of config/rules/
#               sitemap_filters.yaml) -> excluded_by_string (kept as a node, L-12);
#            2. URL-date check on the rest (the outlet's own date formats first,
#               url_dates.R, LINKS-15): out_of_range -> excluded_by_date,
#               in_range -> "yes", no date -> "unknown";
#            3. undated children whose file name ends in -<number>.xml form
#               pagination candidates when >= 5 share a key (the comment in the
#               old code says 10, the code says 5); they are created first with
#               status "candidate" (validated in the next loop, L-14);
#            4. sort places: dated in-range first, then the undated ones in
#               list order (old: the sort table never saw the groups);
#            5. the parent becomes a sitemapindex; every child is inserted or
#               updated with the old update rules (links_node_update).
#            Child URLs are trimmed (whitespace in <loc>, as in br.de's
#            sitemaps); a child that is still not an http(s) URL is skipped
#            and reported (the old code requested it and logged a failure).
# Inputs:    the crawl state, the parent row, the <loc> texts, filters, window.
# Outputs:   the sort table (invisibly); nodes in the state.
# Side effects: none outside the state.
# ==============================================================================

#' Sort and register the children of a sitemapindex (old step_6_sorting_func)
links_sort_children <- function(st, parent_row, links, excluded_pattern, date_from, date_to,
                                pats = links_url_date_patterns(), source = st$default_source, wayback_timestamp = NA_character_) {
  links <- trimws(links)
  bad <- !(grepl("^https?://[^/[:space:]]+", links) & !grepl("[[:space:]]", links))
  if (any(bad)) {
    links_event(st, "child_not_http", sprintf("%d child entries of %s are not http(s) URLs and were skipped", sum(bad),
                                              st$nodes$url[parent_row]), "warning", list(examples = utils::head(links[bad], 5)))
    links <- links[!bad]
  }
  n_all <- length(links)
  tab <- data.frame(link = links, in_range = NA_character_, excluded = NA_character_, sort_place = NA_integer_,
                    url_date_from = as.Date(NA), url_date_to = as.Date(NA), stringsAsFactors = FALSE)
  if (n_all) tab$excluded[stringr::str_detect(links, excluded_pattern)] <- "by_string"
  for (i in which(is.na(tab$excluded))) {
    chk <- links_date_check_url_outlet(tab$link[i], st$crawl$domain, date_from, date_to, pats)   # outlet rules first (LINKS-15)
    tab$url_date_from[i] <- chk$start_date; tab$url_date_to[i] <- chk$end_date
    if (chk$reason == "out_of_range") tab$excluded[i] <- "by_date"
    else if (chk$reason == "in_range") { tab$in_range[i] <- "yes"; tab$excluded[i] <- "no" }
    else { tab$in_range[i] <- "unknown"; tab$excluded[i] <- "no" }
  }
  parent_key <- st$nodes$node_key[parent_row]

  # 3. pagination candidates, created before the children (old step_6_1_grouping_func)
  sub <- which(tab$excluded %in% "no" & tab$in_range %in% "unknown")
  if (length(sub)) {
    bn <- basename(tab$link[sub])
    gkey <- sub("-\\d+(?=\\.xml$)", "", bn, perl = TRUE)
    m <- regexpr("\\d+(?=\\.xml$)", bn, perl = TRUE)
    gnum <- rep(NA_integer_, length(bn)); gnum[m > 0] <- suppressWarnings(as.integer(regmatches(bn, m)))
    counts <- table(factor(gkey[!is.na(gnum)], levels = unique(gkey[!is.na(gnum)])))
    for (g in names(counts)[counts >= 5]) {
      idx <- which(gkey == g)
      idx <- idx[order(gnum[idx])]
      for (i in seq_along(idx)) {
        links_node_update(st, tab$link[sub[idx[i]]], parent_key = parent_key, pagination_group = g, pagination_index = i,
                          pagination_group_status = "candidate",
                          set = list(source = source, wayback_timestamp = wayback_timestamp))
      }
    }
  }

  # 4. sort places: in range first, then every undated child in list order
  yes <- which(tab$in_range %in% "yes")
  tab$sort_place[yes] <- seq_along(yes)
  und <- which(tab$excluded %in% "no" & tab$in_range %in% "unknown")
  tab$sort_place[und] <- length(yes) + seq_along(und)
  tab$processed <- tab$excluded %in% c("by_string", "by_date")
  tab$status <- ifelse(tab$excluded %in% "by_string", "excluded_by_string",
                       ifelse(tab$excluded %in% "by_date", "excluded_by_date", "in_progress"))

  # 5. the parent, then every child (insert new ones at once, update existing ones)
  links_node_update(st, st$nodes$url[parent_row], processing_status = "subsitemap_sorted", root_tag = "sitemapindex")
  exists_now <- vapply(tab$link, function(u) !is.na(links_node_row(st, u)), TRUE)
  first <- !duplicated(tab$link)
  new <- tab[first & !exists_now, , drop = FALSE]
  if (nrow(new)) {
    links_nodes_insert(st, data.frame(
      url = new$link, parent_key = parent_key, processed = new$processed, processing_status = new$status,
      excluded_by = ifelse(new$excluded == "by_string", "string", ifelse(new$excluded == "by_date", "url_date", NA_character_)),
      range_check = new$in_range, url_date_from = new$url_date_from, url_date_to = new$url_date_to, sort_place = new$sort_place,
      source = source, wayback_timestamp = wayback_timestamp, stringsAsFactors = FALSE))
  }
  for (i in which(exists_now | !first)) {
    links_node_update(st, tab$link[i], parent_key = parent_key, processed = tab$processed[i], processing_status = tab$status[i],
                      in_range = tab$in_range[i], sort_place = tab$sort_place[i],
                      set = c(list(url_date_from = tab$url_date_from[i], url_date_to = tab$url_date_to[i]),
                              if (tab$excluded[i] %in% "by_date") list(excluded_by = "url_date")))
  }
  invisible(tab)
}
