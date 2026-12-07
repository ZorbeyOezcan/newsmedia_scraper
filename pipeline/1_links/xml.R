# ==============================================================================
# pipeline/1_links/xml.R: reading sitemap files and extracting article links
# ==============================================================================
#
# Purpose:   - links_read_sitemap: the old decoding (02 Step 8): a URL ending in
#              .gz is gunzipped (gzcon passes plain data through unchanged),
#              anything else is read as UTF-8 text; xml2::read_xml; NULL if it
#              fails.
#            - links_doc_namespaces: the document's own default namespace as
#              "ns" (old xml_ns_rename(d1 = "ns")); NULL when the document
#              declares none (the old code stopped with an error there and
#              retried the sitemap forever: treated as an XML error now).
#            - links_extract_urlset: old 03 Step 6 (L-34) exactly: fixed
#              namespaces (sitemaps 0.9 and news 0.9, Q-11), <loc>, <lastmod>,
#              <news:publication_date> as three separate lists, dates aligned
#              by position (Q-12), dates "YYYY-MM-DD" only, only links that
#              start with http(s):// as written in the file.
# Inputs:    raw response bodies, XML documents.
# Outputs:   xml documents; data.frame of extracted links.
# Side effects: none.
# ==============================================================================

#' Decode a fetched sitemap body (raw vector) into an XML document, or NULL
links_read_sitemap <- function(body_raw, url) {
  if (is.null(body_raw) || length(body_raw) == 0) return(NULL)
  if (grepl("\\.gz$", url, ignore.case = TRUE)) {
    con <- tryCatch(gzcon(rawConnection(body_raw, "rb")), error = function(e) NULL)
    if (is.null(con)) return(NULL)
    on.exit(close(con), add = TRUE)
    return(tryCatch(xml2::read_xml(con), error = function(e) NULL))
  }
  txt <- links_raw_text(body_raw)
  if (is.na(txt)) return(NULL)
  tryCatch(xml2::read_xml(txt), error = function(e) NULL)
}

#' Raw bytes as UTF-8 text (NA if they contain a NUL byte or are not valid UTF-8)
links_raw_text <- function(body_raw) {
  txt <- tryCatch(rawToChar(body_raw), error = function(e) NA_character_)
  if (is.na(txt)) return(NA_character_)
  Encoding(txt) <- "UTF-8"
  if (!validUTF8(txt)) txt <- iconv(txt, "UTF-8", "UTF-8", sub = NA)
  txt
}

#' Lower-cased root element name ("urlset", "sitemapindex", ...)
links_root_tag <- function(doc) tolower(xml2::xml_name(xml2::xml_root(doc)))

#' The document's namespaces with its default one named "ns"; NULL if it has none
links_doc_namespaces <- function(doc) {
  tryCatch(xml2::xml_ns_rename(xml2::xml_ns(doc), d1 = "ns"), error = function(e) NULL)
}

#' Text of every <ns:loc> / <ns:lastmod> with the document's own namespace (crawl side)
links_doc_values <- function(doc, ns, what = c("loc", "lastmod")) {
  what <- match.arg(what)
  xml2::xml_text(xml2::xml_find_all(doc, paste0(".//ns:", what), ns = ns))
}

#' Every article link of a urlset, as old 03 Step 6 extracted it (L-34, Q-11, Q-12)
#' @return data.frame(url_as_found, url, lastmod_raw, lastmod_date, publication_raw, publication_date)
links_extract_urlset <- function(doc) {
  ns <- c(ns = "http://www.sitemaps.org/schemas/sitemap/0.9", news = "http://www.google.com/schemas/sitemap-news/0.9")
  locs <- xml2::xml_text(xml2::xml_find_all(doc, ".//ns:loc", ns = ns))
  mods <- xml2::xml_text(xml2::xml_find_all(doc, ".//ns:lastmod", ns = ns))
  pubs <- xml2::xml_text(xml2::xml_find_all(doc, ".//news:publication_date", ns = ns))
  as_day <- function(x) {
    x <- gsub("T.*", "", x)
    x[!grepl("^\\d{4}-\\d{2}-\\d{2}$", x, perl = TRUE)] <- NA
    suppressWarnings(as.Date(x))
  }
  n <- length(locs)
  empty <- data.frame(url_as_found = character(), url = character(), lastmod_raw = character(), lastmod_date = as.Date(character()),
                      publication_raw = character(), publication_date = as.Date(character()))
  if (n == 0) return(empty)
  out <- data.frame(url_as_found = locs,
                    lastmod_raw = rep(if (length(mods)) mods else NA_character_, length.out = n),
                    lastmod_date = rep(as_day(mods), length.out = n),
                    publication_raw = rep(if (length(pubs)) pubs else NA_character_, length.out = n),
                    publication_date = rep(as_day(pubs), length.out = n))
  out <- out[grepl("^https?://", out$url_as_found), , drop = FALSE]
  if (!nrow(out)) return(empty)
  out$url <- sub("/$", "", trimws(out$url_as_found))         # = links.normalize_url()
  ok <- grepl("^https?://[^/[:space:]]+", out$url) & !grepl("[[:space:]]", out$url)   # = public.is_http_url()
  out <- out[ok, c("url_as_found", "url", "lastmod_raw", "lastmod_date", "publication_raw", "publication_date")]
  rownames(out) <- NULL
  out
}
