# ==============================================================================
# core/raw_files.R: keep raw pages and sitemaps as compressed files
# ==============================================================================
#
# Purpose:   ARCH-3 (Zorbey, 2026-12-06): every fetched page and every urlset
#            is kept. Content goes to <root>/<kind>/<sha256[1:2]>/<sha256>.<ext>.gz;
#            the database stores the pointer (ops.raw_files, via the buffer).
#            Identical content is stored once.
# Inputs:    content as a string; the root folder (settings raw_files.root,
#            relative to the project root unless absolute).
# Outputs:   list(rel_path, sha256, bytes, stored_bytes) for the buffer.
# Side effects: none when sourced; raw_store() writes one file.
# ==============================================================================

#' The raw-file root as an absolute path
raw_root <- function(settings) {
  root <- settings$raw_files$root
  if (grepl("^/", root)) root else here::here(root)
}

#' Store content once, compressed; return the pointer fields
#' @param kind article_html, urlset_xml, paywall_sample or robots_txt
raw_store <- function(content, kind, root) {
  if (is.null(content) || is.na(content) || !nzchar(content)) return(NULL)
  sha <- digest::digest(content, algo = "sha256", serialize = FALSE)
  ext <- switch(kind, article_html = "html", paywall_sample = "html", urlset_xml = "xml", robots_txt = "txt", "bin")
  rel <- file.path(kind, substr(sha, 1, 2), paste0(sha, ".", ext, ".gz"))
  path <- file.path(root, rel)
  if (!file.exists(path)) {
    dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
    tmp <- paste0(path, ".tmp")
    gz <- gzfile(tmp, "wb")
    writeChar(content, gz, eos = NULL, useBytes = TRUE)
    close(gz)
    file.rename(tmp, path)   # atomic: a crash never leaves half a file under the final name
  }
  list(kind = kind, rel_path = rel, sha256 = sha, bytes = nchar(content, type = "bytes"), stored_bytes = file.size(path))
}

#' Read a stored raw file back as a string
raw_read <- function(rel_path, root) {
  path <- file.path(root, rel_path)
  out <- rawToChar(memDecompress(readBin(path, "raw", file.size(path)), type = "gzip"))
  Encoding(out) <- "UTF-8"
  out
}
