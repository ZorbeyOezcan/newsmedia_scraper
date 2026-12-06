# Parser of wiwo.de (wiwo) exactly as the thesis scraping used it.
# Source: 06_parser_rules_fetched_local.rds, element "wiwo", field raw_code; exported 2026-12-05 by tools/export_thesis_parsers.R.
# Derived from the paperboy package (github.com/JBGruber/paperboy, GPL-3; see config/parsers/paperboy/COPYING).
# Do not edit: this file documents what produced the thesis corpus. Fixes go to config/parsers/custom/.
# Interface (old 06_html_parser.R): function(html) takes a page parsed with xml2/rvest and returns
# list(datetime, author, headline, text[, error]).


function(html) {
  library(rvest)
  library(lubridate)
  library(jsonlite)
  library(stringr)

  # --- Helper Function ---
  html_search <- function(html, selectors, attributes = NULL, all = TRUE, n = 1L) {
    if (all) {
        res <- rvest::html_elements(html, paste0(selectors, collapse = ","))
    } else {
        res <- NULL
        i <- 1L
        l <- length(selectors)
        while (length(res) < 1 && i <= l) {
            res <- rvest::html_elements(html, selectors[i])
            i <- i + 1
        }
    }
    
    want_text <- "text" %in% attributes
    if (want_text) attributes <- setdiff(attributes, "text")
    
    out <- rvest::html_attrs(res) %>%
        unlist(recursive = FALSE) %>%
        subset(., names(.) %in% attributes) %>%
        unname()
    
    if (want_text) out <- c(out, rvest::html_text2(res))
    
    if (is.null(out)) return(NA_character_)
    return(utils::head(out, n))
  }

  # --- Extraction Logic ---
  
  # Initialize variables
  datetime <- as.POSIXct(NA)
  author <- NA_character_
  headline <- NA_character_
  text <- NA_character_

  # 1. DATETIME
  # Priority 1: Clean Meta Tag (ISO format) -> "2025-02-05T10:27:10+01:00"
  tryCatch({
    dt_str <- html_search(html, c("meta[property='article:published_time']"), attributes = "content", all = FALSE)
    if (!is.na(dt_str)) {
      datetime <- lubridate::as_datetime(dt_str)
    } 
    
    # Priority 2: Text from <app-story-date> -> "23.01.2025 - 10:33 Uhr"
    if (is.na(datetime)) {
      dt_text <- html_search(html, c("app-story-date"), attributes = "text", all = FALSE)
      if (!is.na(dt_text)) {
        # Clean string: remove "Uhr" and whitespace
        dt_clean <- gsub("Uhr", "", dt_text)
        dt_clean <- trimws(dt_clean)
        # Parse format "23.01.2025 - 10:33"
        datetime <- lubridate::parse_date_time(dt_clean, orders = "d.m.Y - H:M", tz = "Europe/Berlin")
      }
    }
  }, error = function(e) NULL)

  # 2. AUTHOR
  # Priority 1: Meta Tag -> "Kevin Gallant"
  author <- html_search(html, c("meta[property='article:author']"), attributes = "content", all = FALSE)

  # 3. HEADLINE
  # Target: <app-header-content-headline>
  headline <- html_search(html, c("app-header-content-headline"), attributes = "text", all = FALSE)
  
  # Fallback if specific tag missing
  if (is.na(headline)) {
      headline <- html_search(html, c("h1"), attributes = "text", all = FALSE)
  }

  # 4. TEXT
  # Target: <app-rich-text>
  # User instruction: "Alles was in den app rich text stellen ist"
  # We grab ALL elements (n=999) and paste them together.
  tryCatch({
      text_paragraphs <- html_search(html, c("app-rich-text"), attributes = "text", all = TRUE, n = 999)
      
      if (length(text_paragraphs) > 0 && !all(is.na(text_paragraphs))) {
         text <- paste(text_paragraphs, collapse = " \n ")
      }
  }, error = function(e) { text <- NA_character_ })

  list(
    datetime = datetime,
    author = as.character(author),
    headline = as.character(headline),
    text = as.character(text)
  )
}

