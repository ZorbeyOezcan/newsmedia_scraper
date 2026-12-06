# Parser of epochtimes.de (epochtimes) exactly as the thesis scraping used it.
# Source: 06_parser_rules_fetched.rds, element "epochtimes", field raw_code; exported 2026-12-05 by tools/export_thesis_parsers.R.
# Derived from the paperboy package (github.com/JBGruber/paperboy, GPL-3; see config/parsers/paperboy/COPYING).
# Do not edit: this file documents what produced the thesis corpus. Fixes go to config/parsers/custom/.
# Interface (old 06_html_parser.R): function(html) takes a page parsed with xml2/rvest and returns
# list(datetime, author, headline, text[, error]).


function(html) {
  library(rvest)
  library(lubridate)
  library(jsonlite)
  library(stringr)

  # --- Helper Function (Must be included inside) ---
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
  
  # 1. METADATA via JSON-LD (Primary method for Author/Date/Headline)
  tryCatch({
    json_scripts <- rvest::html_elements(html, "script[type='application/ld+json']")
    if (length(json_scripts) > 0) {
       for (js in json_scripts) {
          json_text <- rvest::html_text(js)
          json_data <- tryCatch(jsonlite::fromJSON(json_text), error = function(e) NULL)
          
          # Check if valid article JSON
          if (!is.null(json_data) && 
              (isTRUE(json_data[["@type"]] == "NewsArticle") || 
               isTRUE(json_data[["@type"]] == "Article") ||
               "headline" %in% names(json_data))) {
               
               if (!is.null(json_data$datePublished)) datetime <- lubridate::as_datetime(json_data$datePublished)
               if (!is.null(json_data$headline)) headline <- json_data$headline
               
               if (!is.null(json_data$author)) {
                  if (is.list(json_data$author) && "name" %in% names(json_data$author)) {
                    author <- paste(json_data$author$name, collapse = ", ")
                  } else if (is.character(json_data$author)) {
                    author <- json_data$author
                  }
               }
               # If we found data, break (assuming first valid article JSON is correct)
               if (!is.na(author) || !is.na(headline)) break
          }
       }
    }
  }, error = function(e) NULL)

  # 2. CSS FALLBACKS (If JSON missing)
  tryCatch({
      if (is.na(datetime)) {
        dt_str <- html_search(html, c("meta[property='article:published_time']", "meta[name='date']", "time"), attributes = "content", all = FALSE)
        if (!is.na(dt_str)) datetime <- as.POSIXct(dt_str)
      }

      if (is.na(headline)) {
        headline <- html_search(html, c("h1", ".article-title", "header h1"), attributes = "text", all = FALSE)
      }

      if (is.na(author)) {
        author <- html_search(html, c("meta[name='author']", ".author-name", ".byline", "a[rel='author']"), attributes = "content", all = FALSE)
        if (is.na(author)) author <- html_search(html, c(".author-name", ".byline", "a[rel='author']", "div[class*='author']"), attributes = "text", all = FALSE)
      }
  }, error = function(e) NULL)

  # 3. TEXT (Custom Logic for Epoch Times)
  # Target specific container class: "mb-5 xl:mb-[15px]"
  # CSS Selector note: Special characters like ":" and "[]" must be escaped with 4 backslashes inside this string definition.
  # We grab ALL matching containers (n=999) and join them.
  tryCatch({
      text_paragraphs <- html_search(html, c("div.mb-5.xl\\:mb-\\[15px\\]"), attributes = "text", all = TRUE, n = 999)
      
      if (length(text_paragraphs) > 0 && !all(is.na(text_paragraphs))) {
         text <- paste(text_paragraphs, collapse = " \n ")
      } else {
         # Fallback: Try old selectors if the new class structure is missing
         text <- html_search(html, c("div.template-wrapper", "div.post_content", "div.article-content", "article"), attributes = "text", all = FALSE)
      }
  }, error = function(e) { text <- NA_character_ })

  list(
    datetime = datetime,
    author = as.character(author),
    headline = as.character(headline),
    text = as.character(text)
  )
}

