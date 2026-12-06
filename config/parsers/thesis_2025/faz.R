# Parser of faz.net (faz) exactly as the thesis scraping used it.
# Source: 06_parser_rules_fetched.rds, element "faz", field raw_code; exported 2026-12-05 by tools/export_thesis_parsers.R.
# Derived from the paperboy package (github.com/JBGruber/paperboy, GPL-3; see config/parsers/paperboy/COPYING).
# Do not edit: this file documents what produced the thesis corpus. Fixes go to config/parsers/custom/.
# Interface (old 06_html_parser.R): function(html) takes a page parsed with xml2/rvest and returns
# list(datetime, author, headline, text[, error]).

function(html) {
        # Required libraries for execution
        library(rvest)
        library(lubridate)
        library(jsonlite)
        library(stringr)

        # Initialize variables, note datetime is now NA, not NA_character_
        datetime <- as.POSIXct(NA)
        author <- NA_character_
        headline <- NA_character_
        text <- NA_character_

        # Define helper functions
        
    s_n_list <- function(datetime_val = NA, author_val = NA_character_, headline_val = NA_character_, text_val = NA_character_) {
      datetime <<- datetime_val
      author <<- author_val
      headline <<- headline_val
      text <<- text_val
      invisible(NULL)
    }
    
        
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

        if (is.null(out)) {
            return(NA_character_)
        } else {
            return(utils::head(out, n))
        }
      }
      

        # Execute parsing logic within a tryCatch block
        tryCatch({
          
  # raw html is stored in column content_raw

  if (basename(x$expanded_url) == x$domain) {

    return(list(
      datetime  = NA,
      author    = NA,
      headline  = NA,
      text      = NA
    ))

  }

  # datetime
  datetime <- html %>%
    html_search(c("time", ".atc-MetaTime", ".tsr-Base_ContentMetaTime", "Datum", ".entry-date"),
                c("datetime", "text")) %>%
    lubridate::as_datetime()

  if (length(datetime) < 1) {

    # should be moved somewhere else
    monate <- c("Januar", "Februar", "M\U00E4rz", "April", "Mai",
                "Juni", "Juli", "August", "September", "Oktober",
                "November", "Dezember")
    replacement <- paste0(seq_along(monate), ".")

    datetime <- html %>%
      rvest::html_elements(".Datum,.entry-date") %>%
      rvest::html_text() %>%
      gsub("[[:space:]]", "", .) %>%
      replace_all(monate, replacement) %>%
      strptime(format = "%d.%m.%Y") %>%
      utils::head(1L)
  }

  # headline
  headline <- html %>%
    rvest::html_elements("title") %>%
    rvest::html_text()

  # author
  author <- html %>%
    rvest::html_elements("a .header-detail--bold,.atc-MetaAuthorLink,.entry-author")  %>%
    rvest::html_text() %>%
    toString()

  # text
  text <- html %>%
    rvest::html_elements(".body-elements__paragraph,.atc-IntroText,.atc-TextParagraph,.single-entry-content") %>%
    rvest::html_text2() %>%
    paste(collapse = "\n")

  # the helper function safely creates a named list from objects
  s_n_list(
    datetime,
    author,
    headline,
    text
  )

          list(
            datetime = datetime,
            author = as.character(author),
            headline = as.character(headline),
            text = as.character(text)
          )
        }, error = function(e) {
          list(
            datetime = as.POSIXct(NA),
            author = NA_character_,
            headline = NA_character_,
            text = NA_character_,
            error = paste('Parser execution error:', as.character(e$message))
          )
        })
      }
