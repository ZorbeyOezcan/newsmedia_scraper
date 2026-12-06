# Parser of bild.de (bild) exactly as the thesis scraping used it.
# Source: 06_parser_rules_fetched.rds, element "bild", field raw_code; exported 2026-12-05 by tools/export_thesis_parsers.R.
# Derived from the paperboy package (github.com/JBGruber/paperboy, GPL-3; see config/parsers/paperboy/COPYING).
# Do not edit: this file documents what produced the thesis corpus. Fixes go to config/parsers/custom/.
# Interface (old 06_html_parser.R): function(html) takes a page parsed with xml2/rvest and returns
# list(datetime, author, headline, text[, error]).

function(html) {
    library(rvest)
    library(lubridate)
    library(jsonlite)
    library(stringr)

    datetime <- as.POSIXct(NA)
    author <- NA_character_
    headline <- NA_character_
    text <- NA_character_

    s_n_list <- function(datetime_val = NA, author_val = NA_character_, headline_val = NA_character_, text_val = NA_character_) {
        datetime <<- datetime_val
        author <<- author_val
        headline <<- headline_val
        text <<- text_val
        invisible(NULL)
    }

    tryCatch({
        # --- STRATEGIE 1: JSON-LD (PRIORITÄT) ---
        json_nodes <- html %>% rvest::html_elements("script[type=\"application/ld+json\"]")
        
        if (length(json_nodes) > 0) {
            json_texts <- rvest::html_text(json_nodes)
            
            # Wir iterieren durch alle gefundenen JSON-Skripte
            for (j_txt in json_texts) {
                # Sicher parsen (falls JSON kaputt ist, nicht abstürzen)
                json_data <- tryCatch(jsonlite::fromJSON(j_txt), error = function(e) NULL)
                
                if (!is.null(json_data)) {
                    # Check A: Direktes Feld im Root
                    if (!is.null(json_data$datePublished)) {
                        datetime <- lubridate::as_datetime(json_data$datePublished)
                        break # Gefunden! Schleife beenden.
                    }
                    
                    # Check B: Manchmal sind Daten in einem "@graph" Array versteckt
                    if (!is.null(json_data$`@graph`)) {
                        # Extrahiere alle datePublished Felder aus dem Graphen
                        dates <- unlist(lapply(json_data$`@graph`, function(x) x$datePublished))
                        if (!is.null(dates) && length(dates) > 0) {
                            datetime <- lubridate::as_datetime(dates[1])
                            break # Gefunden!
                        }
                    }
                }
            }
        }

        # --- STRATEGIE 2: CSS FALLBACK ---
        # Nur ausführen, wenn wir im JSON nichts gefunden haben (datetime ist noch NA)
        if (is.na(datetime)) {
            datetime <- html %>%
                rvest::html_element("time.datetime--article, time.fig__caption__meta__date") %>%
                rvest::html_attr("datetime") %>%
                lubridate::as_datetime()
        }

        # --- HEADLINE ---
        headline <- html %>%
            rvest::html_elements(".document-title__headline") %>%
            rvest::html_text() %>%
            head(1)

        # --- AUTHOR ---
        author <- html %>%
            rvest::html_elements(".author__name, .authors__name") %>%
            rvest::html_text() %>%
            toString()

        # --- TEXT ---
        text <- html %>%
            rvest::html_elements(".article-body, div[itemprop=\"articleBody\"]") %>%
            rvest::html_text() %>%
            paste(collapse = "
")

        s_n_list(datetime, author, headline, text)
        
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
            error = paste("Parser execution error:", as.character(e$message))
        )
    })
}
