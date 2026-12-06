# Parser of t3n.de (t3n) exactly as the thesis scraping used it.
# Source: 06_parser_rules_fetched.rds, element "t3n", field raw_code; exported 2026-12-05 by tools/export_thesis_parsers.R.
# Derived from the paperboy package (github.com/JBGruber/paperboy, GPL-3; see config/parsers/paperboy/COPYING).
# Do not edit: this file documents what produced the thesis corpus. Fixes go to config/parsers/custom/.
# Interface (old 06_html_parser.R): function(html) takes a page parsed with xml2/rvest and returns
# list(datetime, author, headline, text[, error]).


function(html) {
    library(rvest); library(lubridate); library(jsonlite); library(stringr)
    
    # Initiale Variablen
    datetime <- as.POSIXct(NA); author <- NA_character_; headline <- NA_character_; text <- NA_character_
    
    # Helper Scope Function
    s_n_list <- function(datetime_val = NA, author_val = NA_character_, headline_val = NA_character_, text_val = NA_character_) {
        datetime <<- datetime_val; author <<- author_val; headline <<- headline_val; text <<- text_val; invisible(NULL)
    }

    tryCatch({
        # --- STRATEGIE 1: DATALAYER (JavaScript Variable) ---
        # t3n nutzt einen sehr ausführlichen dataLayer. Das ist die sauberste Quelle.
        tryCatch({
            # Suche alle Script-Tags
            scripts <- html %>% rvest::html_elements("script") %>% rvest::html_text()
            # Finde das Script mit "dataLayer.push" und "article.headline"
            dl_script <- scripts[str_detect(scripts, "dataLayer\\.push") & str_detect(scripts, "article\\.headline")]
            
            if (length(dl_script) > 0) {
                # Wir extrahieren das JSON-Objekt aus dem JS-Code mit Regex
                # Regex Korrektur: 4 Backslashes fuer Literale Klammern/Punkte im Funktions-String
                json_str <- str_match(dl_script[1], "dataLayer\\.push\\((\\{.*?\\})\\);")[2]
                
                if (!is.na(json_str)) {
                    # JSON parsen
                    meta_data <- jsonlite::fromJSON(json_str)
                    
                    # Headline
                    if (!is.null(meta_data$article.headline)) headline <- meta_data$article.headline
                    
                    # Author
                    if (!is.null(meta_data$article.author)) author <- meta_data$article.author
                    
                    # Datum (ISO 8601 Format: 2025-05-02T16:30:18+00:00)
                    if (!is.null(meta_data$article.publication_date)) {
                        datetime <- lubridate::ymd_hms(meta_data$article.publication_date)
                    }
                }
            }
        }, error = function(e) {})

        # --- STRATEGIE 2: HTML SELEKTOREN (Fallback) ---
        
        # Headline Fallback
        if (is.na(headline)) {
            headline <- html %>% rvest::html_element(".c-article__headline h1, .c-article__headline h2") %>% rvest::html_text2()
        }
        
        # Datum Fallback (<time datetime="...">)
        if (is.na(datetime)) {
            dt_node <- html %>% rvest::html_element("time[datetime]") %>% rvest::html_attr("datetime")
            if (!is.na(dt_node)) datetime <- lubridate::ymd_hms(dt_node)
        }
        
        # Author Fallback
        if (is.na(author)) {
            author <- html %>% rvest::html_element("a[href*='/redaktion/'] strong, a.u-link-simple strong") %>% rvest::html_text2()
        }

        # --- TEXT EXTRAKTION (Cleaned) ---
        html_clean <- html
        
        # Entferne stoerende Elemente
        html_clean %>% rvest::html_elements(".tg-crosslinks, .c-suggestNews-container, .c-ad-container") %>% xml2::xml_remove()
        html_clean %>% rvest::html_elements(".c-consent-overlay, script, style") %>% xml2::xml_remove()
        
        paragraphs <- html_clean %>% rvest::html_elements("p") %>% rvest::html_text2()
        
        # Filter: Leere Paragraphen und typische Boilerplate-Texte entfernen
        paragraphs <- paragraphs[nchar(paragraphs) > 20] 
        paragraphs <- paragraphs[!str_detect(paragraphs, "^Anzeige$")] 
        paragraphs <- paragraphs[!str_detect(paragraphs, "Inhalte anzeigen")]
        
        text <- paste(paragraphs, collapse = "
")

        s_n_list(datetime, author, headline, text)
        list(datetime = datetime, author = as.character(author), headline = as.character(headline), text = as.character(text))
        
    }, error = function(e) {
        list(datetime = as.POSIXct(NA), author = NA_character_, headline = NA_character_, text = NA_character_, error = paste("Parser execution error:", as.character(e$message)))
    })
}

