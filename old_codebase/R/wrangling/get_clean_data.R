# [EXE-3] resolve corpus path via the config module
if (!exists("get_module_paths")) source(here::here("old_codebase", "R", "00_config.R"))
final_data_cleaned <- readRDS(file.path(get_module_paths()$output, "final_data.rds"))

# Notwendige Pakete laden
library(data.table)
library(quanteda)
library(topicmodels)

# 1. Sampling: 1/10 der Daten zufällig auswählen
set.seed(42) # Damit es reproduzierbar bleibt
sample_idx <- sample(nrow(final_data_cleaned), size = nrow(final_data_cleaned) * 0.001)
df_sample <- final_data_cleaned[sample_idx, ]

# 2. Preprocessing: Tokenisierung & Bereinigung (Quick & Dirty)
# Wir entfernen Satzzeichen, Zahlen, Symbole und deutsche Stoppwörter
corp <- corpus(df_sample, text_field = "text")
toks <- tokens(corp, remove_punct = TRUE, remove_numbers = TRUE, remove_symbols = TRUE)
toks <- tokens_remove(toks, stopwords("de")) # Deutsche Stoppwörter raus

# Document-Feature Matrix (DFM) erstellen
dfm_data <- dfm(toks)

# Optimierung: Sehr seltene Wörter entfernen (macht das Modell viel schneller)
# Entfernt Wörter, die in weniger als 3 Dokumenten vorkommen
dfm_data <- dfm_trim(dfm_data, min_docfreq = 3)

# Leere Dokumente (die nach der Bereinigung übrig bleiben) entfernen -> Wichtig, sonst crasht LDA
dfm_data <- dfm_subset(dfm_data, ntoken(dfm_data) > 0)

# 3. Modellierung: Konvertierung und LDA
# Umwandeln in ein Format für das 'topicmodels' Paket
dtm <- convert(dfm_data, to = "topicmodels")

# LDA Model berechnen (k = 20 Topics)
# Das kann je nach Rechenpower ein paar Minuten dauern
lda_model <- LDA(dtm, k = 20, control = list(seed = 42))

# 4. Output: Die Top 10 Begriffe für jedes der 20 Topics anzeigen
terms(lda_model, 10)