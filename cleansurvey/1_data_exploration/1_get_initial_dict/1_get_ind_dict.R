rm(list = ls())
gc()

pacman::p_load(haven, tibble, dplyr, labelled, data.table)

source("cleansurvey/config.R")
source("cleansurvey/utils.R")   # resoudre_source_donnees()

table_obj <- "ind"

# Lecture de la base brute SECTION_B
# Cherche la base en local ; si absente, la telecharge depuis le Drive partage.
message("Lecture de la base brute SECTION_B...")
RAW_DATA_PATH <- resoudre_source_donnees()
df <- read_sav(
  RAW_DATA_PATH,
  n_max = if (N_TEST > 0) N_TEST else Inf     # mode mise au point
)
message(paste0("  ", nrow(df), " individus x ", ncol(df), " variables"))

# Construction du dictionnaire initial
dict_init <- tibble(
  var_orig   = names(df),
  label_orig = sapply(df, function(x) {
    lbl <- var_label(x)
    if (!is.null(lbl) && !is.na(lbl)) lbl else NA_character_
  }),
  type = sapply(df, function(x) {
    if (inherits(x, "haven_labelled")) "labelled"
    else if (is.factor(x))            "factor"
    else if (is.character(x))         "character"
    else if (is.numeric(x))           "numeric"
    else                               class(x)[1]
  }),
  # Colonnes a remplir manuellement
  var_new   = "",
  label_new = "",
  type_new  = "",
  keep      = ""
)

if (!dir.exists(AUX_FILE_PATH)) dir.create(AUX_FILE_PATH, recursive = TRUE)

fwrite(
  dict_init,
  file.path(AUX_FILE_PATH, paste0("dictionary_", table_obj, "_init.csv"))
)

message(paste0(
  "Dictionnaire initial sauvegarde : ", nrow(dict_init), " variables\n",
  "Fichier : ", AUX_FILE_PATH, "/dictionary_", table_obj, "_init.csv\n",
  "→ Remplir manuellement var_new / label_new / type_new / keep puis sauvegarder en .xlsx"
))
