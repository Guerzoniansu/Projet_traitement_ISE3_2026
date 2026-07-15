rm(list = ls())
gc()

pacman::p_load(haven, readr, labelled, purrr, tibble, readxl, data.table, dplyr, glue)

source("cleansurvey/config.R")
source("cleansurvey/utils.R")

table_obj <- "ind"

# Lecture de la base brute SECTION_B
message("Lecture de la base brute SECTION_B...")
# Cherche la base en local ; si absente, la telecharge depuis le Drive partage
# (config.R : CHEMINS_DONNEES_CANDIDATS, DRIVE_FOLDER_URL).
RAW_DATA_PATH <- resoudre_source_donnees()
df <- read_sav(
  RAW_DATA_PATH,
  n_max = if (N_TEST > 0) N_TEST else Inf     # mode mise au point
)
message(paste0("  ", nrow(df), " individus x ", ncol(df), " variables"))

# Lecture du dictionnaire rempli manuellement
dict_filled <- read_excel(
  file.path(AUX_FILE_PATH, paste0("dictionary_", table_obj, "_filled.xlsx"))
) %>%
  mutate(
    keep     = tolower(trimws(keep)),
    type_new = tolower(trimws(type_new)),
    var_new  = trimws(var_new)
  )

message(paste0("  Dictionnaire charge : ", nrow(dict_filled), " variables"))

# Verification d'alignement entre le dictionnaire initial et le dictionnaire rempli
dict_init <- read.csv(
  file.path(AUX_FILE_PATH, paste0("dictionary_", table_obj, "_init.csv"))
)

vars_manquantes <- setdiff(dict_init$var_orig, dict_filled$var_orig)
if (length(vars_manquantes) > 0) {
  message(paste0("  Attention : ", length(vars_manquantes),
                 " variable(s) dans init absente(s) du filled :"))
  message(paste0("    ", paste(vars_manquantes, collapse = ", ")))
}

# Application du dictionnaire
message("Application du dictionnaire...")
df_renamed <- apply_var_dictionary(df = df, dict = dict_filled)

message(paste0("  → ", nrow(df_renamed), " individus x ", ncol(df_renamed), " variables conservees"))
message(paste0("  Variables keep=yes : ", paste(head(names(df_renamed), 8), collapse = " | "), " ..."))

# Generation du dictionnaire de modalites
message("Generation du dictionnaire de modalites...")
mod_dict_init <- map_dfr(
  names(df_renamed),
  function(v) {
    x <- df_renamed[[v]]
    if (is.factor(x) && !is.null(levels(x))) {
      tibble(var_name = v, label_init = levels(x))
    }
  }
)

fwrite(
  mod_dict_init,
  file.path(AUX_FILE_PATH, paste0("dictionary_modality_", table_obj, "_init.csv"))
)
message(paste0("  Dictionnaire modalites sauvegarde : ", nrow(mod_dict_init), " modalites"))

# Sauvegarde de la base renommee
if (!dir.exists(MAIN_DATA_PATH)) dir.create(MAIN_DATA_PATH, recursive = TRUE)

fwrite(
  df_renamed,
  file.path(MAIN_DATA_PATH, paste0("rgph5_", table_obj, "_renamed.csv"))
)

message(paste0(
  "Application du dictionnaire terminee.\n",
  "  rgph5_", table_obj, "_renamed.csv : ",
  nrow(df_renamed), " lignes x ", ncol(df_renamed), " colonnes\n",
  "  → Completer manuellement dictionary_modality_", table_obj, "_init.csv si necessaire"
))
