rm(list = ls())
gc()

pacman::p_load(dplyr, readr, data.table, glue)

source("cleansurvey/config.R")
source("cleansurvey/utils.R")        # INDIVIDUS : generique + modules A et B
source("cleansurvey/utils_menage.R") # MENAGE (module C) : build_table_menages()

# =============================================================================
# CHARGEMENT DE LA BASE NETTOYEE ET DERIVEE
# =============================================================================

message("Lecture de rgph5_ind_derived.csv...")
df <- read_csv(
  file.path(MAIN_DATA_PATH, "rgph5_ind_derived.csv"),
  show_col_types = FALSE
)
message(paste0("  ", nrow(df), " individus x ", ncol(df), " colonnes"))

# =============================================================================
# CONSTRUCTION DES DEUX TABLES CONSOLIDEES
# =============================================================================

table_individus <- build_table_individus(df)
table_menages   <- build_table_menages(df)

# Indicateurs de coherence du module menage, remontes pour le QAQC
qaqc_menage <- attr(table_menages, "qaqc_menage")

# =============================================================================
# SAUVEGARDE
# =============================================================================

message("\nSauvegarde des tables consolidees...")
if (!dir.exists(OUTPUT_PATH)) dir.create(OUTPUT_PATH, recursive = TRUE)

fwrite(table_individus, file.path(OUTPUT_PATH, "table_individus.csv"))
fwrite(table_menages,   file.path(OUTPUT_PATH, "table_menages.csv"))

# Journal des controles de coherence du module menage
if (!is.null(qaqc_menage)) {
  if (!dir.exists(OUTPUT_QAQC_PATH)) dir.create(OUTPUT_QAQC_PATH, recursive = TRUE)
  fwrite(
    data.frame(indicateur = names(qaqc_menage), valeur = unlist(qaqc_menage)),
    file.path(OUTPUT_QAQC_PATH, "qaqc_coherence_menage.csv")
  )
}

message(glue(
  "Construction terminee.\n",
  "  table_individus.csv : {nrow(table_individus)} lignes x {ncol(table_individus)} colonnes\n",
  "  table_menages.csv   : {nrow(table_menages)} lignes x {ncol(table_menages)} colonnes"
))
