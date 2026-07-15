rm(list = ls())
gc()

pacman::p_load(dplyr, readr, stringr, data.table, glue)

source("cleansurvey/config.R")
source("cleansurvey/utils.R")   # contient le MODULE B (section 5)

# =============================================================================
# 2_derive_modules.R — Derivations thematiques du MODULE B
# -----------------------------------------------------------------------------
# Emploi   : statut d'activite, section ISIC Rev.4, populations de reference
# Handicap : dichotomisation des 6 domaines (Washington Group), global / severe
# Migration: migrant duree de vie / 5 ans / 1 an, type interne vs internationale
#
# S'execute APRES 1_clean_ind.R et AVANT 3_build_tables.R : les variables
# derivees sont ainsi disponibles pour les DEUX tables (individus ET menages,
# notamment le secteur ISIC du chef de menage).
# =============================================================================

message("Lecture de rgph5_ind_clean.csv...")
df <- read_csv(
  file.path(MAIN_DATA_PATH, "rgph5_ind_clean.csv"),
  show_col_types = FALSE
)
message(paste0("  ", nrow(df), " individus x ", ncol(df), " colonnes"))

# Derivation du module B
df <- derive_module_b(df)

# Sauvegarde
message("\nSauvegarde...")
fwrite(df, file.path(MAIN_DATA_PATH, "rgph5_ind_derived.csv"))

message(glue(
  "Derivation terminee.\n",
  "  rgph5_ind_derived.csv : {nrow(df)} lignes x {ncol(df)} colonnes"
))
