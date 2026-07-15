rm(list = ls())
gc()

pacman::p_load(dplyr, readr, stringr, data.table, glue)

source("cleansurvey/config.R")
source("cleansurvey/utils.R")

# =============================================================================
# CLEANING_PARAMS — seule section a modifier pour un autre recensement
# =============================================================================
# Principe : on liste ici TOUS les problemes POSSIBLES pour chaque variable,
# meme ceux que ce recensement n'a pas. Si le prochain recensement les a,
# le code les corrige sans modification.
# =============================================================================

CLEANING_PARAMS <- list(

  # ── 1. Variables a supprimer ───────────────────────────────────────────────
  vars_to_drop = c(
    "annee_naiss"    # variable auxiliaire (utilisee dans derive_age_rgph)
  ),

  # ── 2. Variables binaires {0, 1} ───────────────────────────────────────────
  # Pour chacune, toute valeur hors {0,1} sera mise a NA.
  # Anticipe le cas ou une future saisie produirait 2 au lieu de 1.
  binary_vars = c(
    # Alphabetisation (25 langues)
    "alpha_francais","alpha_wolof","alpha_arabe","alpha_pular","alpha_sereer",
    "alpha_joola","alpha_mandinka","alpha_sooninke","alpha_hassaniya",
    "alpha_balant","alpha_mankaan","alpha_noon","alpha_manjaak","alpha_menik",
    "alpha_oniyan","alpha_saafi_saafi","alpha_gununn","alpha_laalaa","alpha_kanjad",
    "alpha_jalunga","alpha_ndut","alpha_bayot","alpha_paloor","alpha_womey",
    "alpha_braille","alpha_autre",
    # Maladies chroniques (14 conditions)
    "mal_albinisme","mal_def_mentale","mal_lepre","mal_diabete","mal_drepanocytose",
    "mal_insuf_renale","mal_cardio","mal_cancer","mal_epilepsie","mal_hemophilie",
    "mal_asthme","mal_autisme","mal_def_intel","mal_tuberculose"
  ),

  # ── 3. Variables devant etre entieres ─────────────────────────────────────
  # Anticipe le cas ou une saisie produirait des decimales (ex : age = 25.7)
  # "round" = arrondir | "floor" = partie entiere | "na" = mettre a NA
  integer_vars = list(
    age               = "round",
    niv_etudes_groupe = "round",
    taille_menage     = "round",
    age_cm            = "round"
  ),

  # ── 4. Bornes structurelles ────────────────────────────────────────────────
  # Valeurs physiologiquement ou logiquement impossibles → NA
  numeric_bounds = list(
    age               = c(0, 110),   # age humain plausible
    niv_etudes_groupe = c(0, 5),     # echelle ANSD 0-5
    taille_menage     = c(1, 50),    # taille de menage plausible
    age_cm            = c(15, 110),  # CM majeur
    sexe_cm           = c(1, 2)      # 1=M, 2=F
  ),

  # ── 5. Outliers statistiques ───────────────────────────────────────────────
  # Detecés par IQR (seuil = k * IQR au-dela du Q1/Q3) ou z-score.
  # "flag" = cree une colonne flag_outlier_X pour le QAQC (recommande)
  # "na"   = remplace directement par NA (destructif, a utiliser avec prudence)
  outlier_detection = list(
    age = list(
      method    = "iqr",
      threshold = 3,      # Q1 - 3*IQR ou Q3 + 3*IQR
      action    = "flag"  # flag car age eleve peut etre reel (centenaires)
    ),
    taille_menage = list(
      method    = "iqr",
      threshold = 3,
      action    = "flag"  # flag car grands menages existent (polygamie)
    )
  ),

  # ── 6. Modalites attendues (variables categorielles) ──────────────────────
  # Utilise des regex (pattern) pour etre robuste aux problemes d'encodage.
  # Si une future collecte introduit un nouveau code non prevu → flag immediat.
  expected_modalities = list(
    sexe = list(
      pattern = "(?i)^(Masculin|F.minin|F.minine|Male|Female|1|2)$",
      action  = "flag"   # flag : une modalite inattendue = signe d'un nouveau code
    ),
    milieu = list(
      pattern = "(?i)^(Urbain|Rural|Urban|Rural|1|2)$",
      action  = "flag"
    ),
    sit_residence = list(
      # Les valeurs reelles apres labels SPSS sont : "Resident Present",
      # "Resident Absent", "Visiteur" — pattern multi-mots sans ancrage ^$
      pattern = "(?i)(R.sident|Visiteur)",
      action  = "flag"
    )
  ),

  # ── 7. Regles de coherence inter-variables ────────────────────────────────
  # Chaque regle est une expression R evaluee sur le data.frame.
  # Utilise grepl() pour eviter les problemes d'encodage des accents.
  consistency_rules = list(

    list(
      label     = "age < 12 et situation matrimoniale non celibataire",
      condition = "!is.na(age) & age < 12 & !is.na(sit_mat) & !grepl('libataire', as.character(sit_mat), ignore.case=TRUE)",
      target    = "sit_mat",
      action    = "flag"    # flag : l'info peut servir en analyse (mariage precoce)
    ),

    list(
      label     = "age < 5 et scolarise",
      condition = "!is.na(age) & age < 5 & !is.na(scolarisation) & !grepl('jamais', as.character(scolarisation), ignore.case=TRUE)",
      target    = "scolarisation",
      action    = "na"      # na : impossible — age < 5 ne peut pas etre scolarise
    ),

    list(
      label     = "jamais scolarise mais branche d'etudes renseignee",
      condition = "!is.na(scolarisation) & grepl('jamais', as.character(scolarisation), ignore.case=TRUE) & !is.na(branche_etudes)",
      target    = "branche_etudes",
      action    = "na"      # na : incoherent — si jamais scolarise, pas de branche
    ),

    list(
      label     = "age < 10 et statut d'emploi = occupe",
      condition = "!is.na(age) & age < 10 & !is.na(statut_emploi) & grepl('ccup', as.character(statut_emploi), ignore.case=TRUE)",
      target    = "statut_emploi",
      action    = "na"      # na : travail avant 10 ans est une erreur de collecte
    ),

    list(
      label     = "handicap fonctionnel hors echelle [0-3]",
      condition = "(!is.na(handi_vision) & (handi_vision < 0 | handi_vision > 3)) | (!is.na(handi_audition) & (handi_audition < 0 | handi_audition > 3))",
      target    = "handi_vision",
      action    = "flag"    # flag : signale toute valeur hors echelle OMS
    )
  ),

  # ── 8. Imputation des NA numeriques ───────────────────────────────────────
  # "mean" | "median" | "zero" | "none"
  # "none" = conserver le NA (preferable pour variables avec NA structurel)
  numeric_impute = list(
    age               = "mean",   # NA age → moyenne (rare apres derive_age)
    niv_etudes_groupe = "none",   # NA = non scolarise → garder NA
    taille_menage     = "none",   # NA = probleme source → garder NA
    age_cm            = "none"    # NA = probleme source → garder NA
  ),

  # ── 9. Imputation des NA categoriels ──────────────────────────────────────
  # "mode" | "Unknown" | "No" | "none"
  categ_impute = list(
    sexe             = "mode",      # NA rare sur sexe → mode plausible
    milieu           = "mode",      # NA rare sur milieu → mode plausible
    region           = "mode",      # NA rare sur region → mode plausible
    departement      = "none",
    commune          = "none",
    sit_mat          = "none",      # NA structurel (enfants) → garder NA
    lien_parente     = "none",
    scolarisation    = "none",
    branche_etudes   = "none",
    statut_emploi    = "none",      # NA structurel (inactifs) → garder NA
    sit_occupation   = "none",
    sit_residence    = "none"
  )
)

# =============================================================================
# EXECUTION
# =============================================================================

message("Lecture de rgph5_ind_renamed.csv...")
df <- read_csv(
  file.path(MAIN_DATA_PATH, "rgph5_ind_renamed.csv"),
  show_col_types = FALSE
)
message(paste0("  ", nrow(df), " lignes x ", ncol(df), " colonnes"))

# Derivation de l'age (avant pipeline : annee_naiss sera supprimee par drop_vars)
message("\nDerivation de l'age depuis l'annee de naissance...")
df <- derive_age_rgph(df, annee_recensement = ANNEE_RECENSEMENT)

# Pipeline de nettoyage complet
df_clean <- run_cleaning_pipeline(
  df       = df,
  params   = CLEANING_PARAMS,
  key_cols = c("men_id", "num_ordre"),
  label    = "RGPH5 Individus"
)

# Correction NA alphabetisation → 0 (post-pipeline)
message("\nCorrection NA alphabetisation...")
df_clean <- fix_alpha_na(df_clean)

# Sauvegarde
message("\nSauvegarde...")
if (!dir.exists(MAIN_DATA_PATH)) dir.create(MAIN_DATA_PATH, recursive = TRUE)
fwrite(df_clean, file.path(MAIN_DATA_PATH, "rgph5_ind_clean.csv"))

message(glue(
  "Nettoyage termine.\n",
  "  rgph5_ind_clean.csv : {nrow(df_clean)} lignes x {ncol(df_clean)} colonnes"
))
