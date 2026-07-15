rm(list = ls())
gc()

pacman::p_load(rmarkdown, glue, here)

source(here("cleansurvey/config.R"))

# =============================================================================
# PARAMETRES QAQC
# Pour adapter : modifier uniquement cette section.
# =============================================================================

QAQC_PARAMS <- list(

  # Fichier d'entree (sortie du step 2_build_tables)
  input_individus = here(OUTPUT_PATH, "table_individus.csv"),
  input_menages   = here(OUTPUT_PATH, "table_menages.csv"),

  # Design d'enquete / ponderation
  weight_var  = "poids_strate",   # variable de ponderation (NULL si non ponderee)
  strata_var  = "strate",         # variable de stratification
  cluster_var = NULL,             # pas de cluster au niveau individu dans RGPH

  # Identifiants uniques
  id_vars_ind = c("men_id", "num_ordre"),
  id_vars_men = "men_id",

  # --- INDIVIDUS : variables a decrire (univarie) ---
  # taille_menage n'est plus dans la table individus (elle appartient au module C)
  vars_numeric = c("age", "niv_etudes_groupe", "alpha_score", "nb_domaines_handicap"),

  # Variables categorielles a decrire (univarie)
  vars_categ = c(
    "sexe", "milieu", "region",
    "lien_parente", "sit_mat",
    "scolarisation", "branche_etudes",
    "statut_emploi", "sit_occupation",
    "sit_residence",
    # MODULE B — variables derivees (2_derive_modules.R)
    "statut_activite", "isic_rev4_section", "migrant_type"
  ),

  # Indicateurs cles RGPH (bivariation)
  indicators = list(

    list(
      label              = "Taux d'alphabetisation (15 ans et plus)",
      numerator_expr     = "alpha_au_moins_une == 1",
      denominator_filter = "!is.na(age) & age >= 15",
      breakdown_vars     = c("sexe", "milieu", "region")
    ),

    list(
      label              = "Taux de scolarisation net (6-14 ans)",
      numerator_expr     = "grepl('actuellement', as.character(scolarisation), ignore.case = TRUE)",
      denominator_filter = "!is.na(age) & age >= 6 & age <= 14",
      breakdown_vars     = c("sexe", "milieu", "region")
    ),

    # NB : on s'appuie sur les variables derivees du MODULE B plutot que de
    # recalculer la logique ici. `grepl('ccup', statut_emploi)` capturait aussi
    # "Occupe au foyer" (un INACTIF) et surestimait le taux d'occupation.
    list(
      label              = "Taux d'occupation (15-64 ans)",
      numerator_expr     = "statut_activite == 'Occupe'",
      denominator_filter = "!is.na(age) & age >= 15 & age <= 64",
      breakdown_vars     = c("sexe", "milieu")
    ),

    list(
      label              = "Taux de chomage (population active 15-64 ans)",
      numerator_expr     = "statut_activite == 'Chomeur'",
      denominator_filter = "!is.na(age) & age >= 15 & age <= 64 & statut_activite %in% c('Occupe','Chomeur')",
      breakdown_vars     = c("sexe", "milieu")
    ),

    # Migration : migrant_5ans traite correctement le code "Notappl"
    # (= n'a pas change de lieu). Une comparaison brute region_5ans != region
    # classait tout le monde comme migrant.
    list(
      label              = "Proportion de migrants recents (5 ans)",
      numerator_expr     = "migrant_5ans == 1",
      denominator_filter = "!is.na(migrant_5ans)",
      breakdown_vars     = c("sexe", "milieu")
    ),

    list(
      label              = "Proportion de migrants duree de vie",
      numerator_expr     = "migrant_duree_vie == 1",
      denominator_filter = "!is.na(migrant_duree_vie)",
      breakdown_vars     = c("sexe", "milieu")
    ),

    list(
      label              = "Prevalence du handicap (Washington Group, difficulte >= 2)",
      numerator_expr     = "handicap_global == 1",
      denominator_filter = "!is.na(handicap_global)",
      breakdown_vars     = c("sexe", "milieu")
    )
  ),

  # ==========================================================================
  # MENAGES (MODULE C)
  # ==========================================================================

  vars_numeric_men = c("taille_menage", "taille_menage_declaree", "nb_hommes",
                       "nb_femmes", "nb_moins_15", "nb_65_plus", "nb_handicap",
                       "age_cm", "ratio_dependance"),

  vars_categ_men = c("milieu", "region", "type_menage", "typologie_menage",
                     "sexe_cm", "sit_mat_cm", "statut_emploi_cm", "isic_section_cm"),

  indicators_men = list(
    list(
      label              = "Menages diriges par une femme",
      numerator_expr     = "cm_femme == 1",
      denominator_filter = "!is.na(cm_femme)",
      breakdown_vars     = c("milieu", "region")
    ),
    list(
      label              = "Menages de grande taille (10 personnes et plus)",
      numerator_expr     = "taille_menage >= 10",
      denominator_filter = "!is.na(taille_menage)",
      breakdown_vars     = c("milieu", "region")
    ),
    list(
      label              = "Menages comptant au moins une personne handicapee",
      numerator_expr     = "nb_handicap >= 1",
      denominator_filter = "!is.na(nb_handicap)",
      breakdown_vars     = c("milieu")
    ),
    list(
      label              = "Menages monopersonnels",
      numerator_expr     = "grepl('Monopersonnel', typologie_menage)",
      denominator_filter = "!is.na(typologie_menage)",
      breakdown_vars     = c("milieu")
    ),
    list(
      label              = "Chefs de menage sans instruction (niveau 0)",
      numerator_expr     = "niv_etudes_cm == 0",
      denominator_filter = "!is.na(niv_etudes_cm)",
      breakdown_vars     = c("milieu")
    )
  ),

  # Controles specifiques au menage. L'ecart de taille est le controle central :
  # il confronte la taille recalculee sur les individus a celle derivee par l'ANSD.
  consistency_checks_men = list(
    list(
      label          = "Ecart entre taille recalculee et taille declaree (ANSD)",
      condition_expr = "!is.na(taille_menage_declaree) & taille_menage != taille_menage_declaree"
    ),
    list(
      label          = "Ecart d'age du CM avec la valeur ANSD (> 1 an)",
      condition_expr = "!is.na(age_cm) & !is.na(age_cm_ansd) & abs(age_cm - age_cm_ansd) > 1"
    ),
    list(
      label          = "Taille du menage nulle ou negative",
      condition_expr = "is.na(taille_menage) | taille_menage < 1"
    ),
    list(
      label          = "Menage sans profil de chef de menage (age_cm manquant)",
      condition_expr = "is.na(age_cm)"
    ),
    list(
      label          = "Doublons sur la cle menage (men_id)",
      condition_expr = "duplicated(men_id)"
    ),
    list(
      label          = "Somme hommes + femmes differente de la taille du menage",
      condition_expr = "(nb_hommes + nb_femmes) != taille_menage"
    )
  ),

  # Verifications de coherence (reproduit les regles du cleaning pour le rapport)
  consistency_checks = list(
    list(
      label          = "Age < 12 avec statut matrimonial non celibataire",
      condition_expr = "!is.na(age) & age < 12 & !is.na(sit_mat) & !grepl('libataire', as.character(sit_mat), ignore.case = TRUE)"
    ),
    list(
      label          = "Age < 5 avec scolarisation declaree",
      condition_expr = "!is.na(age) & age < 5 & !is.na(scolarisation) & !grepl('jamais', as.character(scolarisation), ignore.case = TRUE)"
    ),
    list(
      label          = "Age < 10 avec statut d'emploi = occupe",
      condition_expr = "!is.na(age) & age < 10 & !is.na(statut_emploi) & grepl('ccup', as.character(statut_emploi), ignore.case = TRUE)"
    ),
    list(
      label          = "Doublons sur la cle individu (men_id x num_ordre)",
      condition_expr = "duplicated(paste(men_id, num_ordre))"
    )
  ),

  # ==========================================================================
  # PAGE DE GARDE ET METADONNEES
  # ==========================================================================

  logo_ansd  = here("assets/logo_ansd.png"),
  logo_ensae = here("assets/logo_ensae.png"),

  institution = "Agence Nationale de la Statistique et de la Demographie",
  formation   = "Ecole Nationale de la Statistique et de l'Analyse Economique (ENSAE) — Dakar",
  annee       = "Ingenieurs Statisticiens Economistes 3e annee (ISE3) — 2025/2026",

  students = data.frame(
    prenom = c("Abdou Hamid", "Rasmane", "Adoumbaye", "Mame El Hadji", "Inoussa"),
    nom    = c("ALAGBE", "BAMOGO", "MADJYAM", "SARR", "ZAONGO"),
    stringsAsFactors = FALSE
  ),

  report_eyebrow  = "Traitement de donnees — Projet RGPH5",
  report_title    = "Rapport de Qualite des Donnees (QAQC)",
  report_subtitle = "Recensement General de la Population et de l'Habitat du Senegal (RGPH5) — Statistiques descriptives apres traitement",
  report_author   = "Pipeline de traitement RGPH5",
  output_file     = "qaqc_rgph5_report.html"
)

# =============================================================================
# RENDU DU RAPPORT
# =============================================================================

message(strrep("=", 60))
message("Generation du rapport QAQC...")
message(strrep("=", 60))

# rmarkdown a besoin de pandoc. RStudio le fournit via RSTUDIO_PANDOC, mais un
# lancement en terminal (Rscript / run_all.R) ne le trouve pas : on le localise.
if (!rmarkdown::pandoc_available()) {
  candidats <- c(
    "C:/Program Files/RStudio/resources/app/bin/quarto/bin/tools",
    "C:/Program Files/RStudio/bin/pandoc",
    "C:/Program Files/RStudio/bin/quarto/bin/tools",
    "/usr/lib/rstudio/bin/pandoc",
    "/Applications/RStudio.app/Contents/Resources/app/quarto/bin/tools"
  )
  trouve <- Filter(function(d) file.exists(file.path(d, "pandoc.exe")) ||
                               file.exists(file.path(d, "pandoc")), candidats)
  if (length(trouve) > 0) {
    Sys.setenv(RSTUDIO_PANDOC = trouve[1])
    message(glue("  [pandoc] localise : {trouve[1]}"))
  } else {
    stop("pandoc introuvable. Lancez ce script depuis RStudio, ou installez pandoc ",
         "(https://pandoc.org/installing.html) et ajoutez-le au PATH.")
  }
}

output_dir <- here("data/output_qaqc")
if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

rmarkdown::render(
  input       = here("cleansurvey/9_qaqc/1_survey_data_qaqc/qaqc_report.Rmd"),
  output_file = QAQC_PARAMS$output_file,
  output_dir  = output_dir,
  params      = list(qaqc_params = QAQC_PARAMS),
  envir       = new.env(parent = globalenv())
)

message(glue("Rapport sauvegarde : data/output_qaqc/{QAQC_PARAMS$output_file}"))
