# =============================================================================
# utils_menage.R — MODULE C : construction de la table MENAGES
# -----------------------------------------------------------------------------
# Logique reprise de pipeline_menage_rgph5.R, adaptee a la chaine cleansurvey :
# on travaille desormais sur la base NETTOYEE (rgph5_ind_clean.csv), dont les
# variables portent les LIBELLES SPSS en texte. La restitution des labels
# (restituer_label) devient donc inutile.
#
# Apports par rapport a une simple jointure du profil du CM :
#   - resolution des incoherences de chef de menage (absent / multiple)
#   - exclusion des menages collectifs (ou le CM n'a pas de sens)
#   - typologie du menage (Monopersonnel / Nucleaire / Etendu / ...)
#   - taille recalculee et confrontee a la taille declaree
#   - imputation du profil du CM au niveau menage (et non population entiere)
# =============================================================================

pacman::p_load(dplyr, purrr, glue, stringr)

# --- Mode statistique conservant le type d'origine ---------------------------
mode_stat <- function(x) {
  x <- x[!is.na(x)]
  if (length(x) == 0) return(x[NA_integer_])
  ux <- unique(x)
  ux[which.max(tabulate(match(x, ux)))]
}

# --- Classification des liens de parente (sur libelles normalises) -----------
# Detection par motifs : robuste aux accents et aux defauts d'encodage
# (ex. "Frere ou Soe?ur du CM" dans la base source).
.est_chef <- function(lien) str_detect(.norm_txt(lien), "CHEF DE MENAGE")

.groupe_parente <- function(lien) {
  s <- .norm_txt(lien)
  case_when(
    is.na(lien) | s == ""                                   ~ NA_character_,
    str_detect(s, "CHEF DE MENAGE|EPOU|FILS OU FILLE")      ~ "noyau",
    str_detect(s, "SANS LIEN|DOMESTIQUE")                   ~ "sans_lien",
    str_detect(s, "FRERE|SOE|PERE|MERE|PETIT|NEVEU|NIECE|ONCLE|TANTE|BELLE|BEAU|AUTRES PARENTS") ~ "elargie",
    TRUE                                                    ~ "autre"
  )
}

# =============================================================================
# 1. COHERENCE DE LA STRUCTURE FAMILIALE
# =============================================================================

resoudre_chef_menage <- function(df, garder_collectifs = GARDER_MENAGES_COLLECTIFS) {
  message("  [menage] Controle de coherence de la structure des menages")

  # --- Menages collectifs : le CM n'a pas de sens (casernes, internats...) ---
  if (!garder_collectifs && "type_menage" %in% names(df)) {
    n_av <- n_distinct(df$men_id)
    df   <- df %>% filter(is.na(type_menage) |
                          str_detect(.norm_txt(type_menage), "ORDINAIRE"))
    message(glue("    Menages collectifs ecartes : {n_av - n_distinct(df$men_id)}"))
  }

  # --- Un CM de moins de 12 ans = erreur de saisie sur l'age -> NA ----------
  if (all(c("age", "lien_parente") %in% names(df))) {
    idx <- .est_chef(df$lien_parente) & !is.na(df$age) & df$age < 12
    if (sum(idx, na.rm = TRUE) > 0) {
      message(glue("    Ages de CM < 12 ans mis a NA : {sum(idx, na.rm = TRUE)}"))
      df$age[which(idx)] <- NA_real_
    }
  }

  # --- Diagnostic AVANT correction ------------------------------------------
  df$.est_cm <- .est_chef(df$lien_parente)
  anomalies <- df %>%
    group_by(men_id) %>%
    summarise(n_cm = sum(.est_cm, na.rm = TRUE), .groups = "drop") %>%
    mutate(flag_sans_cm = n_cm == 0, flag_cm_multiple = n_cm > 1)

  message(glue("    Menages sans CM detectes    : {sum(anomalies$flag_sans_cm)}"))
  message(glue("    Menages avec CM multiples   : {sum(anomalies$flag_cm_multiple)}"))

  # --- Correction -----------------------------------------------------------
  # Classement par age decroissant puis numero d'ordre (le questionnaire impose
  # d'enregistrer le CM en premiere position).
  df$lien_parente <- as.character(df$lien_parente)

  df <- df %>%
    left_join(anomalies %>% select(men_id, flag_sans_cm, flag_cm_multiple), by = "men_id") %>%
    group_by(men_id) %>%
    arrange(desc(coalesce(age, -1)), num_ordre, .by_group = TRUE) %>%
    # Cas A : aucun CM -> l'individu le plus age devient CM de substitution
    mutate(lien_parente = ifelse(flag_sans_cm & row_number() == 1,
                                 "Chef de menage", lien_parente)) %>%
    mutate(.est_cm = .est_chef(lien_parente)) %>%
    # Cas B : plusieurs CM -> seul le plus age reste CM, les autres deviennent
    # "Autres parents du CM"
    mutate(rang_cm = ifelse(.est_cm, cumsum(.est_cm), NA_integer_),
           lien_parente = ifelse(flag_cm_multiple & !is.na(rang_cm) & rang_cm > 1,
                                 "Autres parents du CM", lien_parente)) %>%
    ungroup() %>%
    arrange(men_id, num_ordre) %>%
    select(-rang_cm, -.est_cm, -flag_sans_cm, -flag_cm_multiple)

  # --- Controle APRES correction -------------------------------------------
  apres <- df %>%
    group_by(men_id) %>%
    summarise(n_cm = sum(.est_chef(lien_parente), na.rm = TRUE), .groups = "drop")
  n_non_resolus <- sum(apres$n_cm != 1)
  message(glue("    Menages sans CM unique apres correction : {n_non_resolus}"))

  list(data = df, anomalies = anomalies, n_non_resolus = n_non_resolus)
}

# =============================================================================
# 2. IMPUTATION DU PROFIL DU CHEF DE MENAGE
# =============================================================================
# Realisee sur la table MENAGE (et non sur les individus) afin que les modes de
# secours refletent la distribution des chefs de menage, et non celle de toute
# la population (enfants et eleves compris).

imputer_profil_cm <- function(tb) {
  message("  [menage] Imputation des caracteristiques manquantes du CM")

  vars_cat <- intersect(c("sexe_cm", "sit_mat_cm", "niv_etudes_cm",
                          "statut_emploi_cm", "sit_occupation_cm",
                          "isic_section_cm"), names(tb))
  if (length(vars_cat) == 0 && !"age_cm" %in% names(tb)) return(tb)

  # Variables de stratification de l'imputation, si elles sont disponibles.
  # (drop_vars() peut avoir retire une colonne constante : on s'y adapte et on
  #  retombe alors sur le mode/la mediane national(e).)
  grp <- intersect("milieu", names(tb))

  if (length(vars_cat) > 0) {
    modes_nat <- lapply(tb[vars_cat], mode_stat)
    imputer <- function(d) {
      d %>% mutate(across(all_of(vars_cat),
        ~ ifelse(is.na(.x), coalesce(mode_stat(.x), modes_nat[[cur_column()]]), .x)))
    }
    tb <- if (length(grp) > 0)
      tb %>% group_by(across(all_of(grp))) %>% imputer() %>% ungroup()
    else imputer(tb)
  }

  # Age du CM : mediane par milieu x sexe, puis mediane nationale en secours
  if ("age_cm" %in% names(tb)) {
    mediane_age_nat <- median(tb$age_cm, na.rm = TRUE)
    grp_age <- intersect(c("milieu", "sexe_cm"), names(tb))
    imputer_age <- function(d) {
      d %>% mutate(age_cm = ifelse(is.na(age_cm),
        coalesce(median(age_cm, na.rm = TRUE), mediane_age_nat), age_cm))
    }
    tb <- if (length(grp_age) > 0)
      tb %>% group_by(across(all_of(grp_age))) %>% imputer_age() %>% ungroup()
    else imputer_age(tb)
  }
  tb
}

# =============================================================================
# 3. CONSTRUCTION DE LA TABLE MENAGES
# =============================================================================
# Remplace la version simple de utils.R (simple jointure du profil du CM).

build_table_menages <- function(df) {
  message(paste0("\n", strrep("-", 50)))
  message("Construction de table_menages...")

  res <- resoudre_chef_menage(df)
  d   <- res$data

  # --- Attributs du menage (constants dans le menage) -----------------------
  hh_cols <- intersect(c("men_id", "region", "departement", "commune", "milieu",
                         "type_menage", "type_collectif", "taille_menage",
                         "strate", "poids_strate"), names(d))
  # Variables ANSD deja agregees : conservees pour controle de coherence
  ansd_cols <- intersect(c("age_cm", "sexe_cm", "secteur_cm"), names(d))

  base_hh <- d %>%
    select(all_of(c(hh_cols, ansd_cols))) %>%
    distinct(men_id, .keep_all = TRUE) %>%
    rename_with(~ paste0(.x, "_ansd"), .cols = any_of(ansd_cols))

  # Taille declaree (source ANSD) : conservee pour confrontation a la taille
  # recalculee a partir du nombre de lignes du menage.
  if ("taille_menage" %in% names(base_hh)) {
    base_hh <- base_hh %>% rename(taille_menage_declaree = taille_menage)
  }

  # --- Structure et typologie du menage ------------------------------------
  structure_hh <- d %>%
    mutate(.grp = .groupe_parente(lien_parente)) %>%
    group_by(men_id) %>%
    summarise(
      taille_menage    = n(),
      nb_hommes        = sum(str_detect(.norm_txt(sexe), "^M"), na.rm = TRUE),
      nb_femmes        = sum(str_detect(.norm_txt(sexe), "^F"), na.rm = TRUE),
      nb_moins_15      = sum(age < 15, na.rm = TRUE),
      nb_65_plus       = sum(age >= 65, na.rm = TRUE),
      nb_handicap      = sum(handicap_global == 1, na.rm = TRUE),
      .groupes         = list(unique(na.omit(.grp))),
      .groups = "drop"
    ) %>%
    mutate(
      typologie_menage = case_when(
        taille_menage == 1 ~ "Monopersonnel",
        map_lgl(.groupes, ~ length(.x) > 0 && all(.x == "noyau")) ~ "Nucleaire",
        map_lgl(.groupes, ~ "elargie"   %in% .x) ~ "Etendu / Complexe",
        map_lgl(.groupes, ~ "sans_lien" %in% .x) ~ "Avec personnes sans lien / domestiques",
        TRUE ~ "Indetermine"
      )
    ) %>%
    select(-.groupes)

  # --- Profil du chef de menage (depuis SA propre ligne individuelle) -------
  cm_cols <- intersect(c("age", "sexe", "niv_etudes_groupe", "diplome", "sit_mat",
                         "statut_emploi", "sit_occupation", "secteur_activite",
                         "isic_rev4_section", "isic_rev4_libelle"), names(d))

  profil_cm <- d %>%
    filter(.est_chef(lien_parente)) %>%
    group_by(men_id) %>%
    slice_min(num_ordre, n = 1, with_ties = FALSE) %>%
    ungroup() %>%
    select(all_of(c("men_id", cm_cols))) %>%
    rename_with(~ recode(.x,
      age               = "age_cm",
      sexe              = "sexe_cm",
      niv_etudes_groupe = "niv_etudes_cm",
      diplome           = "diplome_cm",
      sit_mat           = "sit_mat_cm",
      statut_emploi     = "statut_emploi_cm",
      sit_occupation    = "sit_occupation_cm",
      secteur_activite  = "secteur_activite_cm",
      isic_rev4_section = "isic_section_cm",
      isic_rev4_libelle = "isic_libelle_cm"), .cols = -men_id)

  # --- Assemblage : aucun menage perdu par construction --------------------
  table_men <- base_hh %>%
    left_join(structure_hh, by = "men_id") %>%
    left_join(profil_cm,    by = "men_id") %>%
    imputer_profil_cm() %>%
    mutate(
      cm_femme = as.integer(str_detect(.norm_txt(sexe_cm), "^F")),
      ratio_dependance = ifelse((taille_menage - nb_moins_15 - nb_65_plus) > 0,
                                (nb_moins_15 + nb_65_plus) /
                                  (taille_menage - nb_moins_15 - nb_65_plus), NA_real_)
    )

  # --- Controles de coherence pour le QAQC ---------------------------------
  n_sans_profil <- sum(is.na(table_men$sexe_cm) | is.na(table_men$age_cm))
  ecart_taille  <- if ("taille_menage_declaree" %in% names(table_men))
    sum(table_men$taille_menage != table_men$taille_menage_declaree, na.rm = TRUE) else NA

  attr(table_men, "qaqc_menage") <- list(
    menages_sans_cm_detectes     = sum(res$anomalies$flag_sans_cm),
    menages_cm_multiples         = sum(res$anomalies$flag_cm_multiple),
    menages_sans_cm_non_resolus  = res$n_non_resolus,
    menages_sans_profil_cm       = n_sans_profil,
    ecart_taille_declaree_calc   = ecart_taille
  )

  message(glue("  → {nrow(table_men)} menages x {ncol(table_men)} colonnes"))
  message(glue("    Menages sans profil de CM : {n_sans_profil}"))
  table_men
}
