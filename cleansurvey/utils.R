# =============================================================================
# utils.R — Fonctions du pipeline RGPH5 cote INDIVIDUS
# =============================================================================
# Principe de scalabilite :
#   Les FONCTIONS ici gèrent tous les problemes POSSIBLES d'une variable.
#   Le CLEANING_PARAMS dans 1_clean_ind.R dit QUOI appliquer sur QUOI.
#   Pour adapter a un autre recensement : modifier CLEANING_PARAMS, pas ce fichier.
#
# Sommaire :
#   1. Fonctions generiques (dictionnaire, doublons, bornes, imputation...)
#   2. Fonctions generiques complementaires (binaires, entiers, outliers...)
#   3. Orchestrateur du nettoyage : run_cleaning_pipeline()
#   4. MODULE A — specifiques RGPH5 : age, alphabetisation, table individus
#   5. MODULE B — Emploi / Handicap / Migration : derivations + ISIC Rev.4
#
# Le MODULE C (menage) est isole dans cleansurvey/utils_menage.R.
# =============================================================================

pacman::p_load(dplyr, stringr, forcats, glue, purrr, tibble)

# =============================================================================
# 0. ACCES AUX DONNEES SOURCE (local ou Google Drive)
# =============================================================================
# Le pipeline est auto-suffisant : si la base n'est pas presente localement,
# elle est telechargee UNE SEULE FOIS depuis le dossier Google Drive public
# declare dans config.R, puis reutilisee depuis data/.

# Telecharge un fichier du dossier Drive public vers dest_dir.
telecharger_depuis_drive <- function(fichier, dest_dir = MAIN_DATA_PATH,
                                     url = DRIVE_FOLDER_URL) {
  pacman::p_load(googledrive)
  googledrive::drive_deauth()   # dossier partage par lien : aucune authentification

  if (!dir.exists(dest_dir)) dir.create(dest_dir, recursive = TRUE)
  dest <- file.path(dest_dir, fichier)

  message(glue("  [drive] Recherche de '{fichier}' dans le dossier partage..."))
  contenu <- googledrive::drive_ls(googledrive::as_id(url))
  hit     <- contenu[contenu$name == fichier, ]
  if (nrow(hit) == 0) {
    stop(glue("Fichier '{fichier}' introuvable sur le Drive. ",
              "Fichiers disponibles : {paste(contenu$name, collapse=', ')}"))
  }

  message(glue("  [drive] Telechargement en cours (cela peut prendre plusieurs minutes)..."))
  googledrive::drive_download(googledrive::as_id(hit$id[1]), path = dest, overwrite = TRUE)
  message(glue("  [drive] Telecharge : {dest}"))
  dest
}

# Renvoie le chemin de la base : cherche en local, sinon telecharge.
resoudre_source_donnees <- function(fichier = RAW_DATA_FILE,
                                    candidats = CHEMINS_DONNEES_CANDIDATS) {
  for (p in candidats) {
    if (file.exists(p)) {
      message(glue("  [donnees] Fichier local trouve : {p}"))
      return(p)
    }
  }
  if (!isTRUE(UTILISER_DRIVE)) {
    stop(glue("'{fichier}' introuvable en local et UTILISER_DRIVE = FALSE. ",
              "Deposez la base dans {MAIN_DATA_PATH}/ ou activez le Drive."))
  }
  message(glue("  [donnees] Fichier absent en local -> telechargement depuis Google Drive"))
  telecharger_depuis_drive(fichier)
}

# =============================================================================
# 1. FONCTIONS DU PROF (identiques)
# =============================================================================

apply_var_dictionary <- function(df, dict) {
  stopifnot(all(c("var_orig", "var_new", "type_new", "keep") %in% names(dict)))

  dict <- dict %>%
    filter(var_orig %in% names(df), !is.na(var_new), var_new != "")

  rename_map <- setNames(dict$var_orig, dict$var_new)
  df <- df %>% rename(!!!rename_map)

  label_map <- setNames(dict$label_new, dict$var_new)
  for (v in intersect(names(df), names(label_map))) {
    attr(df[[v]], "label") <- label_map[[v]]
  }

  for (i in seq_len(nrow(dict))) {
    v <- dict$var_new[i]
    t <- dict$type_new[i]
    if (!v %in% names(df)) next
    if      (t == "factor")    df[[v]] <- haven::as_factor(df[[v]], levels = "labels")
    else if (t == "numeric")   df[[v]] <- suppressWarnings(as.numeric(df[[v]]))
    else if (t == "character") df[[v]] <- as.character(df[[v]])
  }

  vars_keep <- dict %>% filter(tolower(keep) == "yes") %>% pull(var_new)
  df %>% select(any_of(vars_keep))
}

apply_modality_dictionary <- function(df, dict) {
  vars_to_recode <- intersect(names(df), unique(dict$var_name))
  df %>%
    mutate(across(all_of(vars_to_recode), ~ {
      if (!is.factor(.x)) return(.x)
      d <- dict %>% filter(var_name == cur_column())
      if (nrow(d) == 0) return(.x)
      fct_relabel(.x, function(lvls) {
        idx <- match(lvls, d$label_init)
        ifelse(is.na(idx), lvls, d$label_new[idx])
      })
    }))
}

dedup <- function(df, key_cols) {
  n_before <- nrow(df)
  df       <- df %>% distinct(across(all_of(key_cols)), .keep_all = TRUE)
  n_dup    <- n_before - nrow(df)
  if (n_dup > 0) {
    message(glue("  [dedup] {n_dup} doublon(s) sur ({paste(key_cols, collapse=', ')})"))
  } else {
    message(glue("  [dedup] Aucun doublon sur ({paste(key_cols, collapse=', ')})"))
  }
  df
}

drop_vars <- function(df, params) {
  to_drop      <- intersect(names(df), params$vars_to_drop)
  constant_cols <- names(df)[sapply(df, function(x) length(unique(na.omit(x))) == 1)]
  constant_cols <- setdiff(constant_cols, names(df)[1])
  all_drop      <- unique(c(to_drop, constant_cols))
  if (length(all_drop) > 0) {
    message(glue("  [drop_vars] {length(all_drop)} colonne(s) : {paste(head(all_drop,5), collapse=', ')}{if(length(all_drop)>5) '...' else ''}"))
  }
  df %>% select(-any_of(all_drop))
}

normalize_categ <- function(df) {
  char_cols <- names(df)[sapply(df, is.character)]
  df <- df %>% mutate(across(all_of(char_cols), ~ str_squish(str_trim(.x))))
  message(glue("  [normalize_categ] {length(char_cols)} colonne(s) normalisee(s)"))
  df
}

bound_numeric <- function(df, params) {
  for (v in intersect(names(df), names(params$numeric_bounds))) {
    lo <- params$numeric_bounds[[v]][1]
    hi <- params$numeric_bounds[[v]][2]
    df[[v]] <- suppressWarnings(as.numeric(df[[v]]))
    n_out <- sum(!is.na(df[[v]]) & (df[[v]] < lo | df[[v]] > hi), na.rm = TRUE)
    if (n_out > 0) {
      df[[v]] <- ifelse(!is.na(df[[v]]) & (df[[v]] < lo | df[[v]] > hi), NA_real_, df[[v]])
      message(glue("  [bound_numeric] {v} : {n_out} valeur(s) hors [{lo}, {hi}] → NA"))
    }
  }
  df
}

impute_numeric <- function(df, params) {
  for (v in intersect(names(df), names(params$numeric_impute))) {
    strat <- params$numeric_impute[[v]]
    n_na  <- sum(is.na(df[[v]]))
    if (n_na == 0 || strat == "none") next
    fill_val <- switch(strat,
      "median" = median(df[[v]], na.rm = TRUE),
      "mean"   = mean(df[[v]],   na.rm = TRUE),
      "zero"   = 0, NA_real_)
    df[[v]] <- ifelse(is.na(df[[v]]), fill_val, df[[v]])
    message(glue("  [impute_numeric] {v} : {n_na} NA → {strat} ({round(fill_val, 2)})"))
  }
  df
}

impute_categ <- function(df, params) {
  for (v in intersect(names(df), names(params$categ_impute))) {
    strat <- params$categ_impute[[v]]
    n_na  <- sum(is.na(df[[v]]))
    if (n_na == 0 || strat == "none") next
    fill_val <- if (strat == "mode") names(sort(table(df[[v]]), decreasing=TRUE))[1] else strat
    df[[v]] <- ifelse(is.na(df[[v]]), fill_val, df[[v]])
    message(glue("  [impute_categ] {v} : {n_na} NA → '{fill_val}'"))
  }
  df
}

apply_consistency_rules <- function(df, params) {
  for (rule in params$consistency_rules) {
    mask <- tryCatch(
      eval(parse(text = rule$condition), envir = df),
      error = function(e) {
        message(glue("  [consistency] '{rule$label}' : erreur → {e$message}"))
        rep(FALSE, nrow(df))
      }
    )
    mask[is.na(mask)] <- FALSE
    n <- sum(mask)
    if (n == 0) next
    if (rule$action == "na") {
      df[[rule$target]][mask] <- NA
      message(glue("  [consistency] '{rule$label}' : {n} ligne(s) → NA sur {rule$target}"))
    } else if (rule$action == "flag") {
      fc <- paste0("flag_", rule$target)
      df[[fc]] <- if (fc %in% names(df)) df[[fc]] | mask else mask
      message(glue("  [consistency] '{rule$label}' : {n} ligne(s) → {fc}"))
    }
  }
  df
}

# =============================================================================
# 2. NOUVELLES FONCTIONS — rendent le pipeline exhaustif
# =============================================================================

# Corrige les variables binaires {0,1}
# Toute valeur hors {0,1} → NA, meme si le recensement actuel ne l'a pas
clean_binary_vars <- function(df, params) {
  if (is.null(params$binary_vars)) return(df)
  for (v in intersect(params$binary_vars, names(df))) {
    df[[v]] <- suppressWarnings(as.numeric(df[[v]]))
    invalid  <- !is.na(df[[v]]) & !df[[v]] %in% c(0, 1)
    n_inv    <- sum(invalid)
    if (n_inv > 0) {
      vals_obs <- paste(unique(df[[v]][invalid]), collapse = ", ")
      df[[v]][invalid] <- NA_real_
      message(glue("  [clean_binary] {v} : {n_inv} valeur(s) hors {{0,1}} ({vals_obs}) → NA"))
    }
  }
  df
}

# Detruit les valeurs decimales pour les variables qui doivent etre entieres
# Ex : age = 25.7 → 25 (arrondi) ou NA selon la strategie
round_integer_vars <- function(df, params) {
  if (is.null(params$integer_vars)) return(df)
  for (v in intersect(names(params$integer_vars), names(df))) {
    strat <- params$integer_vars[[v]]  # "round" | "floor" | "na"
    df[[v]] <- suppressWarnings(as.numeric(df[[v]]))
    decimal <- !is.na(df[[v]]) & df[[v]] != floor(df[[v]])
    n_dec   <- sum(decimal)
    if (n_dec > 0) {
      if (strat == "round") {
        df[[v]][decimal] <- round(df[[v]][decimal])
        message(glue("  [integer_vars] {v} : {n_dec} valeur(s) decimale(s) → arrondie(s)"))
      } else if (strat == "floor") {
        df[[v]][decimal] <- floor(df[[v]][decimal])
        message(glue("  [integer_vars] {v} : {n_dec} valeur(s) decimale(s) → partie entiere"))
      } else {
        df[[v]][decimal] <- NA_real_
        message(glue("  [integer_vars] {v} : {n_dec} valeur(s) decimale(s) → NA"))
      }
    }
  }
  df
}

# Detecte les outliers statistiques (IQR ou z-score)
# Action : "flag" (cree flag_outlier_X) ou "na" (remplace par NA)
detect_statistical_outliers <- function(df, params) {
  if (is.null(params$outlier_detection)) return(df)
  for (v in intersect(names(params$outlier_detection), names(df))) {
    cfg <- params$outlier_detection[[v]]
    x   <- suppressWarnings(as.numeric(df[[v]]))
    is_out <- if (cfg$method == "iqr") {
      q1  <- quantile(x, 0.25, na.rm = TRUE)
      q3  <- quantile(x, 0.75, na.rm = TRUE)
      iqr <- q3 - q1
      !is.na(x) & (x < q1 - cfg$threshold * iqr | x > q3 + cfg$threshold * iqr)
    } else if (cfg$method == "zscore") {
      mu <- mean(x, na.rm = TRUE)
      sg <- sd(x,   na.rm = TRUE)
      !is.na(x) & sg > 0 & abs((x - mu) / sg) > cfg$threshold
    } else {
      rep(FALSE, length(x))
    }
    n <- sum(is_out, na.rm = TRUE)
    if (n == 0) next
    if (cfg$action == "flag") {
      fc         <- paste0("flag_outlier_", v)
      df[[fc]]   <- is_out
      message(glue("  [outlier/{cfg$method}] {v} : {n} outlier(s) → {fc}"))
    } else if (cfg$action == "na") {
      df[[v]][is_out] <- NA_real_
      message(glue("  [outlier/{cfg$method}] {v} : {n} outlier(s) → NA"))
    }
  }
  df
}

# Verifie les modalites attendues pour les variables categorielles
# Si une valeur ne correspond pas au pattern attendu → flag ou NA
# Utilise des regex pour etre robuste aux problemes d'encodage
check_expected_modalities <- function(df, params) {
  if (is.null(params$expected_modalities)) return(df)
  for (v in intersect(names(params$expected_modalities), names(df))) {
    cfg     <- params$expected_modalities[[v]]
    vals    <- as.character(df[[v]])
    # Construire le masque : NA exclus, valeur ne correspond pas au pattern
    is_unexp <- !is.na(vals) & !grepl(cfg$pattern, vals, perl = TRUE)
    n        <- sum(is_unexp)
    if (n == 0) next
    unexp_ex <- paste(head(unique(vals[is_unexp]), 3), collapse = ", ")
    message(glue("  [modalities] {v} : {n} valeur(s) inattendue(s) ({unexp_ex}...)"))
    if (cfg$action == "na") {
      df[[v]][is_unexp] <- NA
      message(glue("                → remplacees par NA"))
    } else if (cfg$action == "flag") {
      fc       <- paste0("flag_mod_", v)
      df[[fc]] <- is_unexp
      message(glue("                → flaggees dans {fc}"))
    }
  }
  df
}

# =============================================================================
# 3. ORCHESTRATEUR — pipeline complet
# =============================================================================

run_cleaning_pipeline <- function(df, params, key_cols, label = "") {
  message(paste0("\n", strrep("=", 60)))
  message(glue("Nettoyage : {label}  ({nrow(df)} lignes x {ncol(df)} colonnes)"))
  message(strrep("=", 60))

  df <- df %>%
    dedup(key_cols)                          %>%  # doublons
    drop_vars(params)                        %>%  # colonnes inutiles + constantes
    normalize_categ()                        %>%  # espaces
    clean_binary_vars(params)                %>%  # binaires hors {0,1}
    round_integer_vars(params)               %>%  # decimales invalides
    bound_numeric(params)                    %>%  # bornes structurelles
    detect_statistical_outliers(params)      %>%  # outliers IQR/z-score
    check_expected_modalities(params)        %>%  # modalites inattendues
    apply_consistency_rules(params)          %>%  # coherence inter-variables
    impute_numeric(params)                   %>%  # imputation numerique
    impute_categ(params)                         # imputation categorielle

  message(glue("\n  Resultat : {nrow(df)} lignes x {ncol(df)} colonnes"))
  df
}

# =============================================================================
# 4. MODULE A — Demographie / Geographie / Education (specifiques RGPH5)
# =============================================================================

derive_age_rgph <- function(df, annee_recensement) {
  if (!"annee_naiss" %in% names(df)) {
    message("  [derive_age] annee_naiss absente — ignoree")
    return(df)
  }
  df$age        <- suppressWarnings(as.numeric(df$age))
  df$annee_naiss <- suppressWarnings(as.numeric(df$annee_naiss))
  age_calc <- ifelse(
    !is.na(df$annee_naiss) & df$annee_naiss >= 1900 & df$annee_naiss <= annee_recensement,
    annee_recensement - df$annee_naiss, NA_real_
  )
  df$age <- ifelse(
    !is.na(df$age) & !is.na(age_calc) & abs(df$age - age_calc) <= 1, df$age,
    ifelse(is.na(df$age) & !is.na(age_calc), age_calc,
    ifelse(!is.na(age_calc), age_calc, df$age))
  )
  message(glue("  [derive_age] Age derive depuis annee_naiss. NA restants : {sum(is.na(df$age))}"))
  df
}

fix_alpha_na <- function(df) {
  alpha_cols <- names(df)[startsWith(names(df), "alpha_")]
  n_total    <- 0
  for (col in alpha_cols) {
    n_na <- sum(is.na(df[[col]]))
    if (n_na > 0) { df[[col]][is.na(df[[col]])] <- 0; n_total <- n_total + n_na }
  }
  if (n_total > 0) message(glue("  [fix_alpha_na] {n_total} NA → 0 sur {length(alpha_cols)} variable(s) alpha"))
  df
}

build_table_individus <- function(df) {
  message(paste0("\n", strrep("-", 50)))
  message("Construction de table_individus...")
  # Attributs propres au menage, retires de la table individus.
  # `strate` et `poids_strate` sont CONSERVES : le poids de sondage s'applique
  # a l'individu et il est indispensable pour ponderer les estimations du QAQC.
  cols_men <- c("type_menage","type_collectif","taille_menage",
                "age_cm","sexe_cm","secteur_cm")
  df_ind   <- df %>% select(-any_of(cols_men))
  alpha_cols <- names(df_ind)[startsWith(names(df_ind), "alpha_") &
                               !names(df_ind) %in% c("alpha_score","alpha_au_moins_une")]
  if (length(alpha_cols) > 0) {
    alpha_mat              <- df_ind[, alpha_cols, drop = FALSE]
    df_ind$alpha_score     <- rowSums(sapply(alpha_mat, as.numeric), na.rm = TRUE)
    df_ind$alpha_au_moins_une <- as.integer(df_ind$alpha_score > 0)
  }
  message(glue("  → {nrow(df_ind)} individus x {ncol(df_ind)} colonnes"))
  df_ind
}

# =============================================================================
# 5. MODULE B — Emploi / Handicap / Migration
# -----------------------------------------------------------------------------
# Derivations thematiques appliquees APRES le nettoyage, par 2_derive_modules.R.
# Les variables d'entree portent les noms du dictionnaire du groupe et
# contiennent les LIBELLES SPSS en texte (converties par apply_var_dictionary),
# et non les codes numeriques.
# =============================================================================

# --- Normalisation de texte (robuste aux accents et a l'encodage) ------------
# "Pêche et Aquaculture" -> "PECHE ET AQUACULTURE"
.norm_txt <- function(x) {
  x <- as.character(x)
  x <- iconv(x, from = "", to = "ASCII//TRANSLIT", sub = "")
  x <- toupper(x)
  x <- gsub("[^A-Z0-9 ]", "", x)
  x <- gsub("\\s+", " ", x)
  trimws(x)
}

# --- 5.1 Classification ISIC Rev. 4 -----------------------------------------
# Les 28 branches de B39A_CLASSIF -> 21 sections ISIC Rev.4 (A a U).
# La jointure se fait sur le LIBELLE normalise (et sur le code si la variable
# est restee numerique) : le pipeline fonctionne dans les deux cas.
ISIC_REV4 <- tibble::tribble(
  ~code, ~libelle_src,                                      ~isic_section, ~isic_libelle,
  1,  "Agriculture",                                        "A", "Agriculture, sylviculture et peche",
  2,  "Elevage",                                            "A", "Agriculture, sylviculture et peche",
  3,  "Sylviculture",                                       "A", "Agriculture, sylviculture et peche",
  4,  "Peche et Aquaculture",                               "A", "Agriculture, sylviculture et peche",
  5,  "Activites extractives",                              "B", "Activites extractives",
  6,  "Agroalimentaire",                                    "C", "Activites de fabrication",
  7,  "Raffinage du petrole",                               "C", "Activites de fabrication",
  8,  "Produits chimiques de base",                         "C", "Activites de fabrication",
  9,  "Materieaux de construction",                         "C", "Activites de fabrication",
  10, "Autres industries manufacturieres",                  "C", "Activites de fabrication",
  11, "Production et Distribution d'electricite",           "D", "Production et distribution d'electricite et de gaz",
  12, "Production et Distribution d'eau",                   "E", "Production et distribution d'eau ; assainissement",
  13, "Construction batiment et genie civil",               "F", "Construction",
  14, "Commerce",                                           "G", "Commerce ; reparation d'automobiles",
  15, "Transport et Entreposage",                           "H", "Transport et entreposage",
  16, "Hebergement et Restauration",                        "I", "Hebergement et restauration",
  17, "Information et Communication",                       "J", "Information et communication",
  18, "Activites financieres d'assurance",                  "K", "Activites financieres et d'assurance",
  19, "Activites immobilieres",                             "L", "Activites immobilieres",
  20, "Services specialises scientifiques et techniques",   "M", "Activites specialisees, scientifiques et techniques",
  21, "Services de soutien aux activites de bureau",        "N", "Activites de services de soutien et de bureau",
  22, "Administation publique",                             "O", "Administration publique et defense",
  23, "Enseignement",                                       "P", "Enseignement",
  24, "Sante et Action sociale",                            "Q", "Sante humaine et action sociale",
  25, "Activites a caractere collectif ou personnel",       "R", "Arts, spectacles et activites recreatives",
  26, "Services domestiques",                               "T", "Activites des menages en tant qu'employeurs",
  27, "Autres services",                                    "S", "Autres activites de services",
  28, "Correction territoriale",                            "U", "Organisations extraterritoriales / correction"
) %>% mutate(cle = .norm_txt(libelle_src))

# --- 5.2 EMPLOI --------------------------------------------------------------
# Rappel de nommage (dictionnaire du groupe) :
#   statut_emploi  <- B36 = situation PAR RAPPORT a l'occupation (occupe/chomeur/inactif)
#   sit_occupation <- B38 = situation DANS l'occupation (independant/salarie...)
# On derive `statut_activite` a partir de B36 pour lever toute ambiguite.
derive_emploi <- function(df) {
  message("  [module B] Emploi : statut d'activite + ISIC Rev.4")

  # Statut d'activite synthetique
  if ("statut_emploi" %in% names(df)) {
    s <- .norm_txt(df$statut_emploi)
    df$statut_activite <- case_when(
      is.na(df$statut_emploi) | s == "" ~ NA_character_,
      s == "OCCUPE"                              ~ "Occupe",   # exact : exclut "OCCUPE AU FOYER"
      str_detect(s, "^CHOMEUR")                  ~ "Chomeur",
      str_detect(s, "RECHERCHE.*PREMIER EMPLOI") ~ "Chomeur",
      TRUE                                       ~ "Inactif"
    )
  }

  # Section ISIC Rev.4
  if ("branche_classif" %in% names(df)) {
    if (is.numeric(df$branche_classif)) {
      idx <- match(df$branche_classif, ISIC_REV4$code)           # variable restee en codes
    } else {
      idx <- match(.norm_txt(df$branche_classif), ISIC_REV4$cle) # variable en libelles
    }
    df$isic_rev4_section <- ISIC_REV4$isic_section[idx]
    df$isic_rev4_libelle <- ISIC_REV4$isic_libelle[idx]

    n_non_apparies <- sum(!is.na(df$branche_classif) & is.na(df$isic_rev4_section))
    if (n_non_apparies > 0)
      message(glue("    ! {n_non_apparies} branches non appariees a ISIC Rev.4 (a verifier)"))
  }

  # Populations de reference
  if ("age" %in% names(df)) {
    df$pop_active_10 <- as.integer(!is.na(df$age) & df$age >= AGE_REF_EMPLOI)
    df$pop_active_15 <- as.integer(!is.na(df$age) & df$age >= AGE_REF_EMPLOI_BIT)
  }

  # Revenus lies a l'emploi : NON COLLECTES par le RGPH (place reservee)
  df$revenu_emploi <- NA_real_

  df
}

# --- 5.3 HANDICAP (variables dichotomiques) ---------------------------------
# Echelle Washington Group (0 = aucune difficulte ... 3 = pas du tout capable).
# Handicap retenu si difficulte >= HANDICAP_SEUIL (2), severe si >= 3.
HANDI_DOMAINES <- c(
  handi_vision    = "Vue",
  handi_audition  = "Audition",
  handi_moteur    = "Mobilite (marche)",
  handi_cognitif  = "Cognition (memoire/concentration)",
  handi_autosoins = "Soins personnels",
  handi_comm      = "Communication"
)

derive_handicap <- function(df) {
  message("  [module B] Handicap : dichotomisation des 6 domaines fonctionnels")

  dom_presents <- intersect(names(HANDI_DOMAINES), names(df))
  for (v in dom_presents) {
    x <- suppressWarnings(as.numeric(df[[v]]))
    df[[paste0(v, "_di")]]  <- case_when(is.na(x) ~ NA_integer_,
                                         x >= HANDICAP_SEUIL ~ 1L, TRUE ~ 0L)
    df[[paste0(v, "_sev")]] <- case_when(is.na(x) ~ NA_integer_,
                                         x >= HANDICAP_SEUIL_SEVERE ~ 1L, TRUE ~ 0L)
  }

  cols_di  <- paste0(dom_presents, "_di")
  cols_sev <- paste0(dom_presents, "_sev")

  if (length(cols_di) > 0) {
    m_di  <- as.matrix(df[cols_di])
    m_sev <- as.matrix(df[cols_sev])
    # NA sur TOUS les domaines -> handicap indetermine (et non "pas de handicap")
    tout_na <- rowSums(!is.na(m_di)) == 0
    df$handicap_global      <- ifelse(tout_na, NA_integer_, as.integer(rowSums(m_di,  na.rm = TRUE) > 0))
    df$handicap_severe      <- ifelse(tout_na, NA_integer_, as.integer(rowSums(m_sev, na.rm = TRUE) > 0))
    df$nb_domaines_handicap <- ifelse(tout_na, NA_integer_, rowSums(m_di, na.rm = TRUE))
  } else {
    df$handicap_global <- NA_integer_; df$handicap_severe <- NA_integer_
    df$nb_domaines_handicap <- NA_integer_
  }

  # Maladies chroniques (blocs mal_* deja binaires 0/1)
  cols_mal <- names(df)[startsWith(names(df), "mal_")]
  if (length(cols_mal) > 0) {
    df$nb_maladies_chroniques <- rowSums(sapply(df[cols_mal], as.numeric), na.rm = TRUE)
    df$a_maladie_chronique    <- as.integer(df$nb_maladies_chroniques > 0)
  }

  df
}

# --- 5.4 MIGRATION — situation de residence sur une periode de reference -----
# POINT CLE : les residences anterieures valent "Notappl" quand la personne
# n'a PAS change de lieu -> ce n'est PAS un lieu different, c'est un NON-MIGRANT.
# Sans ce traitement, le taux de migration duree de vie atteint 100 %.

# TRUE si le libelle signifie "meme lieu / non applicable / inconnu"
.est_non_applicable <- function(x) {
  v <- .norm_txt(x)
  is.na(x) | v %in% LABELS_NON_APPLICABLE
}

# TRUE si le pays renseigne est un pays etranger (migration internationale)
.est_etranger <- function(pays) {
  v <- .norm_txt(pays)
  !.est_non_applicable(pays) & v != .norm_txt(PAYS_REFERENCE)
}

derive_migration <- function(df) {
  message("  [module B] Migration : statut de residence + periodes de reference")

  reg_act <- if ("region" %in% names(df)) .norm_txt(df$region) else rep(NA_character_, nrow(df))
  get_reg <- function(v) if (v %in% names(df)) .norm_txt(df[[v]]) else rep(NA_character_, nrow(df))

  reg_naiss <- get_reg("region_naiss")
  reg_5ans  <- get_reg("region_5ans")
  reg_1an   <- get_reg("region_1an")

  ok_naiss <- if ("region_naiss" %in% names(df)) !.est_non_applicable(df$region_naiss) else rep(FALSE, nrow(df))
  ok_5ans  <- if ("region_5ans"  %in% names(df)) !.est_non_applicable(df$region_5ans)  else rep(FALSE, nrow(df))
  ok_1an   <- if ("region_1an"   %in% names(df)) !.est_non_applicable(df$region_1an)   else rep(FALSE, nrow(df))

  etr_naiss <- if ("pays_naiss" %in% names(df)) .est_etranger(df$pays_naiss) else rep(FALSE, nrow(df))
  etr_5ans  <- if ("pays_5ans"  %in% names(df)) .est_etranger(df$pays_5ans)  else rep(FALSE, nrow(df))

  age <- if ("age" %in% names(df)) df$age else rep(NA_real_, nrow(df))

  # Migration duree de vie : ne a l'etranger OU dans une autre region
  df$migrant_duree_vie <- case_when(
    etr_naiss ~ 1L,
    ok_naiss & !is.na(reg_act) & reg_naiss != reg_act ~ 1L,
    TRUE ~ 0L    # "Notappl" (ne sur place) ou meme region -> non-migrant
  )

  # Migration recente (5 ans) : non applicable avant 5 ans
  df$migrant_5ans <- case_when(
    !is.na(age) & age < 5 ~ NA_integer_,
    etr_5ans ~ 1L,
    ok_5ans & !is.na(reg_act) & reg_5ans != reg_act ~ 1L,
    TRUE ~ 0L
  )

  # Migration tres recente (1 an) : non applicable avant 1 an
  df$migrant_1an <- case_when(
    !is.na(age) & age < 1 ~ NA_integer_,
    ok_1an & !is.na(reg_act) & reg_1an != reg_act ~ 1L,
    TRUE ~ 0L
  )

  # Type de migration recente (5 ans)
  df$migrant_type <- case_when(
    is.na(df$migrant_5ans) ~ NA_character_,
    df$migrant_5ans == 1 & etr_5ans ~ "Internationale",
    df$migrant_5ans == 1 ~ "Interne",
    TRUE ~ "Non-migrant"
  )

  df
}

# --- 5.5 Orchestrateur du module B ------------------------------------------
derive_module_b <- function(df) {
  message(paste0("\n", strrep("-", 50)))
  message("Derivation du MODULE B (Emploi / Handicap / Migration)...")
  df <- derive_emploi(df)
  df <- derive_handicap(df)
  df <- derive_migration(df)
  message(glue("  → {nrow(df)} individus x {ncol(df)} colonnes apres derivation"))
  df
}

# -----------------------------------------------------------------------------
# build_table_menages() est desormais definie dans cleansurvey/utils_menage.R
# (MODULE C). La version simple qui se trouvait ici — une simple jointure du
# profil du CM — a ete remplacee par une construction plus rigoureuse :
# resolution des CM absents/multiples, exclusion des menages collectifs,
# typologie du menage, taille recalculee et imputation au niveau menage.
# -----------------------------------------------------------------------------
