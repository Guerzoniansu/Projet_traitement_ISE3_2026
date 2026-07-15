# =============================================================================
# run_all.R — Lance le pipeline RGPH5 en une commande
# -----------------------------------------------------------------------------
# Usage :
#   - RStudio : ouvrir projet_ISE3_final.Rproj puis source("cleansurvey/run_all.R")
#   - Terminal: Rscript cleansurvey/run_all.R   (depuis la racine du projet)
# =============================================================================

pacman::p_load(stringr)

# --- 1. Localisation de la racine du projet ---------------------------------
# On ne se fie PAS a here() : dans RStudio, here() s'ancre sur la racine du
# PROJET OUVERT, qui n'est pas forcement ce dossier — d'ou l'erreur
# "length(scripts) > 0 n'est pas TRUE" (aucun script trouve).
# On cherche donc cleansurvey/config.R en remontant depuis le dossier courant.
trouver_racine <- function(depart = getwd()) {
  d <- normalizePath(depart, winslash = "/", mustWork = FALSE)
  for (i in 1:6) {
    if (file.exists(file.path(d, "cleansurvey", "config.R"))) return(d)
    parent <- dirname(d)
    if (identical(parent, d)) break
    d <- parent
  }
  NULL
}

racine <- trouver_racine()
if (is.null(racine)) {
  stop("Racine du projet introuvable.\n",
       "  -> Ouvrez 'projet_ISE3_final.Rproj' dans RStudio, ou\n",
       "  -> placez-vous dans le dossier : setwd('.../projet_ISE3_final')")
}
setwd(racine)   # les scripts utilisent des chemins relatifs (source("cleansurvey/..."))
message("Racine du projet : ", racine)

# --- 2. Dossiers a executer, dans l'ordre ------------------------------------
folders <- file.path("cleansurvey", c(
  "1_data_exploration/1_get_initial_dict",
  "1_data_exploration/2_select_and_label",
  "2_clean_and_merge",          # 1_clean_ind -> 2_derive_modules -> 3_build_tables
  "9_qaqc/1_survey_data_qaqc"
))

manquants <- folders[!dir.exists(folders)]
if (length(manquants) > 0) {
  stop("Dossier(s) introuvable(s) :\n  ", paste(manquants, collapse = "\n  "))
}

# list.files conserve l'ordre des dossiers fournis et trie les scripts
# alphabetiquement dans chacun : l'ordre d'execution est donc correct.
scripts <- list.files(folders, pattern = "\\.R$", full.names = TRUE, recursive = FALSE)

if (length(scripts) == 0) {
  stop("Aucun script .R trouve dans :\n  ", paste(folders, collapse = "\n  "))
}

# --- 3. Execution ------------------------------------------------------------
# R.home() plutot que "Rscript" : l'executable n'est pas toujours dans le PATH.
rscript <- file.path(R.home("bin"),
                     if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")

message(paste0("Pipeline RGPH5 — ", length(scripts), " scripts a executer\n"))

for (s in scripts) {
  message("▶ ", basename(s))
  code <- system2(rscript, c("--vanilla", shQuote(s)))
  # On s'arrete au premier echec : poursuivre sur une etape ratee produirait
  # des tables incoherentes, ou ferait echouer la suivante sans raison claire.
  if (!identical(as.integer(code), 0L)) {
    stop("Echec du script : ", s, " (code de sortie ", code, ")")
  }
}

message("✅ Pipeline termine.")
