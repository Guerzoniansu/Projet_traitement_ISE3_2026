# =============================================================================
# config.R — Parametres globaux du pipeline RGPH5
# -----------------------------------------------------------------------------
# SEUL fichier a modifier pour changer d'environnement ou de recensement.
# =============================================================================

# --- Chemins ----------------------------------------------------------------
MAIN_DATA_PATH    <- "data"
AUX_FILE_PATH     <- "data/aux_file"
OUTPUT_PATH       <- "data/output"
OUTPUT_QAQC_PATH  <- "data/output_qaqc"

# Fichier source brut. Plus aucun chemin en dur ailleurs.
RAW_DATA_FILE <- "dixieme_RGPH_5_indiv_SECTION_B.sav"

# --- Localisation de la base -------------------------------------------------
# La fonction resoudre_source_donnees() (utils.R) cherche le fichier dans cet
# ordre : 1) chemins locaux ci-dessous  2) telechargement depuis Google Drive.
# Le telechargement n'a lieu QU'UNE FOIS : ensuite le fichier local est reutilise.
CHEMINS_DONNEES_CANDIDATS <- c(
  file.path(MAIN_DATA_PATH, RAW_DATA_FILE),
  file.path("..", "dixieme_rgph5", "dixieme_RGPH_5", RAW_DATA_FILE)
)

# Dossier Google Drive public contenant les bases (partage par lien).
# Le pipeline devient ainsi auto-suffisant : cloner le depot + lancer suffit.
UTILISER_DRIVE   <- TRUE
DRIVE_FOLDER_URL <- "https://drive.google.com/drive/folders/1lBi1rI7eVDfckwhP-Vd6ADHbD4pcafrv"

# Mode mise au point : nombre de lignes a lire (0 = jeu complet).
#   Rscript ...            -> jeu complet
#   RGPH_N_TEST=80000 ...  -> echantillon rapide
N_TEST <- as.integer(Sys.getenv("RGPH_N_TEST", "0"))

# --- Parametres du recensement ----------------------------------------------
ANNEE_RECENSEMENT <- 2023

# =============================================================================
# MODULE B — Emploi / Handicap / Migration
# =============================================================================

# Ages de reference de la population active
AGE_REF_EMPLOI     <- 10   # module economique pose des 10 ans (RGPH5 Senegal)
AGE_REF_EMPLOI_BIT <- 15   # standard international BIT (indicateur complementaire)

# Handicap — seuils de l'echelle Washington Group (0 a 3)
HANDICAP_SEUIL        <- 2  # "beaucoup de difficultes" ou "pas du tout capable"
HANDICAP_SEUIL_SEVERE <- 3  # "pas du tout capable"

# Migration — libelles signifiant "meme lieu / non applicable / inconnu".
# Indispensable : les residences anterieures valent "Notappl" quand la personne
# n'a PAS change de lieu. Sans ce traitement, tout le monde serait migrant.
LABELS_NON_APPLICABLE <- c("", "NOTAPPL", "NOT APPL", "NON APPLICABLE",
                           "NSP", "NE SAIT PAS")
PAYS_REFERENCE        <- "SENEGAL"   # pays du recensement (migration interne)

# =============================================================================
# MODULE C — Menage
# =============================================================================

# La notion de chef de menage n'a pas de sens dans les menages collectifs
# (casernes, internats, daaras...). FALSE = on les ecarte de la table menages.
GARDER_MENAGES_COLLECTIFS <- FALSE
