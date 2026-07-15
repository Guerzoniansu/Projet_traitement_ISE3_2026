# Pipeline RGPH5 Sénégal — Projet ISE3

Pipeline **R clair, reproductible et scalable** qui extrait (depuis `data/`),
traite et stocke deux **tables consolidées** — **individus** et **ménages** —
accompagnées d'un **rapport QAQC**.

Ce dossier est la **version fusionnée et cohérente** du projet :
- le squelette et le module **A** proviennent de `projet_ISE3_T` ;
- le module **B** (Emploi / Handicap / Migration) intègre les dérivations du
  pipeline dédié `PARTIE 1` ;
- le module **C** (Ménage) reprend la logique de `pipeline_menage_rgph5.R`.

## Répartition des modules

| Module | Responsable | Caractéristiques |
|---|---|---|
| **A** | Personne 1 | Démographiques · Géographiques · Éducation |
| **B** | Personne 2 | **Emploi · Handicap · Migration** |
| **C** | — | Ménage (taille, type, profil du chef de ménage) |

## Structure du projet

```
projet_ISE3_final/
├── cleansurvey/
│   ├── config.R                                  # Paramètres globaux (chemins, seuils, année)
│   ├── utils.R                                   # Fonctions génériques (nettoyage paramétrable)
│   ├── utils_modules.R                           # MODULE B : Emploi/Handicap/Migration + ISIC Rev.4
│   ├── utils_menage.R                            # MODULE C : construction de la table ménages
│   ├── run_all.R                                 # Lance tout le pipeline en une commande
│   ├── 1_data_exploration/
│   │   ├── 1_get_initial_dict/1_get_ind_dict.R   # Génère dictionary_ind_init.csv
│   │   └── 2_select_and_label/1_apply_ind_dict.R # Applique dictionary_ind_filled.xlsx
│   ├── 2_clean_and_merge/
│   │   ├── 1_clean_ind.R                         # Nettoyage complet (CLEANING_PARAMS)
│   │   ├── 2_derive_modules.R                    # Dérivations MODULE B
│   │   └── 3_build_tables.R                      # table_individus + table_menages
│   └── 9_qaqc/1_survey_data_qaqc/
│       ├── 1_qaqc_report.R                       # Paramètres + lancement du rapport
│       └── qaqc_report.Rmd                       # Template RMarkdown
└── data/
    ├── dixieme_RGPH_5_indiv_SECTION_B.sav        # Base brute (téléchargée automatiquement)
    ├── aux_file/
    │   ├── dictionary_ind_init.csv               # Généré automatiquement
    │   ├── dictionary_ind_filled.xlsx            # Dictionnaire SOURCE (93 variables gardées)
    │   ├── dictionnaire_table_individus.xlsx     # Dictionnaire de la table individus (119 var.)
    │   └── dictionnaire_table_menages.xlsx       # Dictionnaire de la table ménages (32 var.)
    ├── output/
    │   ├── table_individus.csv                   # Table finale individus
    │   └── table_menages.csv                     # Table finale ménages
    └── output_qaqc/
        ├── qaqc_rgph5_report.html                # Rapport QAQC
        └── qaqc_coherence_menage.csv             # Contrôles de cohérence du module ménage
```

## Accès aux données (Google Drive)

Les bases `.sav` sont **trop volumineuses pour être versionnées** (661 Mo pour le
fichier individus). Elles sont hébergées dans un **dossier Google Drive partagé**
et le pipeline les récupère **automatiquement** : cloner le dépôt et lancer le
pipeline suffit.

📁 [Dossier Drive des bases RGPH5](https://drive.google.com/drive/folders/1lBi1rI7eVDfckwhP-Vd6ADHbD4pcafrv?usp=sharing)

**Fonctionnement** (`resoudre_source_donnees()` dans `utils.R`) :
1. cherche la base dans les chemins locaux (`CHEMINS_DONNEES_CANDIDATS`) ;
2. si absente, la **télécharge une seule fois** depuis le Drive vers `data/` ;
3. les exécutions suivantes réutilisent le fichier local (aucun re-téléchargement).

L'accès est **public par lien** : aucune authentification n'est nécessaire
(`drive_deauth()`). Paramétrable dans `config.R` :

```r
UTILISER_DRIVE   <- TRUE   # FALSE = exiger un fichier local
DRIVE_FOLDER_URL <- "https://drive.google.com/drive/folders/1lBi..."
```

> ⚠️ Le téléchargement nécessite le package **`googledrive`** (chargé à la demande)
> et **~700 Mo d'espace disque libre**, plus ~3 Go pour les fichiers
> intermédiaires du pipeline.

## Ordre d'exécution

### Option 1 — Pipeline complet
```r
source("cleansurvey/run_all.R")
```

### Option 2 — Script par script (développement)
```r
source("cleansurvey/1_data_exploration/1_get_initial_dict/1_get_ind_dict.R")   # 1. dictionnaire initial
source("cleansurvey/1_data_exploration/2_select_and_label/1_apply_ind_dict.R") # 2. renommage + labels
source("cleansurvey/2_clean_and_merge/1_clean_ind.R")                          # 3. nettoyage
source("cleansurvey/2_clean_and_merge/2_derive_modules.R")                     # 4. dérivations module B
source("cleansurvey/2_clean_and_merge/3_build_tables.R")                       # 5. tables consolidées
source("cleansurvey/9_qaqc/1_survey_data_qaqc/1_qaqc_report.R")                # 6. QAQC
```

### Mode mise au point (échantillon rapide)
```bash
RGPH_N_TEST=80000 Rscript cleansurvey/1_data_exploration/2_select_and_label/1_apply_ind_dict.R
```

## Fichiers intermédiaires produits

| Fichier | Produit par | Description |
|---|---|---|
| `data/aux_file/dictionary_ind_init.csv` | `1_get_ind_dict.R` | Dictionnaire brut à remplir |
| `data/rgph5_ind_renamed.csv` | `1_apply_ind_dict.R` | Base renommée selon le dictionnaire |
| `data/rgph5_ind_clean.csv` | `1_clean_ind.R` | Base nettoyée |
| `data/rgph5_ind_derived.csv` | `2_derive_modules.R` | Base + variables dérivées du module B |
| `data/output/table_individus.csv` | `3_build_tables.R` | Table consolidée individus |
| `data/output/table_menages.csv` | `3_build_tables.R` | Table consolidée ménages |
| `data/output_qaqc/qaqc_rgph5_report.html` | `1_qaqc_report.R` | Rapport QAQC |

---

## MODULE B — Emploi / Handicap / Migration

Variables dérivées par `2_derive_modules.R` (fonctions dans `utils_modules.R`) :

**Emploi**
- `statut_activite` : **Occupé / Chômeur / Inactif** (dérivé de `statut_emploi` = B36)
- `isic_rev4_section` / `isic_rev4_libelle` : secteur d'emploi selon la
  **classification ISIC Rev. 4** (28 branches → 21 sections A–U)
- `pop_active_10` / `pop_active_15` : populations de référence (10+ RGPH, 15+ BIT)
- `revenu_emploi` : **non collecté par le RGPH** → place réservée (vide), documentée

**Handicap** (variables dichotomiques, échelle Washington Group 0–3)
- `handi_*_di` = 1 si difficulté **≥ 2** ; `handi_*_sev` = 1 si difficulté = 3
- `handicap_global`, `handicap_severe`, `nb_domaines_handicap`
- `nb_maladies_chroniques`, `a_maladie_chronique` (blocs `mal_*`)

**Migration** (situation de résidence sur une période de référence)
- `migrant_duree_vie`, `migrant_5ans`, `migrant_1an`
- `migrant_type` : Interne / Internationale / Non-migrant

> ⚠️ **Point de traitement clé** : les variables de résidence antérieure valent
> `"Notappl"` quand la personne **n'a pas changé de lieu**. Sans ce traitement,
> le taux de migration durée de vie atteindrait **100 %**.

---

## MODULE C — Ménage

Construit par `build_table_menages()` (`utils_menage.R`) :
- **résolution des incohérences de chef de ménage** : CM absent → l'individu le
  plus âgé est promu ; CM multiples → seul le plus âgé conserve le statut ;
- **exclusion des ménages collectifs** (casernes, internats, daaras…), où la
  notion de CM n'a pas de sens — paramétrable via `GARDER_MENAGES_COLLECTIFS` ;
- **typologie** : Monopersonnel / Nucléaire / Étendu-Complexe / Avec personnes
  sans lien ;
- **taille recalculée** confrontée à la taille déclarée ;
- **profil du CM** (âge, sexe, niveau d'études, situation matrimoniale, statut
  d'emploi, **secteur ISIC Rev. 4**) extrait de sa propre ligne individuelle ;
- **imputation au niveau ménage** (mode par milieu, médiane d'âge par
  milieu × sexe) — et non sur la population entière.

---

## Notes de cohérence

- **Nommage** : le dictionnaire mappe `B36 → statut_emploi` (situation *par
  rapport à* l'occupation) et `B38 → sit_occupation` (situation *dans*
  l'occupation). Pour lever l'ambiguïté, le module B dérive `statut_activite`
  (Occupé/Chômeur/Inactif), désormais utilisé par le QAQC.
- **Poids de sondage** : `strate` et `poids_strate` sont conservés dans
  `table_individus` — ils sont indispensables pour pondérer les estimations
  (le rapport QAQC les exige).
- **Colonnes constantes** : `drop_vars()` supprime automatiquement les colonnes
  sans variance. Sur un sous-échantillon d'une seule région, `region`/`milieu`
  peuvent donc disparaître ; le module C s'y adapte.
- **Adaptation à un autre recensement** : modifier `config.R` (chemins,
  paramètres), `dictionary_ind_filled.xlsx` (mapping des variables) et
  `CLEANING_PARAMS` (`1_clean_ind.R`). La logique (`utils*.R`) reste inchangée.
