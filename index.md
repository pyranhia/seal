# seal

[![R-CMD-check](https://github.com/pyranhia/seal/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/pyranhia/seal/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/pyranhia/seal/graph/badge.svg)](https://app.codecov.io/gh/pyranhia/seal)

Package R pour préparer les exports VIAME, construire des splits sans
fuite et suivre les entraînements dans MLflow.

## Installation

Le package demande R 4.5.0 ou plus récent. Il s’installe depuis GitHub,
au choix :

``` r

# avec pak
pak::pak("pyranhia/seal")

# dans un projet renv
renv::install("pyranhia/seal")

# avec devtools
devtools::install_github("pyranhia/seal")
```

[`log_viame_run()`](https://pyranhia.github.io/seal/reference/log_viame_run.md)
demande en plus un serveur MLflow, dont l’adresse est lue dans la
variable d’environnement `MLFLOW_TRACKING_URI`.

## Carte du package

![Carte du package : les étapes du fil rouge, leurs fonctions, et ce
dont chaque fonction dépend (VIAME, MLflow ou R
pur).](reference/figures/carte_seal.png)

Carte du package : les étapes du fil rouge, leurs fonctions, et ce dont
chaque fonction dépend (VIAME, MLflow ou R pur).

### Le fil rouge

    export VIAME (CSV)
      → lecture, contrôle ............ read_viame_csv(), read_labels(), validate_viame(), stop_on_errors()
      → métadonnées des vidéos ....... join_metadata()
      → clusters de tracks, fuite .... build_clusters(), measure_leakage()
      → split, vérification .......... make_split(), check_leakage()
      → listes pour viame train ...... write_viame_lists()
      → empreinte du jeu ............. dataset_fingerprint()
      → entraînement VIAME (hors R)
      → suivi dans MLflow ............ log_viame_run()

En amont, pour les fichiers bruts :
[`inventory_files()`](https://pyranhia.github.io/seal/reference/inventory_files.md),
[`check_metadata()`](https://pyranhia.github.io/seal/reference/check_metadata.md),
[`find_duplicate_images()`](https://pyranhia.github.io/seal/reference/find_duplicate_images.md).

### Fonctions exposées

| Fonction | Rôle | Dépend de VIAME |
|----|----|----|
| [`inventory_files()`](https://pyranhia.github.io/seal/reference/inventory_files.md) | Liste les fichiers d’une arborescence (chemin, nom, extension, taille) sans les ouvrir | Non |
| [`check_metadata()`](https://pyranhia.github.io/seal/reference/check_metadata.md) | Renvoie les dossiers qui n’ont pas une métadonnée indispensable, une ligne par métadonnée manquante | Non |
| [`find_duplicate_images()`](https://pyranhia.github.io/seal/reference/find_duplicate_images.md) | Renvoie les images présentes plusieurs fois (même contenu, quels que soient le nom et le dossier), avec leur empreinte MD5 | Non |
| [`read_viame_csv()`](https://pyranhia.github.io/seal/reference/read_viame_csv.md) | Lit un CSV VIAME (lignes `#` optionnelles, nombre variable de paires espèce/score) : détections, paires, lignes rejetées, résumé | **Oui** : format CSV |
| [`read_labels()`](https://pyranhia.github.io/seal/reference/read_labels.md) | Lit un fichier `labels.txt` | **Oui** : format `labels.txt` |
| [`validate_viame()`](https://pyranhia.github.io/seal/reference/validate_viame.md) | Rapport des anomalies : `report` (une ligne par règle) et `details` (une ligne par élément fautif) | **Oui** : format CSV |
| [`stop_on_errors()`](https://pyranhia.github.io/seal/reference/stop_on_errors.md) | S’arrête si le rapport contient une erreur, et nomme chaque règle | Non |
| [`join_metadata()`](https://pyranhia.github.io/seal/reference/join_metadata.md) | Ajoute aux détections les métadonnées de leur vidéo. S’arrête si une vidéo n’en a pas ou en a plusieurs | Non |
| [`build_clusters()`](https://pyranhia.github.io/seal/reference/build_clusters.md) | Regroupe les tracks qui partagent au moins une image | Non |
| [`measure_leakage()`](https://pyranhia.github.io/seal/reference/measure_leakage.md) | Mesure la fuite d’un split aléatoire selon l’unité : images, tracks et vidéos partagées | Non |
| [`make_split()`](https://pyranhia.github.io/seal/reference/make_split.md) | Split train, validation, test par `split_unit` (six méthodes), stratifié par espèce dominante, avec listes imposées | Non |
| [`check_leakage()`](https://pyranhia.github.io/seal/reference/check_leakage.md) | Vérifie qu’aucune unité n’est dans deux jeux, et donne la composition par espèce de chaque jeu | Non |
| [`truncate_train()`](https://pyranhia.github.io/seal/reference/truncate_train.md) | Plafonne le nombre d’images du train des espèces trop courantes : par image, une image retirable si toutes ses espèces dépassent le plafond, une image sur k gardée dans chaque vidéo et pour chaque combinaison d’espèces | Non |
| [`write_viame_lists()`](https://pyranhia.github.io/seal/reference/write_viame_lists.md) | Écrit les listes d’images et de vérités pour `viame train` (`--validation-list`, `--test-list`) | **Oui** : options de `viame train`, version récente |
| [`dataset_fingerprint()`](https://pyranhia.github.io/seal/reference/dataset_fingerprint.md) | Calcule une empreinte MD5 pour tous les fichiers d’un dossier. Dans les listes de [`write_viame_lists()`](https://pyranhia.github.io/seal/reference/write_viame_lists.md), seuls le dossier et le nom de chaque chemin comptent : même empreinte sur toutes les machines | Non |
| [`log_viame_run()`](https://pyranhia.github.io/seal/reference/log_viame_run.md) | Enregistre a posteriori un entraînement dans MLflow. Lit les métriques de `metrics.json` au lieu de les faire recopier. Si un run terminé du même nom existe déjà dans l’expérience, n’en crée pas un second, renvoie son identifiant et dit comment le réenregistrer | **Oui**, mais ne casse jamais (voir plus bas) |

### Plomberie interne

- **Lecture du CSV** :
  [`read_viame_csv()`](https://pyranhia.github.io/seal/reference/read_viame_csv.md)
  enchaîne de petites fonctions internes, une par étape
  (`count_fields()`, `split_pairs()`, `build_detections()`…). Les
  contrôles de lecture (`check_field_count()`, `check_non_numeric()`,
  `check_image_id()`) alimentent `problems`.
- **Règles de
  [`validate_viame()`](https://pyranhia.github.io/seal/reference/validate_viame.md)** :
  une fonction interne `check_<rule>()` par règle, qui finit par
  `flag_rows()`. Le niveau de chaque règle n’est écrit qu’à un endroit,
  dans la table `viame_rules`. Ajouter une règle, c’est une fonction
  `check_<rule>()` et une ligne dans `viame_rules`.
- **Tirage de
  [`make_split()`](https://pyranhia.github.io/seal/reference/make_split.md)** :
  `unit_stratum()` (espèce dominante d’une unité), `draw_sides()`
  (tirage par strate), `cutoff_sides()` (coupure temporelle).
- **Lectures de
  [`log_viame_run()`](https://pyranhia.github.io/seal/reference/log_viame_run.md)** :
  `read_train_info()` lit `train_info.json` (netharn),
  `read_model_card()` lit les lignes Detector et Training config de
  `MODEL_CARD.md` (versions récentes ; pas Seed weights, parfois faux),
  `read_metrics()` lit les nombres de
  `model_evaluation/validation/metrics.json` et
  `model_evaluation/test/metrics.json` (métriques `validation_*` et
  `test_*`, fichiers joints en artefacts), et `clean_paths()` retire les
  chemins absolus des fichiers texte. Si une lecture échoue ou ne trouve
  rien, un avertissement est émis et le run est quand même enregistré.
  `detector` et `config` sont facultatifs : donnés, ils sont comparés à
  `MODEL_CARD.md`, avec un avertissement en cas de désaccord. Une
  métrique donnée dans `metrics` qui contredit `metrics.json` donne un
  avertissement, et la valeur du fichier est enregistrée.
- **`R/globals.R`** : déclare les noms de colonnes utilisés dans dplyr
  ([`globalVariables()`](https://rdrr.io/r/utils/globalVariables.html)).

### Ce qui dépend de VIAME

C’est ici qu’il faut regarder quand VIAME change de version.

1.  **Le format CSV**
    ([`read_viame_csv()`](https://pyranhia.github.io/seal/reference/read_viame_csv.md),
    [`validate_viame()`](https://pyranhia.github.io/seal/reference/validate_viame.md)).
    C’est le format le plus stable : c’est aussi celui des annotations
    en entrée de l’entraînement.
2.  **`labels.txt`**
    ([`read_labels()`](https://pyranhia.github.io/seal/reference/read_labels.md)).
3.  **Les listes de `viame train`**
    ([`write_viame_lists()`](https://pyranhia.github.io/seal/reference/write_viame_lists.md)).
    C’est le point le plus fragile. Les options `--validation-list` et
    `--test-list` n’existent pas dans les binaires 0.22.x. Elles
    marchent avec la 0.23.5 installée par pip. Format écrit : une ligne
    par image, chemins absolus, et une liste de CSV appariée ligne à
    ligne. En train, le CSV d’origine : à l’entraînement, VIAME
    rapproche les images du CSV par leur nom de fichier. En validation
    et en test, un CSV par image (ses seules lignes, numéro de frame
    à 0) dans `truth_validation/` et `truth_test/` : l’évaluation finale
    apparie par position dans la ligne, une image seule étant la
    frame 0. Si VIAME tourne sur une autre machine (tour Windows,
    cluster Linux) où le NAS est monté ailleurs, `path_from` et
    `path_to` remplacent le début des chemins écrits ; le séparateur
    suit celui de `path_to` (`\` s’il en contient un). Testé au mini
    essai YOLO (30/11/2026). Image vide testée en train, en validation
    et en test (30/11/2026) ; images vides et vidéos sans détection
    prises en charge (07/12/2026).
4.  **Les sorties d’entraînement** (lectures de
    [`log_viame_run()`](https://pyranhia.github.io/seal/reference/log_viame_run.md) :
    `MODEL_CARD.md`, `train_info.json`, `metrics.json`). Si le format
    change, rien ne casse : le socle est enregistré (split, arguments,
    empreinte MD5 du modèle, fichiers texte en artefacts), avec un
    avertissement. La version de VIAME n’apparaît dans aucune sortie :
    elle se passe toujours en argument.

Tout le reste (inventaire, métadonnées, clusters, split, fuite,
empreinte) est du R pur. Ces fonctions ne dépendent pas de VIAME.

### Quand VIAME change de version

1.  Lancer un entraînement court avec la nouvelle version.
2.  Lancer `devtools::test()`. Un test qui échoue montre la fonction à
    corriger.
3.  Lancer
    [`log_viame_run()`](https://pyranhia.github.io/seal/reference/log_viame_run.md)
    sur la nouvelle sortie. Un avertissement sur les lectures veut dire
    que le format des sorties a changé. Le run est enregistré quand
    même.
4.  Si `viame train` refuse les listes, regarder
    [`write_viame_lists()`](https://pyranhia.github.io/seal/reference/write_viame_lists.md)
    et l’aide de `viame train`.

### Ce qui n’est pas dans le package

Ces étapes s’écrivent en dplyr dans les scripts : le comptage des
groupes par niveau, les filtres par site ou par espèce, le suivi des
détections validées. La troncature du train s’écrit à la main au bloc 2
du jour 2, puis se fait avec
[`truncate_train()`](https://pyranhia.github.io/seal/reference/truncate_train.md).

### Données de test

- `inst/extdata/synthetic/` : jeu synthétique propre, un CSV par vidéo,
  avec `metadata.csv` et `labels.txt`.
- `inst/extdata/dive_like/` : arborescence d’exports inventée (dossiers
  par station, par espèce et par classe, images vides, images en
  double), sans aucune donnée réelle.
- `data-raw/` : les générateurs de ces deux jeux.
- `tests/testthat/fixtures/` : faux `train_info.json` et
  `MODEL_CARD.md`.
