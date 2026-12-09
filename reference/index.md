# Package index

## Fichiers bruts

Inventaire d’une arborescence, métadonnées des dossiers, images en
double.

- [`inventory_files()`](https://pyranhia.github.io/seal/reference/inventory_files.md)
  : List the files of a folder
- [`check_metadata()`](https://pyranhia.github.io/seal/reference/check_metadata.md)
  : List the folders that miss a required metadata
- [`find_duplicate_images()`](https://pyranhia.github.io/seal/reference/find_duplicate_images.md)
  : Find the images present more than once

## Lecture et contrôle des exports VIAME

- [`read_viame_csv()`](https://pyranhia.github.io/seal/reference/read_viame_csv.md)
  : Read a VIAME CSV export
- [`read_labels()`](https://pyranhia.github.io/seal/reference/read_labels.md)
  : Read a VIAME labels.txt
- [`validate_viame()`](https://pyranhia.github.io/seal/reference/validate_viame.md)
  : Validate a VIAME export
- [`stop_on_errors()`](https://pyranhia.github.io/seal/reference/stop_on_errors.md)
  : Stop when a VIAME export has errors

## Métadonnées des vidéos

- [`join_metadata()`](https://pyranhia.github.io/seal/reference/join_metadata.md)
  : Add the metadata of each video to its detections

## Clusters de tracks et fuite

- [`build_clusters()`](https://pyranhia.github.io/seal/reference/build_clusters.md)
  : Group tracks that share a frame into clusters
- [`measure_leakage()`](https://pyranhia.github.io/seal/reference/measure_leakage.md)
  : Measure leakage between train and test, unit by unit

## Split et vérification

- [`make_split()`](https://pyranhia.github.io/seal/reference/make_split.md)
  : Split the detections into train, validation and test, by unit
- [`check_leakage()`](https://pyranhia.github.io/seal/reference/check_leakage.md)
  : Check that no unit sits on several sides of a split

## Préparation de l’entraînement

Troncature du train, listes pour viame train, empreinte du jeu.

- [`truncate_train()`](https://pyranhia.github.io/seal/reference/truncate_train.md)
  : Cap the train images of the too common species
- [`write_viame_lists()`](https://pyranhia.github.io/seal/reference/write_viame_lists.md)
  : Write the image lists of a split for viame train
- [`dataset_fingerprint()`](https://pyranhia.github.io/seal/reference/dataset_fingerprint.md)
  : Fingerprint a folder of training files

## Suivi dans MLflow

- [`log_viame_run()`](https://pyranhia.github.io/seal/reference/log_viame_run.md)
  : Record a VIAME training in MLflow
