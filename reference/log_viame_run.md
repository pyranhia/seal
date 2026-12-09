# Record a VIAME training in MLflow

Records a finished VIAME training as one MLflow run, with the
fingerprint of the folder given to VIAME (see
[`dataset_fingerprint()`](https://pyranhia.github.io/seal/reference/dataset_fingerprint.md)).
The server address is read from the `MLFLOW_TRACKING_URI` environment
variable.

## Usage

``` r
log_viame_run(
  name,
  output_dir,
  fingerprint,
  experiment,
  split,
  split_unit,
  seed,
  detector = NULL,
  viame_version,
  config = NULL,
  note = NULL,
  params = list(),
  metrics = list(),
  tags = list()
)
```

## Arguments

- name:

  Name of the run, shown in the MLflow interface.

- output_dir:

  Output folder of the VIAME training. Its .md, .json, .yaml and .pipe
  files (at the root, not in subfolders) are recorded as artifacts, with
  absolute paths replaced by `<path>/` (the files themselves do not
  change). The MD5 fingerprint of each model file at the root (.zip,
  .pth, .ckpt, .pt) is recorded as the tag `md5_<file name>`; the model
  itself is not sent to MLflow.

- fingerprint:

  Fingerprint of the training files, as returned by
  [`dataset_fingerprint()`](https://pyranhia.github.io/seal/reference/dataset_fingerprint.md).
  Recorded as the tag `dataset_fingerprint`.

- experiment:

  Name of the MLflow experiment (created if it does not exist).

- split:

  The split, as returned by
  [`make_split()`](https://pyranhia.github.io/seal/reference/make_split.md)
  (with a `side` column), as given to VIAME: after the truncation of the
  train, if any. The number of detections (rows with a species: a row
  with `species` set to `NA` is a video without detection) and of units
  on each side are recorded as the parameters `n_detections_<side>` and
  `n_units_<side>`, 0 for a side with no detection.

- split_unit:

  Unit of the split, as given to
  [`make_split()`](https://pyranhia.github.io/seal/reference/make_split.md).
  Nested (`c("vessel", "station")`), it is recorded as
  `"vessel/station"`, and the units counted are those of the finest
  level (the last one).

- seed:

  Seed given to
  [`make_split()`](https://pyranhia.github.io/seal/reference/make_split.md).

- detector:

  Optional name of the detector used in VIAME, for example `"mit_yolo"`.
  The row Detector of `MODEL_CARD.md` is recorded anyway
  (`card_detector`). When both exist, a warning is given if `detector`
  is not part of that row (`"mit_yolo"` is part of
  `"ocv_windowed (mit_yolo)"`).

- viame_version:

  Version of VIAME used. It is in no output of `viame train`, so it is
  always given here.

- config:

  Optional name of the VIAME training configuration file, for example
  `"train_detector_mit_yolo_v9_s_640.conf"`. The row Training config of
  `MODEL_CARD.md` is recorded anyway (`card_training_config`). When both
  exist, a warning is given if they differ.

- note:

  Optional text, shown as the description of the run in MLflow (tag
  `mlflow.note.content`). Without a note, no tag is recorded.

- params:

  Named list of other parameters, for example `list(epochs = 50)`.
  MLflow stores them as text. `NULL` parameters are not recorded.

- metrics:

  Named list of other results (numbers), for example
  `list(map50 = 0.62)`. The metrics of `metrics.json` are read, not
  given here: a metric given here with another value than the file gives
  a warning, and the value of the file is recorded.

- tags:

  Named list of free tags (text), for example
  `list(annotator = "Camille")`.

## Value

The identifier of the run, invisibly. If a finished run with the same
`name` already exists in `experiment`, no new run is recorded: a message
names it, and its identifier is returned. A failed or deleted run of
that name does not count. To record a corrected run, give another
`name`, or delete the old run first (in the MLflow interface, or with
[`mlflow::mlflow_delete_run()`](https://rdrr.io/pkg/mlflow/man/mlflow_delete_run.html)).

## Details

Two files of `output_dir` are also read when they exist, to record what
VIAME says about the training:

- `MODEL_CARD.md` (recent VIAME versions): its rows Detector and
  Training config become the parameters `card_detector` and
  `card_training_config`. The row Seed weights is not read: it can say
  "none" for a training that started from pretrained weights.

- `train_info.json` (netharn, inside a .zip at the root): each entry of
  `hyper` becomes the parameter `netharn_<entry>` (its class name) and
  `netharn_<entry>.<setting>` (each simple setting), and `train_hashid`
  becomes a tag.

These readings never replace the arguments, and never stop the
recording: a file that cannot be read gives a warning, and so does an
`output_dir` where neither file is found.

The results of the final evaluation are read in
`model_evaluation/validation/metrics.json` and
`model_evaluation/test/metrics.json` (written by VIAME for each side
given to `viame train`): each number at the top of a file becomes the
metric `<side>_<metric>` (`test_ap50`, `test_f1_score`), and the files
are recorded as artifacts. Precision, recall and F1 are computed by
VIAME at confidence threshold 0, on all detections. Without either file,
the run is recorded with a warning.
