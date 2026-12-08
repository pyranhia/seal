# =============================================================================
# Tests of log_viame_run(): record a finished VIAME training in MLflow
# =============================================================================
# Some of these tests need a running MLflow server, whose address is in the
# MLFLOW_TRACKING_URI variable (for example "http://localhost:5001"). Without
# it, skip_if_no_mlflow() (in helper-setup.R) skips them.
#
# Each test writes a real run in the experiment "seal-tests", then deletes it
# at the end of the test (withr::defer()). A deleted run is hidden from the
# interface, but kept in the server's database until it is purged.

# fake_run(): calls log_viame_run() with the values of a fake training, so
# that each test only writes what it checks. Any argument given here replaces
# the default (fake_run(seed = 42)).
fake_run <- function(...) {
  # A minimal split, as returned by make_split(): one station per side.
  split <- tibble::tribble(
    ~video        , ~station , ~species , ~side   ,
    "B01_S01_V01" , "S01"    , "merlu"  , "train" ,
    "B01_S01_V01" , "S01"    , "merlu"  , "train" ,
    "B01_S02_V01" , "S02"    , "bar"    , "test"
  )
  # A fake netharn output folder (trained_detector.zip with train_info.json,
  # see helper-setup.R), deleted when fake_run() ends (the run is already
  # recorded by then). Not an empty folder: log_viame_run() would warn that
  # it read nothing, in every test. With model_evaluation/test/metrics.json
  # (add_metrics(), see helper-setup.R), for the same reason.
  output_dir <- make_netharn_output() |> add_metrics()

  # The default arguments, then the ones given in the call, each replaced
  # whole by its name. Not modifyList(): it sees a table as a list of
  # columns, and would mix the default split with the one of the call.
  # do.call() calls log_viame_run() with the elements of the list as
  # arguments.
  args <- list(
    name = "yolo_station_seed1",
    output_dir = output_dir,
    fingerprint = "3f2a9c",
    experiment = "seal-tests",
    split = split,
    split_unit = "station",
    seed = 1,
    detector = "yolov9",
    viame_version = "1.0.0",
    config = "train_yolov9.conf"
  )
  dots <- list(...)
  args[names(dots)] <- dots
  do.call(log_viame_run, args)
}

test_that("clean_paths() cleans output paths as expected", {
  # Lines like those of a MODEL_CARD.md or a detector.pipe. Absolute paths
  # (between backticks) keep their last part only:
  # - Linux, Windows on C:, Windows with a space in a folder name, Windows on
  #   another drive (D:);
  # - a line with an absolute path and a relative one: only the first changes,
  #   the path stops at its closing backtick.
  # Lines that must not change:
  # - a relative path that starts with a capital C (not a Windows drive);
  # - a path outside backticks ($ENV{} is replaced on each computer);
  # - a relative path between backticks.
  lines <- c(
    "- `/home/fake_user/data/B01_S01` (12 frames)",
    "- `C:\\Users\\fake_user\\data\\B01_S02` (5 frames)",
    "- `C:\\Users\\fake user\\data\\B01_S03` (6 frames)",
    "- `D:\\data\\B01_S04`",
    "- `Cameras/B01_S01`",
    "- `/home/fake_user/data/B01_S01` in `splits/train_frames.txt`",
    "include $ENV{VIAME_INSTALL}/configs/pipelines/common.pipe",
    "`splits/train_frames.txt`"
  )

  expect_identical(
    clean_paths(lines),
    c(
      "- `<path>/B01_S01` (12 frames)",
      "- `<path>/B01_S02` (5 frames)",
      "- `<path>/B01_S03` (6 frames)",
      "- `<path>/B01_S04`",
      "- `Cameras/B01_S01`",
      "- `<path>/B01_S01` in `splits/train_frames.txt`",
      "include $ENV{VIAME_INSTALL}/configs/pipelines/common.pipe",
      "`splits/train_frames.txt`"
    )
  )
})

test_that("read_train_info() reads train_info.json in output_dir and returns its content", {
  # Fake output_dir: trained_detector.zip, with train_info.json
  # (fixtures/train_info.json) in an inner folder named differently
  output_dir <- make_netharn_output()
  # Read from output_dir: a list with params and tags
  info <- read_train_info(output_dir)

  # The class name of each hyper entry becomes a parameter named
  # netharn_<entry> (the prefix keeps it apart from the parameters of the user)
  expect_identical(info$params$netharn_optimizer, "SGD")

  # Each simple setting of an entry becomes netharn_<entry>.<setting>, with its value
  # as jsonlite reads it (a number here): "lr": 0.001 in optimizer
  expect_identical(info$params[["netharn_optimizer.lr"]], 0.001)

  # train_hashid goes to the tags
  expect_identical(info$tags$train_hashid, "fakehash0001")

  # An entry that is null in hyper ("criterion": null) gives no parameter
  expect_false("netharn_criterion" %in% names(info$params))

  # No path reaches the parameters: all fake paths of the file contain
  # "fake_user" (workdir, *_dpath, argv), and none must be kept
  expect_false(any(stringr::str_detect(unlist(info$params), "fake_user")))
})

test_that("read_model_card() reads the model details of MODEL_CARD.md", {
  # Fake output_dir: only fixtures/MODEL_CARD.md (the form of a recent VIAME
  # version, values invented)
  output_dir <- withr::local_tempdir()
  file.copy(test_path("fixtures", "MODEL_CARD.md"), output_dir)

  card <- read_model_card(output_dir)

  # Two rows of the "Model details" table, as parameters named card_*
  # (they never replace the arguments given by the user). Backticks around
  # the config file name are removed. The row "Seed weights" of the file
  # gives no parameter: it can say "none" for a training that started from
  # pretrained weights (rehearsal of 07/12/2026).
  expect_identical(
    card$params,
    list(
      card_detector = "ocv_windowed (rf_detr)",
      card_training_config = "train_detector_rf_detr_n_384.conf"
    )
  )
})

test_that("read_model_card() gives NULL without MODEL_CARD.md", {
  # An output folder of an old VIAME version: no MODEL_CARD.md
  output_dir <- withr::local_tempdir()

  expect_null(read_model_card(output_dir))
})

test_that("read_metrics() reads the flat metrics of model_evaluation/<side>/metrics.json", {
  # Fake output_dir: fixtures/metrics.json for the validation and the test,
  # as viame train writes them when it gets a validation and a test list.
  output_dir <- withr::local_tempdir()
  add_metrics(output_dir, "validation")
  add_metrics(output_dir, "test")
  # The second metrics.json of netharn (internal evaluation, another form),
  # with Infinity, which jsonlite refuses: it must never be read.
  dir.create(file.path(output_dir, "model_evaluation", "metrics"))
  writeLines(
    '{"ap": Infinity}',
    file.path(output_dir, "model_evaluation", "metrics", "metrics.json")
  )

  evaluation <- read_metrics(output_dir)

  # The numbers at the top of each file, named <side>_<metric>, validation
  # first. config and per_class (objects, not numbers) are left out.
  expect_identical(
    evaluation$metrics,
    list(
      validation_ap50 = 0.42,
      validation_ap50_95 = 0.21,
      validation_f1_score = 0.011,
      validation_false_positives = 3687,
      validation_recall = 0.75,
      test_ap50 = 0.42,
      test_ap50_95 = 0.21,
      test_f1_score = 0.011,
      test_false_positives = 3687,
      test_recall = 0.75
    )
  )
  # The files read, relative to output_dir: they go to the run as artifacts.
  expect_identical(
    evaluation$files,
    c(
      "model_evaluation/validation/metrics.json",
      "model_evaluation/test/metrics.json"
    )
  )
})

test_that("read_metrics() reads the side that exists, and gives NULL without any", {
  # Only a test list given to viame train: only the test is read.
  output_dir <- withr::local_tempdir()
  add_metrics(output_dir, "test")
  evaluation <- read_metrics(output_dir)
  expect_identical(evaluation$files, "model_evaluation/test/metrics.json")
  expect_false(any(stringr::str_detect(
    names(evaluation$metrics),
    "^validation_"
  )))

  # No model_evaluation folder (zip not unpacked, or no test or validation
  # list): nothing to read.
  expect_null(read_metrics(withr::local_tempdir()))
})


test_that("log_viame_run() records the name, the fingerprint and the training choices", {
  skip_if_no_mlflow()

  # A fake training with the defaults of fake_run(): split by station,
  # seed 1, yolov9, VIAME 1.0.0.
  run_id <- fake_run()
  # The run is deleted when the test ends, even if an expectation fails.
  withr::defer(mlflow::mlflow_delete_run(run_id))

  # The run as the server stored it: a one-row table. Its parameters and tags
  # are in list columns; [[1]] gives a table with columns key and value.
  run <- mlflow::mlflow_get_run(run_id)
  params <- run$params[[1]]
  tags <- run$tags[[1]]

  # The name shown in the interface, the fingerprint as a tag, and a run that
  # was closed properly (not left open, not marked as failed).
  expect_identical(run$run_name, "yolo_station_seed1")
  expect_identical(tags$value[tags$key == "dataset_fingerprint"], "3f2a9c")
  expect_identical(run$status, "FINISHED")

  # The choices of the script, as parameters: MLflow shows them as columns,
  # to filter and compare runs. Stored as text: the seed 1 comes back as "1".
  expect_identical(params$value[params$key == "split_unit"], "station")
  expect_identical(params$value[params$key == "seed"], "1")
  expect_identical(params$value[params$key == "detector"], "yolov9")
  expect_identical(params$value[params$key == "viame_version"], "1.0.0")
  expect_identical(params$value[params$key == "config"], "train_yolov9.conf")
})

test_that("log_viame_run() records parameters, metrics and tags", {
  skip_if_no_mlflow()

  # A fake training with what a participant would add: two free parameters
  # (a number and a text), one result of the training, one free tag.
  run_id <- fake_run(
    params = list(epochs = 50, augmentation = "flip"),
    metrics = list(map50 = 0.62),
    tags = list(annotator = "camille")
  )
  withr::defer(mlflow::mlflow_delete_run(run_id))

  # params, metrics and tags are list columns of the one-row table: [[1]]
  # gives a table with columns key and value. The order of the rows is not
  # documented, so each value is looked up by its key.
  run <- mlflow::mlflow_get_run(run_id)
  params <- run$params[[1]]
  metrics <- run$metrics[[1]]
  tags <- run$tags[[1]]

  # MLflow stores parameters as text: 50 comes back as "50".
  expect_identical(params$value[params$key == "epochs"], "50")
  expect_identical(params$value[params$key == "augmentation"], "flip")
  # Metrics stay numbers.
  expect_identical(metrics$value[metrics$key == "map50"], 0.62)
  expect_identical(tags$value[tags$key == "annotator"], "camille")
})

test_that("log_viame_run() records the note as the description of the run", {
  skip_if_no_mlflow()

  # A run with a note, and a run without (note = NULL, the default). Two
  # names: with the same one, the second call would give back the first run.
  run_with <- fake_run(note = "First try, train truncated to 200 images")
  withr::defer(mlflow::mlflow_delete_run(run_with))
  run_without <- fake_run(name = "yolo_station_seed1_no_note")
  withr::defer(mlflow::mlflow_delete_run(run_without))

  tags_with <- mlflow::mlflow_get_run(run_with)$tags[[1]]
  tags_without <- mlflow::mlflow_get_run(run_without)$tags[[1]]

  # The interface of MLflow shows the tag mlflow.note.content as the
  # description of the run, at the top of its page.
  expect_identical(
    tags_with$value[tags_with$key == "mlflow.note.content"],
    "First try, train truncated to 200 images"
  )
  # Without a note, no tag at all (not an empty description, not "NA").
  expect_false("mlflow.note.content" %in% tags_without$key)
})

test_that("log_viame_run() skips parameters that are NULL", {
  skip_if_no_mlflow()

  # A split without temporal cutoff: in the script, cutoff is NULL (the
  # default of make_split()). list() keeps NULL elements: params has 2
  # elements. Without care, MLflow records cutoff with the text "NA", as if a
  # cutoff had been asked without a value.
  run_id <- fake_run(params = list(epochs = 50, cutoff = NULL))
  withr::defer(mlflow::mlflow_delete_run(run_id))

  params <- mlflow::mlflow_get_run(run_id)$params[[1]]

  # epochs is recorded, cutoff does not appear at all.
  expect_identical(params$value[params$key == "epochs"], "50")
  expect_false("cutoff" %in% params$key)
})

test_that("log_viame_run() records the number of detections and units per side", {
  skip_if_no_mlflow()

  # Train: 3 detections in 2 stations. Test: 2 detections in 1 station, plus
  # S04, a station without detection (one row with species NA, added from
  # the metadata table, see make_split()): a unit of test, not a detection.
  # Detections and units differ on each side, so that counting rows instead
  # of distinct stations (or the reverse) fails. No validation: its counts
  # must be 0, not missing.
  split <- tibble::tribble(
    ~video        , ~station , ~species , ~side   ,
    "B01_S01_V01" , "S01"    , "merlu"  , "train" ,
    "B01_S01_V01" , "S01"    , "bar"    , "train" ,
    "B01_S02_V01" , "S02"    , "merlu"  , "train" ,
    "B01_S03_V01" , "S03"    , "merlu"  , "test"  ,
    "B01_S03_V01" , "S03"    , "bar"    , "test"  ,
    "B01_S04_V01" , "S04"    , NA       , "test"
  )
  run_id <- fake_run(split = split)
  withr::defer(mlflow::mlflow_delete_run(run_id))

  params <- mlflow::mlflow_get_run(run_id)$params[[1]]

  # Stored as text, like every parameter.
  expect_identical(params$value[params$key == "n_detections_train"], "3")
  expect_identical(params$value[params$key == "n_units_train"], "2")
  expect_identical(params$value[params$key == "n_detections_test"], "2")
  expect_identical(params$value[params$key == "n_units_test"], "2")
  expect_identical(params$value[params$key == "n_detections_validation"], "0")
  expect_identical(params$value[params$key == "n_units_validation"], "0")
})

test_that("log_viame_run() counts the finest units of a nested split", {
  skip_if_no_mlflow()

  # Nested split: vessels in test, stations in validation. Train has 2
  # stations of 1 vessel: counting vessels would give 1, not 2.
  split <- tibble::tribble(
    ~video        , ~vessel , ~station , ~species , ~side        ,
    "B01_S01_V01" , "B01"   , "S01"    , "merlu"  , "train"      ,
    "B01_S02_V01" , "B01"   , "S02"    , "merlu"  , "train"      ,
    "B01_S03_V01" , "B01"   , "S03"    , "bar"    , "validation" ,
    "B02_S04_V01" , "B02"   , "S04"    , "merlu"  , "test"
  )
  run_id <- fake_run(split = split, split_unit = c("vessel", "station"))
  withr::defer(mlflow::mlflow_delete_run(run_id))

  params <- mlflow::mlflow_get_run(run_id)$params[[1]]

  # Two columns in one parameter: MLflow takes one value per key.
  expect_identical(params$value[params$key == "split_unit"], "vessel/station")
  expect_identical(params$value[params$key == "n_units_train"], "2")
  expect_identical(params$value[params$key == "n_units_validation"], "1")
})

test_that("log_viame_run() records the text files of output_dir, without absolute paths", {
  skip_if_no_mlflow()

  # A fake output folder. Recorded: the .md, .yaml and .pipe files of the
  # root, and model_evaluation/test/metrics.json. Not recorded: a .txt file,
  # and another .json file in a subfolder (evaluation outputs).
  output_dir <- withr::local_tempdir() |> add_metrics()
  writeLines(
    c("| Detector | `yolov9` |", "| Seed weights | `/home/camille/seed.pt` |"),
    file.path(output_dir, "MODEL_CARD.md")
  )
  writeLines("max_epochs: 50", file.path(output_dir, "train.yaml"))
  writeLines("process detector", file.path(output_dir, "detector.pipe"))
  writeLines("not recorded", file.path(output_dir, "log.txt"))
  dir.create(file.path(output_dir, "eval"))
  writeLines("{}", file.path(output_dir, "eval", "results.json"))

  run_id <- fake_run(output_dir = output_dir)
  withr::defer(mlflow::mlflow_delete_run(run_id))

  # The artifacts of the run: a table with one row per file or folder at the
  # root of the artifacts (not the content of the folders).
  artifacts <- mlflow::mlflow_list_artifacts(run_id = run_id)
  expect_setequal(
    artifacts$path,
    c("MODEL_CARD.md", "train.yaml", "detector.pipe", "model_evaluation")
  )
  # metrics.json keeps its folder: the run holds the file the metrics come
  # from, and a validation and a test file never overwrite each other.
  evaluation <- mlflow::mlflow_list_artifacts(
    path = "model_evaluation/test",
    run_id = run_id
  )
  expect_identical(evaluation$path, "model_evaluation/test/metrics.json")

  # The recorded MODEL_CARD.md has no absolute path: only its last part is
  # kept (rule of clean_paths()). mlflow_download_artifacts() copies the
  # artifact to a temporary folder and gives its path.
  card_path <- mlflow::mlflow_download_artifacts(
    "MODEL_CARD.md",
    run_id = run_id
  )
  # That folder is made by Python and never deleted (check() reports it as
  # detritus in the temp directory): delete it when the test ends.
  withr::defer(unlink(dirname(card_path), recursive = TRUE))
  card <- readLines(card_path)
  expect_identical(card[2], "| Seed weights | `<path>/seed.pt` |")

  # The file of output_dir has not changed.
  original <- readLines(file.path(output_dir, "MODEL_CARD.md"))
  expect_identical(original[2], "| Seed weights | `/home/camille/seed.pt` |")
})

test_that("log_viame_run() records the model details of MODEL_CARD.md as parameters", {
  skip_if_no_mlflow()

  # A fake output folder of a recent VIAME version: only
  # fixtures/MODEL_CARD.md (the file of the tests of read_model_card()), and
  # a metrics.json so that no warning is given.
  output_dir <- withr::local_tempdir() |> add_metrics()
  file.copy(test_path("fixtures", "MODEL_CARD.md"), output_dir)

  # detector and config as the script would write them for this card: no
  # warning (detector is part of the row Detector, config equals the row
  # Training config).
  expect_no_warning(
    run_id <- fake_run(
      output_dir = output_dir,
      detector = "rf_detr",
      config = "train_detector_rf_detr_n_384.conf"
    )
  )
  withr::defer(mlflow::mlflow_delete_run(run_id))

  params <- mlflow::mlflow_get_run(run_id)$params[[1]]

  # The two rows read by read_model_card(), as parameters named card_*:
  # columns of the interface, to compare runs.
  expect_identical(
    params$value[params$key == "card_detector"],
    "ocv_windowed (rf_detr)"
  )
  expect_identical(
    params$value[params$key == "card_training_config"],
    "train_detector_rf_detr_n_384.conf"
  )
  # Not the row Seed weights, which can be wrong.
  expect_false("card_seed_weights" %in% params$key)
  # They never replace the arguments: detector stays the one of the call.
  expect_identical(params$value[params$key == "detector"], "rf_detr")
})

test_that("log_viame_run() records no detector nor config when they are not given", {
  skip_if_no_mlflow()

  # A recent VIAME output: MODEL_CARD.md says the detector and the config.
  output_dir <- withr::local_tempdir() |> add_metrics()
  file.copy(test_path("fixtures", "MODEL_CARD.md"), output_dir)

  # detector = NULL and config = NULL, their defaults: as if the script did
  # not give them. No warning: nothing to compare.
  expect_no_warning(
    run_id <- fake_run(output_dir = output_dir, detector = NULL, config = NULL)
  )
  withr::defer(mlflow::mlflow_delete_run(run_id))

  params <- mlflow::mlflow_get_run(run_id)$params[[1]]

  # No parameter detector nor config (not "NA"), and the rows of the card are
  # there: the run still says which detector and which config.
  expect_false(any(c("detector", "config") %in% params$key))
  expect_identical(
    params$value[params$key == "card_detector"],
    "ocv_windowed (rf_detr)"
  )
})

test_that("log_viame_run() warns when detector or config contradicts MODEL_CARD.md", {
  skip_if_no_mlflow()

  # MODEL_CARD.md says rf_detr and train_detector_rf_detr_n_384.conf; the
  # script gives yolov9 and train_yolov9.conf (copied from another script).
  output_dir <- withr::local_tempdir() |> add_metrics()
  file.copy(test_path("fixtures", "MODEL_CARD.md"), output_dir)

  # One warning for each argument: each expect_warning() catches the one that
  # matches its text, the other goes up to the next one.
  expect_warning(
    expect_warning(
      run_id <- fake_run(
        output_dir = output_dir,
        detector = "yolov9",
        config = "train_yolov9.conf"
      ),
      "detector (yolov9)",
      fixed = TRUE
    ),
    "config (train_yolov9.conf)",
    fixed = TRUE
  )
  withr::defer(mlflow::mlflow_delete_run(run_id))

  # Both values are recorded: the warning does not choose.
  params <- mlflow::mlflow_get_run(run_id)$params[[1]]
  expect_identical(params$value[params$key == "detector"], "yolov9")
  expect_identical(
    params$value[params$key == "card_detector"],
    "ocv_windowed (rf_detr)"
  )
})

test_that("log_viame_run() records the content of train_info.json", {
  skip_if_no_mlflow()

  # The default output folder of fake_run(): a netharn output, with
  # trained_detector.zip holding fixtures/train_info.json.
  run_id <- fake_run()
  withr::defer(mlflow::mlflow_delete_run(run_id))

  run <- mlflow::mlflow_get_run(run_id)
  params <- run$params[[1]]
  tags <- run$tags[[1]]

  # Two of the parameters read by read_train_info() (its own test checks the
  # rest): a class name, and a setting as netharn_<entry>.<setting>. Stored as text.
  expect_identical(params$value[params$key == "netharn_optimizer"], "SGD")
  expect_identical(params$value[params$key == "netharn_optimizer.lr"], "0.001")
  # train_hashid, as a tag.
  expect_identical(tags$value[tags$key == "train_hashid"], "fakehash0001")
})

test_that("log_viame_run() records the run when a bonus reading fails", {
  skip_if_no_mlflow()

  # A fake output folder with a readable MODEL_CARD.md, and a
  # trained_detector.zip that is not a zip (one line of text): unzip() stops
  # with an error inside read_train_info(). And a metrics.json, so that the
  # only warning is the one checked here.
  output_dir <- withr::local_tempdir() |> add_metrics()
  file.copy(test_path("fixtures", "MODEL_CARD.md"), output_dir)
  writeLines("not a zip", file.path(output_dir, "trained_detector.zip"))

  # A warning that names the file, instead of an error: a training of
  # several hours is not lost because of a bonus reading.
  # detector and config not given: the card is not compared to them, so the
  # only warning is the one checked here.
  expect_warning(
    run_id <- fake_run(output_dir = output_dir, detector = NULL, config = NULL),
    "Could not read train_info.json"
  )
  withr::defer(mlflow::mlflow_delete_run(run_id))

  run <- mlflow::mlflow_get_run(run_id)
  params <- run$params[[1]]

  # The run is closed properly, and the other reading is still recorded.
  expect_identical(run$status, "FINISHED")
  expect_identical(
    params$value[params$key == "card_detector"],
    "ocv_windowed (rf_detr)"
  )
})

test_that("log_viame_run() warns when it finds no file to read", {
  skip_if_no_mlflow()

  # An empty output folder: neither MODEL_CARD.md nor train_info.json, and
  # no metrics.json. Often a wrong output_dir (a parent folder, a typo in a
  # subfolder name).
  output_dir <- withr::local_tempdir()

  # Two warnings: each expect_warning() catches the one that matches its
  # text, the other goes up to the next one.
  expect_warning(
    expect_warning(
      run_id <- fake_run(output_dir = output_dir),
      "Neither MODEL_CARD.md nor train_info.json"
    ),
    "No metrics.json"
  )
  withr::defer(mlflow::mlflow_delete_run(run_id))

  # The run is recorded anyway, with the arguments.
  run <- mlflow::mlflow_get_run(run_id)
  expect_identical(run$status, "FINISHED")
})

test_that("log_viame_run() records the fingerprint of each model file as a tag", {
  skip_if_no_mlflow()

  # A fake output folder with two model files at the root (a final model and
  # a checkpoint), a model file in a subfolder and a text file: these two
  # must have no tag. The model files only hold one line of text: the
  # function never opens them, it only computes their fingerprint. And a
  # metrics.json, so that no warning is given about it.
  output_dir <- withr::local_tempdir() |> add_metrics()
  writeLines("model", file.path(output_dir, "trained_detector.zip"))
  writeLines("checkpoint", file.path(output_dir, "last.ckpt"))
  writeLines("not recorded", file.path(output_dir, "log.txt"))
  dir.create(file.path(output_dir, "eval"))
  writeLines("old model", file.path(output_dir, "eval", "old.pt"))

  # trained_detector.zip is not a real zip: read_train_info() cannot open it.
  # The run is recorded anyway, with a warning that names the file (see the
  # test "records the run when a bonus reading fails").
  expect_warning(
    run_id <- fake_run(output_dir = output_dir),
    "train_info.json"
  )
  withr::defer(mlflow::mlflow_delete_run(run_id))

  tags <- mlflow::mlflow_get_run(run_id)$tags[[1]]

  # The fingerprints, written here as text (computed once with
  # tools::md5sum() on files holding "model" and "checkpoint"): the test
  # does not compute its expected answer with the code it checks.
  expect_identical(
    tags$value[tags$key == "md5_trained_detector.zip"],
    "458d5f1afc81ae7291a7aaad852dc12a"
  )
  expect_identical(
    tags$value[tags$key == "md5_last.ckpt"],
    "37f659f28dc2c96fb3c15dc153d64b2c"
  )
  # Only these two: nothing for the subfolder.
  expect_setequal(
    stringr::str_subset(tags$key, "^md5_"),
    c("md5_trained_detector.zip", "md5_last.ckpt")
  )

  # The model is not sent: the only artifact is the folder of metrics.json
  # (no text file at the root here).
  expect_identical(
    mlflow::mlflow_list_artifacts(run_id = run_id)$path,
    "model_evaluation"
  )
})

test_that("log_viame_run() records the metrics of metrics.json", {
  skip_if_no_mlflow()

  # The default output folder of fake_run(): with
  # model_evaluation/test/metrics.json (fixtures/metrics.json).
  run_id <- fake_run()
  withr::defer(mlflow::mlflow_delete_run(run_id))

  metrics <- mlflow::mlflow_get_run(run_id)$metrics[[1]]

  # Two of the metrics read by read_metrics() (its own test checks the
  # rest), named test_<metric>. They are read, not copied by the script.
  expect_identical(metrics$value[metrics$key == "test_ap50"], 0.42)
  expect_identical(metrics$value[metrics$key == "test_f1_score"], 0.011)
})

test_that("log_viame_run() keeps the metric read when the argument says otherwise", {
  skip_if_no_mlflow()

  # The script gives test_ap50 = 0.9, but metrics.json says 0.42 (a value
  # copied from another run). It also gives a metric that VIAME does not
  # write (map_custom), and test_recall with the value of the file.
  expect_warning(
    run_id <- fake_run(
      metrics = list(test_ap50 = 0.9, test_recall = 0.75, map_custom = 0.3)
    ),
    "test_ap50"
  )
  withr::defer(mlflow::mlflow_delete_run(run_id))

  metrics <- mlflow::mlflow_get_run(run_id)$metrics[[1]]

  # The value of the file wins: MLflow keeps what VIAME wrote.
  expect_identical(metrics$value[metrics$key == "test_ap50"], 0.42)
  # A metric the file does not have is recorded as given.
  expect_identical(metrics$value[metrics$key == "map_custom"], 0.3)
  # Each metric once: test_recall is not recorded twice.
  expect_identical(sum(metrics$key == "test_recall"), 1L)
})

test_that("log_viame_run() warns when it finds no metrics.json", {
  skip_if_no_mlflow()

  # A netharn output without model_evaluation/: the zip of the training was
  # not unpacked, or viame train got no test or validation list.
  output_dir <- make_netharn_output()

  expect_warning(
    run_id <- fake_run(output_dir = output_dir),
    "No metrics.json"
  )
  withr::defer(mlflow::mlflow_delete_run(run_id))

  # The run is recorded anyway.
  expect_identical(mlflow::mlflow_get_run(run_id)$status, "FINISHED")
})

test_that("log_viame_run() does not record a second run with the same name", {
  skip_if_no_mlflow()

  # A first run, recorded as usual (name of fake_run(): "yolo_station_seed1").
  first_id <- fake_run()
  withr::defer(mlflow::mlflow_delete_run(first_id))

  # The same call again, as when the script is run twice from the top. The
  # message must name the run that already exists, then say how to record
  # it again (delete it first: the function never deletes a run itself).
  # The assignment happens even if expect_message() fails.
  expect_message(
    second_id <- fake_run(),
    "yolo_station_seed1.*mlflow::mlflow_delete_run\\("
  )
  # Without the check, the second call opens a new run: it is deleted too,
  # so that it does not stay in "seal-tests" and change the other tests.
  withr::defer(
    if (!identical(second_id, first_id)) mlflow::mlflow_delete_run(second_id)
  )

  # The second call gives the identifier of the first run.
  expect_identical(second_id, first_id)

  # Only one finished run with this name in the experiment. mlflow_search_runs()
  # leaves out deleted runs by default (run_view_type = "ACTIVE_ONLY"). Failed
  # runs are left out by the filter: they do not count as a duplicate, and
  # some can stay in "seal-tests" from a test stopped by an error.
  experiment_id <- mlflow::mlflow_get_experiment(
    name = "seal-tests"
  )$experiment_id
  runs <- mlflow::mlflow_search_runs(
    filter = paste(
      "attributes.run_name = 'yolo_station_seed1'",
      "AND attributes.status = 'FINISHED'"
    ),
    experiment_ids = experiment_id
  )
  expect_identical(nrow(runs), 1L)
})

test_that("log_viame_run() records a new run when the run of the same name failed", {
  skip_if_no_mlflow()

  # A failed run with the name of fake_run(), as when the server stopped in
  # the middle of a recording. Written with the mlflow client directly: an
  # empty run, closed with the status "FAILED".
  mlflow::mlflow_set_experiment(experiment_name = "seal-tests")
  failed <- mlflow::mlflow_start_run()
  mlflow::mlflow_set_tag("mlflow.runName", "yolo_station_seed1")
  mlflow::mlflow_end_run(status = "FAILED")
  withr::defer(mlflow::mlflow_delete_run(failed$run_uuid))

  # The same training recorded again. The failed run did not record
  # everything: it must not count as a duplicate. No message about a run that
  # already exists: the run is recorded as usual. Only that message is
  # checked: the mlflow client gives its own ("Root URI: ...") when it sends
  # an artifact.
  expect_no_message(new_id <- fake_run(), message = "already exists")
  withr::defer(mlflow::mlflow_delete_run(new_id))

  # A new run, finished, and not the failed one.
  expect_false(identical(new_id, failed$run_uuid))
  expect_identical(mlflow::mlflow_get_run(new_id)$status, "FINISHED")
})

test_that("log_viame_run() stops when a unit of split_unit is on several sides", {
  # No server needed, as for the check of params: the check comes before
  # any call to MLflow. Without it, the error would be "Cannot reach the
  # MLflow server", and the test fails.
  withr::local_envvar(MLFLOW_TRACKING_URI = "http://127.0.0.1:1")

  # A split by video, recorded as a split by station: S01 has one video in
  # train and one in test, S03 one in train and one in validation. S02 is on
  # one side only and must not be named.
  split <- tibble::tribble(
    ~video        , ~station , ~species , ~side        ,
    "B01_S01_V01" , "S01"    , "merlu"  , "train"      ,
    "B01_S01_V02" , "S01"    , "merlu"  , "test"       ,
    "B01_S02_V01" , "S02"    , "bar"    , "train"      ,
    "B01_S03_V01" , "S03"    , "merlu"  , "train"      ,
    "B01_S03_V02" , "S03"    , "bar"    , "validation"
  )

  # Each faulty unit is named with its sides, in alphabetical order.
  expect_error(
    fake_run(split = split, split_unit = "station"),
    "S01 (test, train), S03 (train, validation)",
    fixed = TRUE
  )
})

test_that("log_viame_run() stops when params repeats a training choice", {
  # No server needed: the check comes before any call to MLflow, so that no
  # run is opened for a call that is wrong anyway. The address points to
  # nothing (port 1), as in the test of the unreachable server: without the
  # check, or with the check after the call to the server, the error is
  # "Cannot reach the MLflow server", and the test fails.
  withr::local_envvar(MLFLOW_TRACKING_URI = "http://127.0.0.1:1")

  # The participant also writes seed and detector in params, which are
  # already arguments. MLflow refuses two values for one parameter in a run.
  # Both names must be in the message, so that they know what to remove.
  expect_error(
    fake_run(params = list(seed = 3, detector = "yolov8", epochs = 50)),
    "seed, detector",
    fixed = TRUE
  )
})

test_that("log_viame_run() names the server it cannot reach", {
  # No skip_if_no_mlflow() here: this test needs NO server. It points the
  # client to an address where nothing answers (port 1 of this computer).
  # withr::local_envvar() changes the variable for this test only: it gets
  # its previous value back when the test ends.
  withr::local_envvar(MLFLOW_TRACKING_URI = "http://127.0.0.1:1")

  # Without care, the mlflow client stops with "argument is of length zero",
  # which says nothing about the server. The error must name the address, so
  # that the participant knows what to check. Only the address is checked,
  # not the whole wording of the message.
  expect_error(
    fake_run(),
    "http://127.0.0.1:1",
    fixed = TRUE
  )
})
