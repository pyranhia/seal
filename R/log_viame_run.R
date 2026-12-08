# =============================================================================
# log_viame_run(): record a finished VIAME training in MLflow
# =============================================================================
# The mlflow client finds the server through the MLFLOW_TRACKING_URI variable
# (read by mlflow_get_tracking_uri(), mlflow 3.10.1), for example set in the
# project's .Renviron: no server argument here.
#
# The R client has no argument for the run name: the tag "mlflow.runName" is
# the only way (confirmed on 20/10/2026).

# clean_paths(): remove the absolute paths from the lines of a text file,
# before the file is recorded in MLflow (a path can hold a user name, and it
# only exists on one computer). Only the last part of the path is kept:
# `/home/user/data/B01_S01` becomes `<path>/B01_S01`.
#
# Rule: an absolute path is written between backticks (the form seen in
# MODEL_CARD.md) and starts with "/" (Linux) or with a capital letter and ":"
# (Windows, any drive). It ends at the closing backtick, so it may contain
# spaces ("C:\Users\first last\..."). Anything else does not change: relative
# paths (`splits/train_frames.txt`), paths outside backticks
# ($ENV{VIAME_INSTALL}/configs/...).
#
# path: the lines of the file (a character vector).
#' @noRd
clean_paths <- function(path) {
  # The pattern, piece by piece:
  # - (?<=`)               just after a backtick (the backtick is kept)
  # - ([:upper:](?=:)|/)   start of an absolute path: a capital letter
  #                        followed by ":" (Windows), or "/" (Linux)
  # - [^`]*                then anything but a backtick, as far as possible,
  #                        so the path never runs past its closing backtick
  # - (/|\\\\)             up to the last separator, "/" or "\" (written
  #                        "\\\\" in an R string), included in the match
  # What is matched is replaced by "<path>/": the last part of the path and
  # the closing backtick stay.
  stringr::str_replace_all(
    path,
    "(?<=`)([:upper:](?=:)|/)[^`]*(/|\\\\)",
    "<path>/"
  )
}

# read_train_info(): bonus reading of a netharn training. Looks for a
# train_info.json in the .zip files at the root of output_dir (netharn puts it
# in trained_detector.zip, in an inner folder whose name differs from the
# zip's), reads it without extracting anything, and returns:
# - params: the entries of "hyper", flattened. The class name of an entry
#   becomes a parameter named netharn_<entry> (netharn_optimizer = "SGD"),
#   each simple setting becomes netharn_<entry>.<setting>
#   (netharn_optimizer.lr = 0.001). null entries and empty settings ([], {})
#   are left out. The prefix keeps them apart from the parameters of the
#   user.
# - tags: train_hashid.
# Every other key (paths, argv, hostname...) is ignored. Without zip or
# without train_info.json, it returns NULL. An unreadable file stops with an
# error, which log_viame_run() catches (tryCatch() around the call): the body
# here stays runnable line by line in the console. log_viame_run() decides
# whether to warn.
#
# output_dir: the output folder of the VIAME training.
#' @noRd
read_train_info <- function(output_dir) {
  # 1. The .zip files at the root of output_dir (not in subfolders).
  #    Result: a vector of full paths, maybe empty.
  zips <- list.files(output_dir, pattern = "\\.zip$", full.names = TRUE)

  # 2. The first zip that holds a train_info.json, and the path of that file
  #    inside the zip (its inner folder is unknown: search by the end of the
  #    name). unzip(list = TRUE) reads the zip's table of contents only.
  #    Result: zip_path = "…/trained_detector.zip",
  #    info_path = "deploy_fake_001/train_info.json". Without any: NULL.
  #    2a. The files inside each zip: one vector of inner paths per zip.
  inner_files <- purrr::map(zips, \(zip) utils::unzip(zip, list = TRUE)$Name)
  #    2b. In each zip, the inner paths that end with train_info.json, alone
  #        or after a "/" (so "old_train_info.json" does not count).
  info_files <- purrr::map(
    inner_files,
    \(files) stringr::str_subset(files, "(^|/)train_info\\.json$")
  )
  #    2c. The zips that hold one: none means nothing to read.
  found <- which(lengths(info_files) > 0)
  if (length(found) == 0) {
    return(NULL)
  }
  zip_path <- zips[found[1]]
  info_path <- info_files[[found[1]]][1]

  # 3. Read the file inside the zip (unz() connection, no extraction).
  #    simplifyVector = FALSE keeps the JSON structure: a pair
  #    ["SGD", {...}] stays a list of 2, null stays NULL.
  #    Result: a named list, with hyper and train_hashid among its elements.
  lines <- readLines(unz(zip_path, info_path), warn = FALSE)
  info <- jsonlite::parse_json(
    paste(lines, collapse = "\n"),
    simplifyVector = FALSE
  )

  # 4. Flatten hyper.
  #    4a. Drop null entries (criterion, loader): purrr::compact().
  #    4b. Class names: the first element of each pair.
  #        Result: list(model = "FakeDetector", optimizer = "SGD", ...)
  #    4c. Settings: the second element of each pair, keeping only simple
  #        values (one number, text or TRUE/FALSE), then
  #        purrr::list_flatten(name_spec = "{outer}.{inner}") names them
  #        <entry>.<setting>.
  #        Result: list(model.channels = "rgb", optimizer.lr = 0.001, ...)
  hyper <- purrr::compact(info$hyper)
  classes <- purrr::map(hyper, \(entry) entry[[1]])
  #    A simple value: atomic (number, text, TRUE/FALSE) and of length 1.
  #    This leaves out null (length 0), [] and {} (lists).
  settings <- hyper |>
    purrr::map(\(entry) {
      purrr::keep(entry[[2]], \(value) is.atomic(value) && length(value) == 1)
    }) |>
    purrr::list_flatten(name_spec = "{outer}.{inner}")

  # 5. Prefix every name with netharn_, as card_* for MODEL_CARD.md: a
  #    parameter of the user (params = list(optimizer = "adam")) can never
  #    have the same name, which MLflow would refuse in the middle of the
  #    run. Result: list(netharn_optimizer = "SGD",
  #    netharn_optimizer.lr = 0.001, ...)
  params <- c(classes, settings)
  names(params) <- paste0("netharn_", names(params))

  list(
    params = params,
    tags = list(train_hashid = info$train_hashid)
  )
}

# read_model_card(): bonus reading of MODEL_CARD.md, written by recent VIAME
# versions for every detector. Reads two rows of its "Model details" table
# (| Detector | ocv_windowed (rf_detr) |) and returns them as
# params = list(card_detector, card_training_config), backticks removed.
# The row "Seed weights" is not read: at the rehearsal of 07/12/2026 it said
# "none" for a training that started from v9-s.pt (decision of 08/12/2026). A row that is missing is left out. Without
# MODEL_CARD.md, returns NULL. Named card_* so they never replace the
# arguments given by the user.
#
# output_dir: the output folder of the VIAME training.
#' @noRd
read_model_card <- function(output_dir) {
  # 1. MODEL_CARD.md at the root of output_dir: none means nothing to read.
  card_path <- file.path(output_dir, "MODEL_CARD.md")
  if (!file.exists(card_path)) {
    return(NULL)
  }

  # 2. Its lines, without absolute paths (in case a value gives one).
  lines <- clean_paths(readLines(card_path, warn = FALSE))

  # 3. The rows to read: name of the parameter = text of the first cell.
  fields <- c(
    card_detector = "Detector",
    card_training_config = "Training config"
  )

  # 4. For each field, the second cell of its row. "| Detector |" with the
  #    spaces and pipes, so "| Detector pipeline |" does not match.
  #    str_match() gives NA for the lines that do not match: keep the first
  #    value found, NA if none.
  #    Result: list(card_detector = "ocv_windowed (rf_detr)", ...)
  values <- purrr::map(fields, \(field) {
    pattern <- stringr::str_c("^\\| ", field, " \\| (.*?) \\|\\s*$")
    matches <- stringr::str_match(lines, pattern)[, 2]
    matches[!is.na(matches)][1]
  })

  # 5. Remove the backticks (`train_detector_rf_detr_n_384.conf`), and leave
  #    out the fields not found.
  params <- values |>
    purrr::map(\(value) stringr::str_remove_all(value, "`")) |>
    purrr::discard(is.na)

  list(params = params)
}

# read_metrics(): reads the results of the final evaluation of viame train,
# written by viame score in model_evaluation/validation/metrics.json and
# model_evaluation/test/metrics.json (only for the sides given to viame
# train). Returns:
# - metrics: the numbers at the top of each file, named <side>_<metric>
#   (test_ap50), validation first. The objects (config, per_class,
#   confusion_matrix) are left out.
# - files: the paths of the files read, relative to output_dir, to send them
#   to the run as artifacts.
# Without any of the two files, returns NULL. The other metrics.json of
# netharn (model_evaluation/metrics/, another form, with Infinity that
# jsonlite refuses) is never read. An unreadable file stops with an error,
# which log_viame_run() catches, as for the other readings.
#
# output_dir: the output folder of the VIAME training.
#' @noRd
read_metrics <- function(output_dir) {
  # 1. The two possible files, relative to output_dir, and those that exist.
  #    Result: for example only "model_evaluation/test/metrics.json".
  sides <- c("validation", "test")
  files <- file.path("model_evaluation", sides, "metrics.json")
  found <- file.exists(file.path(output_dir, files))
  if (!any(found)) {
    return(NULL)
  }
  sides <- sides[found]
  files <- files[found]

  # 2. For each file, the numbers at its top (one value each), named
  #    <side>_<metric>. Result: one list per file,
  #    list(test_ap50 = 0.42, test_f1_score = 0.011, ...)
  per_side <- purrr::map2(sides, files, \(side, file) {
    values <- jsonlite::read_json(file.path(output_dir, file))
    values <- purrr::keep(
      values,
      \(value) is.numeric(value) && length(value) == 1
    )
    names(values) <- paste0(side, "_", names(values))
    values
  })

  # 3. One list for all sides: c() of the lists of step 2.
  list(metrics = do.call(c, per_side), files = files)
}


#' Record a VIAME training in MLflow
#'
#' Records a finished VIAME training as one MLflow run, with the fingerprint of
#' the folder given to VIAME (see [dataset_fingerprint()]). The server address
#' is read from the `MLFLOW_TRACKING_URI` environment variable.
#'
#' @details
#' Two files of `output_dir` are also read when they exist, to record what
#' VIAME says about the training:
#' - `MODEL_CARD.md` (recent VIAME versions): its rows Detector and
#'   Training config become the parameters `card_detector` and
#'   `card_training_config`. The row Seed weights is not read: it can say
#'   "none" for a training that started from pretrained weights.
#' - `train_info.json` (netharn, inside a .zip at the root): each entry of
#'   `hyper` becomes the parameter `netharn_<entry>` (its class name) and
#'   `netharn_<entry>.<setting>` (each simple setting), and `train_hashid`
#'   becomes a tag.
#'
#' These readings never replace the arguments, and never stop the
#' recording: a file that cannot be read gives a warning, and so does an
#' `output_dir` where neither file is found.
#'
#' The results of the final evaluation are read in
#' `model_evaluation/validation/metrics.json` and
#' `model_evaluation/test/metrics.json` (written by VIAME for each side given
#' to `viame train`): each number at the top of a file becomes the metric
#' `<side>_<metric>` (`test_ap50`, `test_f1_score`), and the files are
#' recorded as artifacts. Precision, recall and F1 are computed by VIAME at
#' confidence threshold 0, on all detections. Without either file, the run
#' is recorded with a warning.
#'
#' @param name Name of the run, shown in the MLflow interface.
#' @param output_dir Output folder of the VIAME training. Its .md, .json,
#'   .yaml and .pipe files (at the root, not in subfolders) are recorded as
#'   artifacts, with absolute paths replaced by `<path>/` (the files
#'   themselves do not change). The MD5 fingerprint of each model file at
#'   the root (.zip, .pth, .ckpt, .pt) is recorded as the tag
#'   `md5_<file name>`; the model itself is not sent to MLflow.
#' @param fingerprint Fingerprint of the training files, as returned by
#'   [dataset_fingerprint()]. Recorded as the tag `dataset_fingerprint`.
#' @param experiment Name of the MLflow experiment (created if it does not
#'   exist).
#' @param split The split, as returned by [make_split()] (with a `side`
#'   column), as given to VIAME: after the truncation of the train, if any.
#'   The number of detections (rows with a species: a row with `species`
#'   set to `NA` is a video without detection) and of units on each side
#'   are recorded
#'   as the parameters `n_detections_<side>` and `n_units_<side>`, 0 for a
#'   side with no detection.
#' @param split_unit Unit of the split, as given to [make_split()]. Nested
#'   (`c("vessel", "station")`), it is recorded as `"vessel/station"`, and
#'   the units counted are those of the finest level (the last one).
#' @param seed Seed given to [make_split()].
#' @param detector Optional name of the detector used in VIAME, for example
#'   `"mit_yolo"`. The row Detector of `MODEL_CARD.md` is recorded anyway
#'   (`card_detector`). When both exist, a warning is given if `detector` is
#'   not part of that row (`"mit_yolo"` is part of
#'   `"ocv_windowed (mit_yolo)"`).
#' @param viame_version Version of VIAME used. It is in no output of
#'   `viame train`, so it is always given here.
#' @param config Optional name of the VIAME training configuration file, for
#'   example `"train_detector_mit_yolo_v9_s_640.conf"`. The row Training
#'   config of `MODEL_CARD.md` is recorded anyway (`card_training_config`).
#'   When both exist, a warning is given if they differ.
#' @param note Optional text, shown as the description of the run in MLflow
#'   (tag `mlflow.note.content`). Without a note, no tag is recorded.
#' @param params Named list of other parameters, for example
#'   `list(epochs = 50)`. MLflow stores them as text. `NULL` parameters are
#'   not recorded.
#' @param metrics Named list of other results (numbers), for example
#'   `list(map50 = 0.62)`. The metrics of `metrics.json` are read, not given
#'   here: a metric given here with another value than the file gives a
#'   warning, and the value of the file is recorded.
#' @param tags Named list of free tags (text), for example
#'   `list(annotator = "Camille")`.
#'
#' @return The identifier of the run, invisibly. If a finished run with the
#'   same `name` already exists in `experiment`, no new run is recorded: a
#'   message names it, and its identifier is returned. A failed or deleted
#'   run of that name does not count. To record a corrected run, give another
#'   `name`, or delete the old run first (in the MLflow interface, or with
#'   [mlflow::mlflow_delete_run()]).
#' @export
log_viame_run <- function(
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
) {
  # 0. Check that params does not repeat a training choice. MLflow refuses
  #    two values for one parameter in a run: it would stop in the middle of
  #    the recording, with a message that does not say why. Checked before
  #    step 2, so that no run is opened for a call that is wrong anyway.
  #    0a. The five choices of the script, as a named list (also recorded as
  #        parameters at step 5).
  #        A nested split_unit (two columns) becomes one text,
  #        "vessel/station": MLflow takes one value per parameter.
  choices <- list(
    split_unit = paste(split_unit, collapse = "/"),
    seed = seed,
    detector = detector,
    viame_version = viame_version,
    config = config
  )
  #    0b. The names of the choices, and those of the free parameters.
  #        Result: "split_unit", "seed", ... and for example "epochs".
  choices_names <- names(choices)
  params_names <- names(params)

  #    0c. The names found in both, in the order of the choices.
  #        Result: character(0) when params repeats nothing, the usual case.
  #        With params = list(), names() gives NULL and so does intersect():
  #        length() is 0 in both cases.
  choices_in_params <- intersect(choices_names, params_names)

  #    0d. Stop if there is at least one, naming each of them.
  if (length(choices_in_params) > 0) {
    stop(
      "params repeats arguments of log_viame_run(): ",
      paste(choices_in_params, collapse = ", "),
      ". Give them as arguments only.",
      call. = FALSE
    )
  }

  # 1. Check the unit of the split, then count detections and units on each
  #    side. Done before step 2 too: an error here opens no run.
  #    1a. The column of the units: the last one of split_unit, as in
  #        make_split(). Result: "station", also for c("vessel", "station").
  unit_col <- split_unit[length(split_unit)]

  #    1b. The split with that column renamed unit, as its name is only known
  #        as text. The other columns do not change.
  by_unit <- split |>
    dplyr::rename(unit = dplyr::all_of(unit_col))

  #    1c. The units on more than one side. A split by unit puts each unit on
  #        one side only: a unit on two sides means that split_unit is not
  #        the unit given to make_split() (split by video, recorded as split
  #        by station). Only the finest level is checked: in a nested split,
  #        a vessel can have stations in train and in validation.
  #        Result: one row per faulty unit, its sides in sides
  #        ("test, train"). Usually no row.
  shared <- by_unit |>
    dplyr::group_by(unit) |>
    dplyr::summarise(
      n_sides = dplyr::n_distinct(side),
      sides = paste(sort(unique(side)), collapse = ", ")
    ) |>
    dplyr::ungroup() |>
    dplyr::filter(n_sides > 1)

  #    1d. Stop if there is at least one, naming each unit with its sides.
  if (nrow(shared) > 0) {
    stop(
      "Units of ",
      unit_col,
      " on several sides: ",
      paste0(shared$unit, " (", shared$sides, ")", collapse = ", "),
      ". Check split_unit: it must be the unit given to make_split().",
      call. = FALSE
    )
  }

  #    1e. The counts on each side present in split. A row with species NA
  #        is a video without detection (see make_split()): a unit of its
  #        side, not a detection.
  #        Result: one row per side present, columns side, n_detections,
  #        n_units.
  counts <- by_unit |>
    dplyr::group_by(side) |>
    dplyr::summarise(
      n_detections = sum(!is.na(species)),
      n_units = dplyr::n_distinct(unit)
    ) |>
    dplyr::ungroup()

  #    1f. The sides with no detection (often validation), at 0 instead of
  #        missing. Result: three rows, train, validation, test.
  counts <- counts |>
    tidyr::complete(
      side = c("train", "validation", "test"),
      fill = list(n_detections = 0L, n_units = 0L)
    )

  #    1g. One named list for MLflow, keys n_detections_<side> and
  #        n_units_<side>. pivot_longer() gives one row per count, with the
  #        name of the count in name and the count in value.
  #        Result: list(n_detections_test = 2, n_units_test = 1, ...)
  counts_long <- counts |>
    tidyr::pivot_longer(c(n_detections, n_units))
  sizes <- as.list(counts_long$value)
  names(sizes) <- paste0(counts_long$name, "_", counts_long$side)

  # 2. The experiment that will hold the run. Without it, runs go to the
  #    default experiment "0". It is the first call that reaches the server.
  #    With the server stopped, the mlflow client stops with "argument is of
  #    length zero", which says nothing about the server: tryCatch() replaces
  #    it with a message that names the server, and keeps the original one.
  tryCatch(
    mlflow::mlflow_set_experiment(experiment_name = experiment),
    error = \(e) {
      stop(
        "Cannot reach the MLflow server at ",
        mlflow::mlflow_get_tracking_uri(),
        ". Is it running? Original message: ",
        conditionMessage(e),
        call. = FALSE
      )
    }
  )

  #    2b. A finished run with the same name in the experiment (the script
  #        run twice from the top): no second run. Its identifier is returned
  #        instead, so that the rest of the script works the same way. A
  #        failed run does not count: it did not record everything, and the
  #        training can be recorded again. mlflow_search_runs() looks in the
  #        experiment set at step 2, and leaves out deleted runs.
  #        Result: a table with one row per finished run of that name,
  #        usually none.
  #        The message says how to record a corrected run: another name, or
  #        the old run deleted first. The function never deletes a run itself
  #        (decision of 08/12/2026): a name forgotten in the script would
  #        erase a run without anyone wanting it.
  existing <- mlflow::mlflow_search_runs(
    filter = paste0(
      "attributes.run_name = '",
      name,
      "' AND attributes.status = 'FINISHED'"
    )
  )
  if (nrow(existing) > 0) {
    message(
      "A run named ",
      name,
      " already exists in ",
      experiment,
      " (",
      existing$run_uuid[1],
      "): no new run recorded. To record this training again, give another ",
      "name, or delete that run (in the MLflow interface, or with ",
      "mlflow::mlflow_delete_run(\"",
      existing$run_uuid[1],
      "\")) and call log_viame_run() again."
    )
    return(invisible(existing$run_uuid[1]))
  }

  # 3. Open the run. It is closed whatever happens when the function exits:
  #    status stays "FAILED" if an error stops the recording, and becomes
  #    "FINISHED" on the last line before the return.
  run <- mlflow::mlflow_start_run()
  status <- "FAILED"
  on.exit(mlflow::mlflow_end_run(status = status), add = TRUE)

  # 4. The name of the run and the fingerprint of the training files.
  mlflow::mlflow_set_tag("mlflow.runName", name)
  mlflow::mlflow_set_tag("dataset_fingerprint", fingerprint)

  #    The note, shown by the interface of MLflow as the description of the
  #    run. Without a note (NULL), no tag at all.
  if (!is.null(note)) {
    mlflow::mlflow_set_tag("mlflow.note.content", note)
  }

  # 5. Parameters, results and free tags.
  #    5a. Bonus readings of output_dir: MODEL_CARD.md (recent VIAME
  #        versions) and train_info.json (netharn). Each reader gives NULL
  #        when its file is missing. A file that cannot be read must not stop
  #        the recording of a training that took hours: tryCatch() turns the
  #        error into a warning that names the file, and gives list() instead
  #        of NULL, so that 5b knows a reading was tried.
  card <- tryCatch(read_model_card(output_dir), error = \(e) {
    warning(
      "Could not read MODEL_CARD.md, the run is recorded without it. ",
      "Original message: ",
      conditionMessage(e),
      call. = FALSE
    )
    list()
  })
  train_info <- tryCatch(read_train_info(output_dir), error = \(e) {
    warning(
      "Could not read train_info.json, the run is recorded without it. ",
      "Original message: ",
      conditionMessage(e),
      call. = FALSE
    )
    list()
  })
  #        The results of the final evaluation (metrics.json of the
  #        validation and of the test), read the same way.
  evaluation <- tryCatch(read_metrics(output_dir), error = \(e) {
    warning(
      "Could not read metrics.json, the run is recorded without its ",
      "metrics. Original message: ",
      conditionMessage(e),
      call. = FALSE
    )
    list()
  })

  #    5b. Warn when both files are missing (both NULL): often an output_dir
  #        that is not the output folder of the training. Not after a failed
  #        reading (list()): its warning has already been given.
  if (is.null(card) && is.null(train_info)) {
    warning(
      "Neither MODEL_CARD.md nor train_info.json found in output_dir: ",
      "only the arguments are recorded. Is output_dir the output folder ",
      "of the training?",
      call. = FALSE
    )
  }
  #        Same for metrics.json: without it, no result of the training is
  #        read.
  if (is.null(evaluation)) {
    warning(
      "No metrics.json in model_evaluation/validation/ or ",
      "model_evaluation/test/ of output_dir: no metric read. Is the zip of ",
      "the training unpacked? Did viame train get a test list?",
      call. = FALSE
    )
  }

  #    5c. detector and config given by the script, checked against the
  #        rows of MODEL_CARD.md (decision of 08/12/2026). Both are recorded
  #        anyway (detector and card_detector): the warning only says that
  #        one of them is wrong. No check without the argument or without the
  #        row. detector is looked for inside the row, which VIAME writes
  #        with the wrapper of the detector: "ocv_windowed (mit_yolo)".
  #        fixed() reads detector as plain text, not as a pattern.
  card_detector <- card$params$card_detector
  card_config <- card$params$card_training_config
  if (
    !is.null(detector) &&
      !is.null(card_detector) &&
      !stringr::str_detect(card_detector, stringr::fixed(detector))
  ) {
    warning(
      "detector (",
      detector,
      ") is not in the row Detector of MODEL_CARD.md (",
      card_detector,
      "): both are recorded. Check the argument.",
      call. = FALSE
    )
  }
  if (!is.null(config) && !is.null(card_config) && config != card_config) {
    warning(
      "config (",
      config,
      ") differs from the row Training config of MODEL_CARD.md (",
      card_config,
      "): both are recorded. Check the argument.",
      call. = FALSE
    )
  }

  #    5d. The metrics given by the script that metrics.json also has, with
  #        another value (a value copied from another run): the value of the
  #        file wins, with a warning that names them. all.equal() so that
  #        0.42 written by hand equals 0.420000 read in the file.
  #        Result: usually character(0).
  common <- intersect(names(metrics), names(evaluation$metrics))
  differ <- purrr::keep(common, \(key) {
    !isTRUE(all.equal(metrics[[key]], evaluation$metrics[[key]]))
  })
  if (length(differ) > 0) {
    warning(
      "metrics contradicts metrics.json for ",
      paste(differ, collapse = ", "),
      ": the values of metrics.json are recorded.",
      call. = FALSE
    )
  }
  #        The metrics read, then those of the script that the file does not
  #        have: each metric once.
  metrics <- c(
    evaluation$metrics,
    metrics[setdiff(names(metrics), names(evaluation$metrics))]
  )

  #    5e. Record. iwalk() calls the function once per element of the list,
  #        with its value and its name (the key in MLflow).
  #        The five choices of the script and the counts of step 1 go first
  #        in params, so that the same iwalk() records them. The readings go
  #        last: card_* for MODEL_CARD.md, the entries of hyper for
  #        train_info.json, and train_hashid with the tags. For a missing or
  #        unread file, card$params (or train_info$params) is NULL: c() adds
  #        nothing.
  #        compact() then removes NULL parameters (detector or config not
  #        given, cutoff = NULL for a split without cutoff): MLflow would
  #        record them as "NA".
  params <- c(choices, sizes, params, card$params, train_info$params)
  tags <- c(tags, train_info$tags)
  params <- purrr::compact(params)
  purrr::iwalk(params, \(value, key) mlflow::mlflow_log_param(key, value))
  purrr::iwalk(tags, \(value, key) mlflow::mlflow_set_tag(key, value))

  #    5f. The metrics, all in one call: about 70 per metrics.json, one call
  #        each would take time. mlflow_log_batch() takes a table with
  #        columns key, value, step and timestamp (in milliseconds), without
  #        NA. step = 0: one value per metric, not a curve.
  #        Result: one row per metric, for example
  #        key = "test_ap50", value = 0.42. Without metrics, nothing is sent.
  if (length(metrics) > 0) {
    metrics_table <- data.frame(
      key = names(metrics),
      value = unlist(metrics, use.names = FALSE),
      step = 0,
      timestamp = round(as.numeric(Sys.time()) * 1000)
    )
    mlflow::mlflow_log_batch(metrics = metrics_table)
  }

  # 6. The small text files of output_dir, as artifacts, without absolute
  #    paths (a path can hold a user name, and only exists on one computer).
  #    6a. The .md, .json, .yaml and .pipe files at the root of output_dir,
  #        and the metrics.json files read at step 5a (the source of the
  #        metrics). No other file of the subfolders: they only hold
  #        evaluation outputs (images, detections).
  #        Result: a vector of paths relative to output_dir, maybe empty.
  text_files <- c(
    list.files(output_dir, pattern = "\\.(md|json|yaml|pipe)$"),
    evaluation$files
  )

  #    6b. Each file cleaned by clean_paths(), written under the same path in
  #        a temporary folder (deleted when the function exits): the files of
  #        output_dir never change, and metrics.json keeps its folder
  #        (model_evaluation/test/), so that the validation and test files
  #        do not overwrite each other. Then the whole folder is sent in one
  #        call: the R client runs the mlflow command of Python for each
  #        call, 5 to 7 s each (measured on 20/10/2026).
  #        Without any file, nothing is sent.
  if (length(text_files) > 0) {
    clean_dir <- withr::local_tempdir()
    purrr::walk(text_files, \(file) {
      target <- file.path(clean_dir, file)
      # The folder of the file (clean_dir itself for a file of the root,
      # which already exists: no warning).
      dir.create(dirname(target), recursive = TRUE, showWarnings = FALSE)
      lines <- clean_paths(readLines(file.path(output_dir, file), warn = FALSE))
      writeLines(lines, target)
    })
    mlflow::mlflow_log_artifact(clean_dir)
  }

  # 7. The fingerprint of each model file of output_dir, as a tag. The model
  #    itself is not sent (670 MB for netharn): the fingerprint is enough to
  #    tell, later, whether a file is the model of this run.
  #    7a. The .zip, .pth, .ckpt and .pt files at the root of output_dir.
  #        Result: a vector of full paths, maybe empty.
  model_files <- list.files(
    output_dir,
    pattern = "\\.(zip|pth|ckpt|pt)$",
    full.names = TRUE
  )

  #    7b. Their MD5 fingerprints, named md5_<file name>: one tag per file,
  #        so that no file has to be chosen as "the" model.
  #        Result: c(md5_trained_detector.zip = "458d5f...", ...).
  #        Without any model file, nothing is done: paste0("md5_",
  #        character(0)) gives "md5_" (one element, not zero), and naming
  #        zero fingerprints with it fails.
  if (length(model_files) > 0) {
    model_md5 <- tools::md5sum(model_files)
    names(model_md5) <- paste0("md5_", basename(model_files))
    purrr::iwalk(model_md5, \(value, key) mlflow::mlflow_set_tag(key, value))
  }

  status <- "FINISHED"
  invisible(run$run_uuid)
}
