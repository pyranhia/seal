# =============================================================================
# helper-setup.R: shared setup for all test files
# =============================================================================
# testthat runs every "helper*.R" file before the tests. The package functions
# are already loaded by testthat (devtools::test() or R CMD check): no source().

# dplyr verbs (filter, pull, arrange...) without the dplyr:: prefix in tests.
library(dplyr)

# write_tmp(lines): writes lines of text to a temporary file and returns its
# path. Lets a test use a small hand-written file without adding it to the
# package.
write_tmp <- function(lines, ext = "csv") {
  f <- tempfile(fileext = paste0(".", ext))
  readr::write_lines(lines, f)
  f
}

# validate_lines(lines): writes the lines to a temporary CSV, reads it with
# read_viame_csv() and validates it with validate_viame(). Returns the result
# of validate_viame(). `...` is passed to validate_viame() (for example
# expected_species).
validate_lines <- function(lines, ...) {
  validate_viame(read_viame_csv(write_tmp(lines)), ...)
}

# rule_lines(v, r): line numbers of the file flagged by rule `r` in `v` (the
# result of validate_viame()).
rule_lines <- function(v, r) {
  # dplyr:: prefix: the helper also works after devtools::load_all() alone.
  v$details |> dplyr::filter(rule == r) |> dplyr::pull(line)
}

# skip_if_no_mlflow(): skips the test when no MLflow server answers. The mlflow
# client reads the server address in the MLFLOW_TRACKING_URI variable. Without
# this variable, or with the server stopped, the MLflow tests are skipped
# (reported as "skipped", not as failures).
skip_if_no_mlflow <- function() {
  uri <- Sys.getenv("MLFLOW_TRACKING_URI")
  testthat::skip_if(uri == "", "MLFLOW_TRACKING_URI is not set")
  # A cheap request to the server: TRUE if it answers, FALSE if it fails.
  reachable <- tryCatch(
    {
      mlflow::mlflow_search_experiments()
      TRUE
    },
    error = \(e) FALSE
  )
  testthat::skip_if_not(reachable, paste("no MLflow server at", uri))
}

# make_netharn_output(): a fake netharn output folder, like an old VIAME
# version gives: a trained_detector.zip at the root, with train_info.json
# inside a folder whose name differs from the zip's. Built in a temporary
# folder, deleted when the calling test ends (env = parent.frame()). Returns
# the path of the output folder.
make_netharn_output <- function(env = parent.frame()) {
  output_dir <- withr::local_tempdir(.local_envir = env)

  # The inner folder, built next to the output folder, then zipped
  build_dir <- withr::local_tempdir(.local_envir = env)
  inner_dir <- file.path(build_dir, "deploy_fake_001")
  dir.create(inner_dir)
  file.copy(testthat::test_path("fixtures", "train_info.json"), inner_dir)

  # utils::zip() stores paths as given: run it from build_dir, so the zip
  # holds "deploy_fake_001/train_info.json" and not a full path.
  # flags = "-rq": whole folder, no message in the console.
  withr::with_dir(
    build_dir,
    utils::zip(
      file.path(output_dir, "trained_detector.zip"),
      "deploy_fake_001",
      flags = "-rq"
    )
  )
  output_dir
}

# add_metrics(): puts fixtures/metrics.json (the form written by viame score,
# values invented) in model_evaluation/<side>/ of an output folder, as VIAME
# does after a training with a test or validation list. Returns output_dir.
add_metrics <- function(output_dir, side = "test") {
  side_dir <- file.path(output_dir, "model_evaluation", side)
  dir.create(side_dir, recursive = TRUE)
  file.copy(testthat::test_path("fixtures", "metrics.json"), side_dir)
  output_dir
}
