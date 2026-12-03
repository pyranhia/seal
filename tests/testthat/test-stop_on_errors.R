# =============================================================================
# stop_on_errors(): stop a script when validate_viame() found errors
# =============================================================================
# stop_on_errors() reads the report of validate_viame(): one row per rule, with
# its level (error, warning, info), the unit of what it counts and n, the
# number of flagged items. The reports below are written by hand: only the
# columns read by stop_on_errors() are there.

# ---- Stop on the error rules that found something ------------------------------
# Two error rules found something: the function stops and names both, with
# their count and unit, in the order of the report.
#   rule                level    n
#   degenerate_box      error    1    -> named
#   duplicate_row       error    2    -> named
#   score_out_of_range  error    0    -> found nothing: not named
test_that("stop_on_errors: stop on the error rules that found something", {
  # fmt: skip
  report <- tibble::tribble(
    ~rule,                ~level,  ~unit,   ~n,
    "degenerate_box",     "error", "lines", 1L,
    "duplicate_row",      "error", "lines", 2L,
    "score_out_of_range", "error", "lines", 0L
  )
  expect_error(
    stop_on_errors(list(report = report)),
    "Rule(s) with errors: degenerate_box (1 lines), duplicate_row (2 lines)",
    fixed = TRUE
  )
})

# ---- Warnings, infos and rules not checked pass ----------------------------------
# Only errors stop the script. A warning or an info that found something
# passes, and so does a rule not checked (n = NA: unknown_species without a
# list of expected species). An error rule that found nothing passes too.
#   rule                level    n
#   degenerate_box      error    0    -> found nothing
#   unknown_species     warning  NA   -> not checked
#   single_frame_track  warning  5    -> warning: passes
#   out_of_image        info     3    -> info: passes
test_that("stop_on_errors: warnings, infos and rules not checked pass", {
  # fmt: skip
  report <- tibble::tribble(
    ~rule,                ~level,    ~unit,    ~n,
    "degenerate_box",     "error",   "lines",  0L,
    "unknown_species",    "warning", "tracks", NA,
    "single_frame_track", "warning", "tracks", 5L,
    "out_of_image",       "info",    "lines",  3L
  )
  expect_no_error(stop_on_errors(list(report = report)))
})

# ---- Without errors, v comes back, invisibly ---------------------------------------
# stop_on_errors() sits in a pipe: read_viame_csv(path) |> validate_viame() |>
# stop_on_errors(). Without errors, it gives back v unchanged, so that the
# next step gets the result of validate_viame(). invisible(): typed alone in
# the console, the call prints nothing, instead of the whole list.
test_that("stop_on_errors: without errors, v comes back, invisibly", {
  # fmt: skip
  report <- tibble::tribble(
    ~rule,            ~level,  ~unit,   ~n,
    "degenerate_box", "error", "lines", 0L
  )
  v <- list(report = report)
  # expect_invisible() checks that nothing is printed, and gives back the
  # value of the call.
  out <- expect_invisible(stop_on_errors(v))
  expect_identical(out, v)
})
