# =============================================================================
# stop_on_errors(): stop a script when validate_viame() found errors
# =============================================================================

#' Stop when a VIAME export has errors
#'
#' Reads the report of [validate_viame()] and stops when a rule of level
#' `error` found something. The stop names each of these rules, with its
#' count and unit.
#'
#' @param v The result of [validate_viame()].
#'
#' @return `v` unchanged, invisibly, when no error rule found anything: the
#'   function fits in a pipe after [validate_viame()].
#' @export
stop_on_errors <- function(v) {
  # 1. The error rules that found something.
  errors <- dplyr::filter(v$report, level == "error", n > 0)

  # 2. Stop, naming each of them: "duplicate_row (2 lines)".
  if (nrow(errors) > 0) {
    stop(
      "Rule(s) with errors: ",
      stringr::str_flatten(
        stringr::str_c(errors$rule, " (", errors$n, " ", errors$unit, ")"),
        ", "
      ),
      call. = FALSE
    )
  }

  # 3. No error: give back v unchanged, for the next step of a pipe.
  #    invisible(): typed alone in the console, the call prints nothing.
  invisible(v)
}
