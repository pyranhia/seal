# =============================================================================
# read_labels(): read a VIAME labels.txt
# =============================================================================
# Format (README of the VIAME training examples):
#   * one category per line;
#   * several names on a line are synonyms; the first one is the output label;
#   * spaces outside quotes separate the names;
#   * a name with spaces is written between single or double quotes;
#   * a quote inside a name is written \" (the doubled form "" of the README
#     is not supported: a species name with a quote is very unlikely);
#   * # starts a comment, except between quotes.

# ---- Step 1: split one line into names ---------------------------------------
# scan() (base R) splits a text into words. It already knows the rules above:
#   quote = "\"'"      : single and double quotes protect spaces;
#   comment.char = "#" : the rest of the line is ignored, except between quotes;
#   what = ""          : every word is read as text.
# A blank or comment-only line gives character(0).
#
# With an unclosed quote, scan() only gives a warning and goes on. Here it
# becomes an error, with the line number so the file is easy to fix.
#' @noRd
split_label_line <- function(line, line_number) {
  tryCatch(
    scan(
      text = line,
      what = "",
      quote = "\"'",
      comment.char = "#",
      quiet = TRUE
    ),
    warning = function(w) {
      stop(
        "labels.txt line ",
        line_number,
        ": ",
        conditionMessage(w),
        call. = FALSE
      )
    }
  )
}

# ---- Step 2: read_labels(), one row per name ---------------------------------

#' Read a VIAME labels.txt
#'
#' Reads a VIAME `labels.txt`: one category per line, synonyms on the same
#' line, the first name being the output label. Names with spaces are written
#' between quotes; `#` starts a comment outside quotes.
#'
#' @param path Path to the `labels.txt` file.
#'
#' @return A tibble with one row per name:
#'   * `name`: the name as written in the file;
#'   * `label`: the output label of its line (the first name of the line);
#'   * `line`: the line number in the file.
#'
#'   Comments and blank lines give no row. An unclosed quote is an error.
#' @export
read_labels <- function(path) {
  lines <- readr::read_lines(path)

  # One row per line of the file, with its names in a list-column.
  # imap() gives each line and its position: the position is the line number.
  # Lines with no name (blank, comment only) are removed; the line numbers
  # stay those of the file.
  classes <- tibble::tibble(
    line = seq_along(lines),
    words = purrr::imap(lines, split_label_line)
  ) |>
    dplyr::filter(lengths(words) > 0)

  # No name at all: return an empty table with the right column types.
  # (unnest_longer() on an empty list-column cannot guess that names are text,
  # and would return a logical column.)
  if (nrow(classes) == 0) {
    return(tibble::tibble(
      name = character(),
      label = character(),
      line = integer()
    ))
  }

  classes |>
    # The output label is the first name of the line.
    dplyr::mutate(label = purrr::map_chr(words, 1)) |>
    # One row per name: a line with 2 names gives 2 rows, same label and line.
    tidyr::unnest_longer(words) |>
    dplyr::select(name = words, label, line)
}
