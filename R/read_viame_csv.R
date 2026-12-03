# =============================================================================
# read_viame_csv(): read a VIAME CSV export
# =============================================================================
# The work is split into small internal steps, one per function below.

# ---- Step 1: raw lines --------------------------------------------------------
# One table row per line of the file, with its original line number. Comments
# ("#") and blank lines are kept and flagged, not removed: removing them would
# shift the line numbers, and a problem reported on "line 5" would no longer
# point to line 5 of the file.
# A line with only spaces counts as blank.
#' @noRd
read_raw_lines <- function(path) {
  # skip_empty_rows = FALSE is the default: blank lines are kept.
  raw_lines <- readr::read_lines(path)
  tibble::tibble(
    file = basename(path),
    line = seq_along(raw_lines),
    text = raw_lines
  ) |>
    dplyr::mutate(
      is_comment = stringr::str_starts(text, "#"),
      is_blank = stringr::str_trim(text) == ""
    )
}

# ---- Step 2: number of fields (rule field_count) ----------------------------
# A VIAME line has 9 fixed fields:
#   track_id, image_id, frame_id, bb_left, bb_top, bb_right, bb_bottom,
#   confidence, length_cm
# then species,score pairs: an EVEN number of extra fields. So a valid line
# always has an odd total: 9, 11, 13...
# The fields are counted, not read: number of fields = number of commas + 1.
# A trailing comma adds an empty last field, and it counts (otherwise a faulty
# line would pass for valid).
# After the pairs, optional attributes may follow (VIAME documentation,
# "Detection file formats"): one field each, starting with a keyword in
# parentheses, e.g. "(atr) userModified true". They are not pairs, so they are
# cut off before counting: only `fields_text`, the part of the line before the
# first ",(", is counted.

# Data lines only (no comment, no blank line), with their number of fields and
# whether that number is valid.
#' @noRd
count_fields <- function(raw) {
  raw |>
    dplyr::filter(!is_comment, !is_blank) |>
    dplyr::mutate(
      # Position of the first ",(" in the line: NA when there is no attribute.
      # [, "start"] keeps the start column of the matrix str_locate() returns.
      attr_start = stringr::str_locate(text, ",\\(")[, "start"],
      # The line without its attributes: the 9 fixed fields and the pairs.
      fields_text = dplyr::if_else(
        is.na(attr_start),
        text,
        stringr::str_sub(text, 1, attr_start - 1)
      ),
      # The attributes, kept as written (not interpreted): everything after
      # the first ",(". Several attributes stay together in one text:
      # "(atr) userModified true,(note) blurry".
      attributes = dplyr::if_else(
        is.na(attr_start),
        NA_character_,
        stringr::str_sub(text, attr_start + 1)
      ),
      n_fields = stringr::str_count(fields_text, ",") + 1,
      # %% is the remainder of the division: 0 means an even number
      valid_count = n_fields >= 9 & (n_fields - 9) %% 2 == 0
    )
}

# One problem row per line with a wrong number of fields. Every problem table
# has the same columns (file, line, rule, level, detail), so that the problems
# of all steps can be stacked.
#' @noRd
check_field_count <- function(data_lines) {
  data_lines |>
    dplyr::filter(!valid_count) |>
    dplyr::transmute(
      file,
      line,
      rule = "field_count",
      level = "error",
      detail = dplyr::if_else(
        n_fields < 9,
        stringr::str_c("fewer than 9 fields (", n_fields, ")"),
        stringr::str_c(
          n_fields,
          " fields: a species without score, or a missing or extra comma"
        )
      )
    )
}

# ---- Step 3a: split the fields and convert them to numbers -------------------
# The 8 fixed fields that must be numbers (all but image_id).
numeric_fields <- c(
  "track_id",
  "frame_id",
  "bb_left",
  "bb_top",
  "bb_right",
  "bb_bottom",
  "confidence",
  "length_cm"
)

# Cuts each well-formed line, without its attributes (`fields_text`), into 10
# pieces: the 9 fixed fields, then `rest`, which keeps everything after them as
# is ("merlu,1.0,raie,0.2"), or "" when there is no pair. 10 pieces because the
# number of pairs varies by line.
#' @noRd
split_fields <- function(well_formed) {
  field_names <- c(
    "track_id",
    "image_id",
    "frame_id",
    "bb_left",
    "bb_top",
    "bb_right",
    "bb_bottom",
    "confidence",
    "length_cm",
    "rest"
  )
  fields <- stringr::str_split_fixed(well_formed$fields_text, ",", n = 10)
  colnames(fields) <- field_names
  dplyr::bind_cols(
    dplyr::select(well_formed, file, line, n_fields, attributes),
    tibble::as_tibble(fields)
  ) |>
    dplyr::mutate(n_pairs = (n_fields - 9) / 2)
}

# Text to number. parse_double() gives NA (with a warning, silenced here) when
# the text is not a number: this NA is what check_non_numeric() looks for.
# as.numeric() removes the "problems" attribute that readr adds in that case.
#' @noRd
to_number <- function(x) {
  as.numeric(suppressWarnings(readr::parse_double(x)))
}

# ---- Step 3b: species/score pairs, and rule non_numeric ----------------------
# Pairs in long format: one row per pair.
#' @noRd
split_pairs <- function(parsed) {
  # 1. Lines with at least one pair. `rest` holds the pairs as text:
  #    "merlu,1.0,raie,0.2".
  with_pairs <- parsed |>
    dplyr::filter(n_pairs > 0) |>
    dplyr::select(file, line, rest)

  # 2. Cut `rest` into items, then sort them into species and scores. Each new
  #    column is a list: one vector per line.
  #    str_split() turns "merlu,1.0,raie,0.2" into
  #    c("merlu", "1.0", "raie", "0.2").
  #    f[c(TRUE, FALSE)] is recycled along f: it keeps items 1, 3, 5...
  #    (species); f[c(FALSE, TRUE)] keeps items 2, 4, 6... (scores).
  separated <- with_pairs |>
    dplyr::mutate(
      items = stringr::str_split(rest, ","),
      species = purrr::map(items, \(f) f[c(TRUE, FALSE)]),
      score = purrr::map(items, \(f) f[c(FALSE, TRUE)])
    )

  # 3. Long format: unnest() gives one row per pair. ptype fixes the column
  #    types: without it, a file with no pair at all gives columns of unknown
  #    type, and to_number() fails on them.
  long <- separated |>
    tidyr::unnest(
      c(species, score),
      ptype = list(species = character(), score = character())
    )

  # 4. Scores to numbers, and rank: the number of the pair within its line
  #    (1, 2...).
  long |>
    dplyr::mutate(score = to_number(score)) |>
    dplyr::group_by(file, line) |>
    dplyr::mutate(rank = dplyr::row_number()) |>
    dplyr::ungroup() |>
    dplyr::select(file, line, rank, species, score)
}

# One problem row per line where a fixed field OR a score is not a number.
# pivot_longer() turns the 8 numeric columns into rows, to know WHICH field is
# NA. group_by() + summarise() then give a single problem per line, listing
# all its faulty fields in `detail`.
#' @noRd
check_non_numeric <- function(parsed, pairs) {
  bad_fixed <- parsed |>
    dplyr::select(file, line, dplyr::all_of(numeric_fields)) |>
    tidyr::pivot_longer(dplyr::all_of(numeric_fields), names_to = "field") |>
    dplyr::filter(is.na(value)) |>
    dplyr::select(file, line, field)
  bad_score <- pairs |>
    dplyr::filter(is.na(score)) |>
    dplyr::distinct(file, line) |>
    dplyr::mutate(field = "score")
  dplyr::bind_rows(bad_fixed, bad_score) |>
    dplyr::group_by(file, line) |>
    dplyr::summarise(
      detail = stringr::str_c(
        "non-numeric field: ",
        stringr::str_flatten(field, ", ")
      ),
      .groups = "drop"
    ) |>
    dplyr::mutate(rule = "non_numeric", level = "error", .after = line)
}

# ---- Step 4a: form of image_id (rule bad_image_id) ---------------------------
# The 2nd column of the CSV (image_id) does not have the same form depending on
# the tool that wrote the file:
#   "data@": name.data@timestamp   original FishTrack23 files
#                                  e.g. "Bait_1.data@172401"
#   "image": image file name       DIVE export of an image sequence
#                                  e.g. "frame000002.png"
#   "time" : hh:mm:ss.ffffff       DIVE export of a video
#                                  e.g. "00:00:12.200000"
# Any other form gives NA: the line is then rejected by rule bad_image_id.
# Regular expressions: ^ and $ mark the start and end of the text, .+ is "at
# least one character", [0-9]+ is "at least one digit", \\. is a real dot,
# jpe?g accepts jpg and jpeg. Image extensions: the list of the VIAME
# documentation, in upper or lower case.
#' @noRd
image_id_form <- function(image_id) {
  image_pattern <- stringr::regex(
    "^.+\\.(jpe?g|png|tiff?|sgi|bmp|pgm)$",
    ignore_case = TRUE
  )
  dplyr::case_when(
    stringr::str_detect(image_id, "^.+\\.data@[0-9]+$") ~ "data@",
    stringr::str_detect(image_id, image_pattern) ~ "image",
    stringr::str_detect(image_id, "^[0-9]{2}:[0-9]{2}:[0-9]{2}\\.[0-9]+$") ~
      "time",
    .default = NA_character_
  )
}

# One problem row per line whose image_id has none of the three forms.
#' @noRd
check_image_id <- function(parsed) {
  parsed |>
    dplyr::filter(is.na(id_form)) |>
    dplyr::transmute(
      file,
      line,
      rule = "bad_image_id",
      level = "error",
      detail = stringr::str_c("unexpected image_id form: ", image_id)
    )
}

# ---- Step 4b: the detection table --------------------------------------------
# time_to_us("00:00:12.200000"): a "hh:mm:ss.ffffff" time ("time" form)
# converted to microseconds since the start of the video, here 12200000.
# Gives NA for any other form. round() removes floating-point leftovers
# (12.2 * 1e6 does not land exactly on an integer).
#' @noRd
time_to_us <- function(x) {
  parts <- stringr::str_match(x, "^([0-9]{2}):([0-9]{2}):([0-9]{2}\\.[0-9]+)$")
  hours <- readr::parse_double(parts[, 2])
  minutes <- readr::parse_double(parts[, 3])
  seconds <- readr::parse_double(parts[, 4])
  round((hours * 3600 + minutes * 60 + seconds) * 1e6)
}

# One row per kept line (no problem), with:
#   image_id     as written in the CSV: the same image copied in two folders
#                has the same image_id in both files.
#   video        "data@" form: the name is in image_id ("Bait_1.data@172401"
#                gives "Bait_1"); "image" and "time" forms: the CSV does not
#                contain it, so `file_video` is used.
#   timestamp_us "data@": the number after @; "time": converted by
#                time_to_us(); "image": NA (an image name holds no time).
#   length_cm    -1 means "no length" in VIAME: it becomes NA.
#   attributes   the attributes after the pairs, as text (from count_fields()).
#   species, score: the main species, i.e. the pair with the highest score,
#                the first one if tied. A line without any pair gets NA.
# Manual annotations have a single pair with score 1: the main species is then
# simply that species. The highest score only matters for model detections.
#' @noRd
build_detections <- function(kept, pairs, file_video) {
  detections <- kept |>
    dplyr::transmute(
      file,
      line,
      image_id,
      id_form,
      video = dplyr::if_else(
        id_form == "data@",
        stringr::str_remove(image_id, "\\.data@[0-9]+$"),
        file_video
      ),
      track_id,
      frame_id,
      timestamp_us = dplyr::case_when(
        id_form == "data@" ~
          readr::parse_double(stringr::str_extract(image_id, "[0-9]+$")),
        id_form == "time" ~ time_to_us(image_id),
        .default = NA_real_
      ),
      bb_left,
      bb_top,
      bb_right,
      bb_bottom,
      confidence,
      length_cm = dplyr::if_else(length_cm == -1, NA_real_, length_cm),
      n_pairs,
      attributes
    )

  # Main species: sort each line by decreasing score, then by rank, and keep
  # the first pair of each line (distinct() keeps the first occurrence).
  # Joined on file AND line: two files can both have a line 3.
  main <- pairs |>
    dplyr::arrange(file, line, dplyr::desc(score), rank) |>
    dplyr::distinct(file, line, .keep_all = TRUE) |>
    dplyr::select(file, line, species, score)
  dplyr::left_join(detections, main, by = c("file", "line"))
}

# ---- Step 5: read_viame_csv(), the steps put together ------------------------

#' Read a VIAME CSV export
#'
#' Reads one or several VIAME CSV files. Faulty lines do not stop the reading:
#' they are set aside in `problems`, with their line number in the file and the
#' rule they break (`field_count`, `non_numeric`, `bad_image_id`).
#'
#' @param path Path to a VIAME CSV file, or a vector of paths (the results are
#'   then stacked).
#' @param video Name of the video or image sequence, for the "image" and
#'   "time" forms of `image_id` (the CSV does not contain it). By default, the
#'   file name without its extension. Ignored for the "data@" form, which
#'   contains the name. Only with a single file.
#'
#' @return A list of four tibbles:
#'   * `detections`: one row per valid line, with `image_id` as written in the
#'     CSV, the main species and the attributes written after the pairs
#'     (`attributes`, as text, `NA` when the line has none), e.g.
#'     `"(atr) userModified true"`;
#'   * `pairs`: one row per species/score pair of the valid lines;
#'   * `problems`: one row per rejected line (file, line, rule, level, detail);
#'   * `summary`: one row per file, counting lines, comments, blank lines,
#'     data lines, discarded lines and detections.
#' @export
read_viame_csv <- function(path, video = NULL) {
  # Several files: read each one, then stack the tables.
  if (length(path) > 1) {
    if (!is.null(video)) {
      stop("`video` can only be used with a single file")
    }
    res <- purrr::map(path, read_viame_csv)
    return(list(
      detections = purrr::list_rbind(purrr::map(res, "detections")),
      pairs = purrr::list_rbind(purrr::map(res, "pairs")),
      problems = purrr::list_rbind(purrr::map(res, "problems")),
      summary = purrr::list_rbind(purrr::map(res, "summary"))
    ))
  }

  # Steps 1 and 2: raw lines, then data lines and their number of fields.
  raw <- read_raw_lines(path)
  data_lines <- count_fields(raw)

  # Step 3: split the well-formed lines, convert the numbers, read the pairs.
  # Step 4a: form of image_id.
  parsed <- data_lines |>
    dplyr::filter(valid_count) |>
    split_fields() |>
    dplyr::mutate(
      dplyr::across(dplyr::all_of(numeric_fields), to_number),
      id_form = image_id_form(image_id)
    )
  pairs <- split_pairs(parsed)

  # All the problems, stacked: they all have the same columns.
  problems <- dplyr::bind_rows(
    check_field_count(data_lines),
    check_non_numeric(parsed, pairs),
    check_image_id(parsed)
  )

  # Kept lines: the parsed lines without any problem.
  kept <- dplyr::anti_join(parsed, problems, by = c("file", "line"))
  pairs <- dplyr::semi_join(pairs, kept, by = c("file", "line"))

  # Step 4b: the detection table. Video name for the "image" and "time" forms:
  # the `video` argument, or the file name without its extension.
  file_video <- if (is.null(video)) {
    stringr::str_remove(basename(path), "\\.[^.]+$")
  } else {
    video
  }
  detections <- build_detections(kept, pairs, file_video)

  # Counts computed BEFORE tibble(): inside tibble(), a column defined earlier
  # hides the object of the same name. `nrow(data_lines)` written after the
  # `data_lines` column would take the column (a single number), not the table.
  n_data <- nrow(data_lines)
  n_detections <- nrow(detections)

  list(
    detections = detections,
    pairs = pairs,
    problems = problems,
    summary = tibble::tibble(
      file = basename(path),
      lines = nrow(raw),
      comments = sum(raw$is_comment),
      empty = sum(raw$is_blank),
      data_lines = n_data,
      discarded = n_data - n_detections,
      detections = n_detections
    )
  )
}
