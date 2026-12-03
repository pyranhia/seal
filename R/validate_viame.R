# =============================================================================
# validate_viame(): check the content of a VIAME export
# =============================================================================
# read_viame_csv() checks the FORM of each line (number of fields, numbers,
# image_id) and sets aside the lines it cannot read. validate_viame() checks
# the MEANING of the lines that were read: a box with no area, a duplicated
# row... It flags them, it never removes them.
#
# One small internal function per rule, named check_<rule>(). Each one returns
# the flagged items, always with the same columns (see flag_rows()): one row
# per flagged item.

# ---- Common format of the flagged items --------------------------------------
# Keeps the columns that locate a detection (file, line, video, track_id,
# frame_id) and adds the rule name and an optional detail text. Every check_*()
# function ends with it, so that their results can be stacked with bind_rows().
# No level here: validate_viame() takes it from viame_rules, the only place
# where the level of a rule is written.
#' @noRd
flag_rows <- function(d, rule, detail = NA_character_) {
  d |>
    dplyr::transmute(
      rule = rule,
      file,
      line,
      video,
      track_id,
      frame_id,
      detail = detail
    )
}

# ---- Rule degenerate_box (error) ---------------------------------------------
# Image coordinates start at the top-left corner and the vertical axis goes
# down. A real box has some width (bb_right > bb_left) and some height
# (bb_bottom > bb_top). Otherwise it has no area: VIAME cannot train on it.
# `<=` and not `<`: a box of zero width or height is degenerate too.
#' @noRd
check_degenerate_box <- function(det) {
  det |>
    dplyr::filter(bb_right <= bb_left | bb_bottom <= bb_top) |>
    flag_rows("degenerate_box")
}

# ---- Rule duplicate_row (error) ----------------------------------------------
# On a given frame, a track has only one box: the key of a detection is
# (video, track_id, frame_id). Only the EXTRA rows are flagged: within each
# key, row_number() numbers the rows 1, 2, 3...; the first one is legitimate,
# the others (row_number() > 1) are too many.
#' @noRd
check_duplicate_row <- function(det) {
  det |>
    dplyr::group_by(video, track_id, frame_id) |>
    dplyr::filter(dplyr::row_number() > 1) |>
    dplyr::ungroup() |>
    flag_rows("duplicate_row")
}

# ---- Rule score_out_of_range (error) -----------------------------------------
# confidence and the score of every species,score pair must be in [0, 1].
# detections keeps only the main species of each line: the other pairs are
# only in pairs. So two sources of bad lines:
#   - bad_confidence: lines of det with confidence outside [0, 1];
#   - bad_score: lines of det that have at least one bad pair. semi_join()
#     keeps the rows of det that have a match in bad_pairs (same file and
#     line), without adding any column.
# union() puts both together and keeps each line once: a line bad on both
# sides (confidence AND score) is flagged once.
#' @noRd
check_score_out_of_range <- function(det, pairs) {
  bad_confidence <- det |>
    dplyr::filter(confidence < 0 | confidence > 1)
  bad_pairs <- pairs |>
    dplyr::filter(score < 0 | score > 1)
  bad_score <- det |>
    dplyr::semi_join(bad_pairs, by = c("file", "line"))
  dplyr::union(bad_confidence, bad_score) |>
    flag_rows("score_out_of_range")
}

# ---- Rule frame_time_mismatch (error) ----------------------------------------
# In a video, a frame has ONE timestamp, and the timestamp grows when the frame
# moves forward. The rule is about frames: key (video, frame_id).
#' @noRd
check_frame_time_mismatch <- function(det) {
  # 0. Lines without a timestamp ("image" form) are not checked: an image name
  #    holds no time. With no timestamp at all, stop here with no flagged row:
  #    summarise() on an empty grouped table would still run min() once on an
  #    empty vector, and min() warns.
  stamped <- det |> dplyr::filter(!is.na(timestamp_us))
  if (nrow(stamped) == 0) {
    return(flag_rows(stamped, "frame_time_mismatch"))
  }

  # 1. One row per frame: its number of distinct timestamps and its time (the
  #    smallest one, when there are several).
  frames <- stamped |>
    dplyr::group_by(video, frame_id) |>
    dplyr::summarise(
      n_stamps = dplyr::n_distinct(timestamp_us),
      time_us = min(timestamp_us),
      .groups = "drop"
    )

  # 2. Within each video, frames in order: step = time of this frame minus
  #    time of the previous one. The first frame of a video has no previous
  #    one: step is NA. Without group_by(video), the first frame of a video
  #    would be compared to the last frame of the previous video.
  frames_step <- frames |>
    dplyr::arrange(video, frame_id) |>
    dplyr::group_by(video) |>
    dplyr::mutate(step = time_us - dplyr::lag(time_us)) |>
    dplyr::ungroup()

  # 3. Bad frames: several timestamps, or a time that does not grow (the LATER
  #    frame is flagged). !is.na(step): a first frame is never bad by its step.
  bad_frames <- frames_step |>
    dplyr::filter(n_stamps > 1 | (!is.na(step) & step <= 0))

  # 4. Back to the lines of the file: semi_join() keeps the lines of the bad
  #    frames, slice(1) keeps the first line of each frame.
  det |>
    dplyr::semi_join(bad_frames, by = c("video", "frame_id")) |>
    dplyr::group_by(video, frame_id) |>
    dplyr::slice(1) |>
    dplyr::ungroup() |>
    flag_rows("frame_time_mismatch")
}

# ---- Rule single_frame_track (warning) ---------------------------------------
# A track follows one fish over several frames. A track seen on one frame only
# is suspicious (a reflection, a particle) but can be legitimate (a fish
# crossing fast): a warning, not an error.
# The key of a track is (video, track_id). We count DISTINCT frames with
# n_distinct(): two rows on the same frame are one frame.
# The rule is about tracks: slice(1) keeps one row per track, its first line.
#' @noRd
check_single_frame_track <- function(det) {
  det |>
    dplyr::group_by(video, track_id) |>
    dplyr::filter(dplyr::n_distinct(frame_id) == 1) |>
    dplyr::slice(1) |>
    dplyr::ungroup() |>
    flag_rows("single_frame_track")
}

# ---- Rule unknown_species (warning) ------------------------------------------
# The main species of a line (the pair with the highest score, column
# `species` of det) must be in expected_species. Otherwise it is often a typo.
# A warning: the species may be right and only missing from the list.
#' @noRd
check_unknown_species <- function(det, expected_species) {
  # 1. Lines whose main species is not in the list. A line without any pair
  #    has species NA: it has no species to check.
  bad_lines <- det |>
    dplyr::filter(!is.na(species), !species %in% expected_species)

  # 2. The rule is about tracks, key (video, track_id): slice(1) keeps the
  #    first faulty line of each track.
  bad_tracks <- bad_lines |>
    dplyr::group_by(video, track_id) |>
    dplyr::slice(1) |>
    dplyr::ungroup()

  # 3. detail gives the species. It is computed here, from the column of
  #    bad_tracks: inside flag_rows(), `species` would not be found.
  flag_rows(
    bad_tracks,
    "unknown_species",
    detail = stringr::str_c("species: ", bad_tracks$species)
  )
}

# ---- Rule mixed_species_track (warning) --------------------------------------
# A track follows one fish, so one species. If the main species changes from
# one line to another of the same track, it is often an annotation mistake.
# A warning: it can also be a fish identified better further on.
#' @noRd
check_mixed_species_track <- function(det) {
  # 1. One row per track, key (video, track_id): its number of distinct main
  #    species, and their list in order of appearance (unique() keeps the
  #    first occurrence of each). Lines without any pair (species NA) are left
  #    out: NA is not a species.
  track_species <- det |>
    dplyr::filter(!is.na(species)) |>
    dplyr::group_by(video, track_id) |>
    dplyr::summarise(
      n_species = dplyr::n_distinct(species),
      species_list = stringr::str_flatten(unique(species), ", "),
      .groups = "drop"
    )

  # 2. Bad tracks: more than one species.
  bad_tracks <- track_species |>
    dplyr::filter(n_species > 1)

  # 3. Back to the lines of the file: inner_join() keeps the lines of the bad
  #    tracks and adds their species_list; slice(1) keeps the first line of
  #    each track.
  first_lines <- det |>
    dplyr::inner_join(bad_tracks, by = c("video", "track_id")) |>
    dplyr::group_by(video, track_id) |>
    dplyr::slice(1) |>
    dplyr::ungroup()

  # 4. detail lists the species. Computed here, from the column of
  #    first_lines: inside flag_rows(), species_list would not be found.
  flag_rows(
    first_lines,
    "mixed_species_track",
    detail = stringr::str_c("species: ", first_lines$species_list)
  )
}

# ---- Rule out_of_image (info) ------------------------------------------------
# Image coordinates start at 0, in the top-left corner. A negative coordinate
# means the box goes past the left or top edge: it happens when a fish leaves
# the frame. It is legitimate, so the line is only flagged, as "info".
# The CSV does not hold the image size: past the right or bottom edge cannot
# be checked. `< 0` and not `<= 0`: 0 is inside the image.
#' @noRd
check_out_of_image <- function(det) {
  det |>
    dplyr::filter(bb_left < 0 | bb_top < 0 | bb_right < 0 | bb_bottom < 0) |>
    flag_rows("out_of_image")
}

# ---- The rules, in a fixed order ---------------------------------------------
# One row per rule: its name, level, a short description and the unit of what
# it counts (lines of the file, or tracks). This table is the skeleton of
# report: a rule is listed here even when it finds nothing.
#' @noRd
# fmt: skip
viame_rules <- tibble::tribble(
  ~rule,                  ~level,     ~description,                                            ~unit,
  "field_count",          "error",    "wrong number of fields (9, then species,score pairs)",  "lines",
  "non_numeric",          "error",    "non-numeric field",                                     "lines",
  "bad_image_id",         "error",    "unexpected image_id form",                              "lines",
  "degenerate_box",       "error",    "box with no area (right <= left or bottom <= top)",     "lines",
  "duplicate_row",        "error",    "extra rows with the same (video, track_id, frame_id)",  "lines",
  "score_out_of_range",   "error",    "confidence or a species score outside [0, 1]",          "lines",
  "frame_time_mismatch",  "error",    "frame with several timestamps, or time not growing",    "frames",
  "unknown_species",      "warning",  "main species not in the expected list",                 "tracks",
  "single_frame_track",   "warning",  "track seen on one frame only",                          "tracks",
  "mixed_species_track",  "warning",  "several main species in one track",                     "tracks",
  "out_of_image",         "info",     "negative coordinate (box past the left or top edge)",   "lines"
)

# ---- validate_viame(), the rules put together --------------------------------

#' Validate a VIAME export
#'
#' Checks the content of a VIAME export read by [read_viame_csv()]. Faulty
#' items are flagged, never removed.
#'
#' @param x The result of [read_viame_csv()].
#' @param expected_species A character vector of the expected species, in
#'   practice `read_labels(path)$name`. `NULL` (the default): rule
#'   `unknown_species` is not checked.
#'
#' @return A list with:
#'   * `report`: a tibble with one row per rule and the columns `rule`,
#'     `level`, `description`, `unit` and `n` (number of flagged items, 0 when
#'     none, `NA` when the rule was not checked);
#'   * `details`: a tibble with one row per flagged item and the columns
#'     `rule`, `level`, `file`, `line`, `video`, `track_id`, `frame_id` and
#'     `detail`.
#' @export
validate_viame <- function(x, expected_species = NULL) {
  det <- x$detections

  details <- dplyr::bind_rows(
    check_degenerate_box(det),
    check_duplicate_row(det),
    check_score_out_of_range(det, x$pairs),
    check_frame_time_mismatch(det),
    # Without a list, unknown_species is not checked: `if` without `else`
    # gives NULL, and bind_rows() ignores NULL.
    if (!is.null(expected_species)) {
      check_unknown_species(det, expected_species)
    },
    check_single_frame_track(det),
    check_mixed_species_track(det),
    check_out_of_image(det),
    # Reading rules (field_count, non_numeric, bad_image_id): already found by
    # read_viame_csv(), copied as they are. x$problems has no video, track_id
    # or frame_id: bind_rows() fills them with NA.
    x$problems
  ) |>
    # The level of each rule comes from viame_rules only, never from the
    # checks: select(-level) drops the level of x$problems, left_join() takes
    # the level from viame_rules, relocate() puts it back after `rule`.
    dplyr::select(-level) |>
    dplyr::left_join(dplyr::select(viame_rules, rule, level), by = "rule") |>
    dplyr::relocate(level, .after = rule)

  # report: count the flagged items per rule, then join the counts to the fixed
  # table of rules. A rule with no flagged item gets NA from left_join():
  # coalesce() turns it into 0.
  counts <- dplyr::count(details, rule)
  report <- viame_rules |>
    dplyr::left_join(counts, by = "rule") |>
    dplyr::mutate(n = dplyr::coalesce(n, 0L))

  # A rule that was not checked gets NA, not 0: NA means "not checked", 0
  # means "checked, nothing found". Without a list of expected species,
  # unknown_species is not checked.
  if (is.null(expected_species)) {
    report <- report |>
      dplyr::mutate(
        n = dplyr::if_else(rule == "unknown_species", NA_integer_, n)
      )
  }

  list(report = report, details = details)
}
