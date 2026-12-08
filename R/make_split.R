# =============================================================================
# make_split(): split the detections into train, validation and test, by unit
# =============================================================================
# The unit (split_unit) is what is drawn. Every detection of a unit goes to
# the same side: the side of its unit.

# ---- Stratum of each unit: its dominant species --------------------------------
# One row per unit, with its stratum: the species with the most detections in
# the unit. On a tie, alphabetical order decides. arrange() sorts text in the
# "C" locale: capitals come before lower case ("Cod" before "bass").
# A row with species NA is a video without detection, added by the script from
# the metadata table. It does not count in the dominant species. A unit with
# no detection at all gets the stratum "none".
#' @noRd
unit_stratum <- function(det, split_unit) {
  # 1. Number of detections of each species in each unit, without the rows
  #    of empty videos.
  counts <- det |>
    dplyr::filter(!is.na(species)) |>
    dplyr::count(dplyr::across(dplyr::all_of(c(split_unit, "species"))))

  # 2. In each unit, most detections first, then alphabetical order: the
  #    first row is the stratum.
  strata <- counts |>
    dplyr::group_by(dplyr::across(dplyr::all_of(split_unit))) |>
    dplyr::arrange(dplyr::desc(n), species, .by_group = TRUE) |>
    dplyr::slice_head(n = 1) |>
    dplyr::ungroup() |>
    dplyr::select(dplyr::all_of(split_unit), stratum = species)

  # 3. Every unit, with "none" for the units without detection. Sorted by
  #    unit, as group_by() did: the order of the units feeds the draw, so the
  #    same seed gives the same split as before on data without empty units.
  det |>
    dplyr::distinct(dplyr::across(dplyr::all_of(split_unit))) |>
    dplyr::left_join(strata, by = split_unit) |>
    dplyr::mutate(stratum = dplyr::coalesce(stratum, "none")) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(split_unit)))
}

# ---- Sides by random draw ------------------------------------------------------
# One row per unit, with its stratum and its side, drawn stratum by stratum.
# The arguments are those of make_split(). The seed is set by make_split().
#' @noRd
draw_sides <- function(
  det,
  split_unit,
  prop_test,
  prop_val,
  test_units,
  val_units
) {
  # 1. Check the imposed units. A unit that is not in det (a typo) would be
  #    ignored without notice, and a unit in both lists has no side.
  #    setdiff(a, b): the elements of a not in b; intersect(a, b): the
  #    elements in both.
  #    test_col, val_col: the columns of test_units and val_units. With one
  #    unit, both are split_unit. Nested (two columns), test_units are
  #    vessels (first column) and val_units stations (second column).
  nested <- length(split_unit) == 2
  test_col <- split_unit[1]
  val_col <- split_unit[length(split_unit)]
  unknown_test <- setdiff(test_units, det[[test_col]])
  if (length(unknown_test) > 0) {
    stop(
      "Unknown unit(s) in test_units: ",
      stringr::str_flatten(unknown_test, ", "),
      call. = FALSE
    )
  }
  unknown_val <- setdiff(val_units, det[[val_col]])
  if (length(unknown_val) > 0) {
    stop(
      "Unknown unit(s) in val_units: ",
      stringr::str_flatten(unknown_val, ", "),
      call. = FALSE
    )
  }
  #    Nested, the two lists do not hold the same things (vessels, then
  #    stations): the contradiction is a station of val_units whose
  #    vessel is in test_units. on_test_vessels: the stations of the
  #    vessels imposed in test.
  if (nested) {
    on_test_vessels <- det[[val_col]][det[[test_col]] %in% test_units]
    contradictions <- intersect(val_units, on_test_vessels)
    if (length(contradictions) > 0) {
      stop(
        "Station(s) in val_units on a vessel of test_units: ",
        stringr::str_flatten(contradictions, ", "),
        call. = FALSE
      )
    }
  } else {
    in_both <- intersect(test_units, val_units)
    if (length(in_both) > 0) {
      stop(
        "Unit(s) in both test_units and val_units: ",
        stringr::str_flatten(in_both, ", "),
        call. = FALSE
      )
    }
  }

  # 2. Nested split: the test is drawn by vessel, without strata (too few
  #    vessels): round(prop_test * number of vessels) places. The imposed
  #    vessels take their places first, the draw completes among the others
  #    (max(..., 0): the imposed ones can go beyond the share). All these
  #    vessels become imposed test units: all their stations go to test.
  #    The draw of stations below then only fills validation (prop_test
  #    set to 0). The vessel of a station imposed in validation is not
  #    drawn: its stations would all go to test.
  #    sample.int() draws positions: sample() on a single number n would
  #    draw in 1:n.
  if (nested) {
    vessels <- unique(det[[test_col]])
    val_vessels <- unique(det[[test_col]][det[[val_col]] %in% val_units])
    free_vessels <- setdiff(vessels, c(test_units, val_vessels))
    n_draw <- max(round(prop_test * length(vessels)) - length(test_units), 0)
    # Setting aside the vessels of val_units can leave fewer vessels than
    # places: stop with a clear message (sample.int() would give an obscure
    # one).
    if (n_draw > length(free_vessels)) {
      stop(
        "Test needs ",
        n_draw,
        " vessel(s) to draw, only ",
        length(free_vessels),
        " left: the vessels of val_units are set aside.",
        call. = FALSE
      )
    }
    drawn <- free_vessels[sample.int(length(free_vessels), n_draw)]
    test_units <- c(test_units, drawn)
    prop_test <- 0
  }

  # 3. One row per unit, with its stratum (its dominant species) and its
  #    imposed side: "test", "validation", or NA for a free unit (case_when()
  #    gives NA when no condition is TRUE). With one unit, test_col and
  #    val_col are both split_unit. Nested, a unit is a station: it is in
  #    test when its vessel is in test_units.
  units <- unit_stratum(det, split_unit)
  units <- units |>
    dplyr::mutate(
      imposed = dplyr::case_when(
        units[[test_col]] %in% test_units ~ "test",
        units[[val_col]] %in% val_units ~ "validation"
      )
    )

  # 4. Places left to draw in each stratum: inside group_by(), n() is the
  #    number of units of the stratum. The imposed units take their places
  #    first; max(..., 0) because they can go beyond the share.
  units <- units |>
    dplyr::group_by(stratum) |>
    dplyr::mutate(
      n_test = max(
        round(prop_test * dplyr::n()) - sum(imposed == "test", na.rm = TRUE),
        0
      ),
      n_val = max(
        round(prop_val * dplyr::n()) -
          sum(imposed == "validation", na.rm = TRUE),
        0
      )
    ) |>
    dplyr::ungroup()

  #    Nested, the places of validation are a share of all the stations,
  #    test included: with a big vessel in test, they can be more than the
  #    stations left. asked: the places of all strata; left: the stations
  #    not in test (%in% gives FALSE on NA, so free units count).
  if (nested) {
    asked <- units |>
      dplyr::count(stratum) |>
      dplyr::mutate(places = round(prop_val * n)) |>
      dplyr::pull(places) |>
      sum()
    left <- sum(!units$imposed %in% "test")
    if (asked > left) {
      stop(
        "Validation asks for ",
        asked,
        " station(s), only ",
        left,
        " left outside the test vessels.",
        call. = FALSE
      )
    }
  }

  # 5. One random queue per stratum for the free units: group_by(stratum,
  #    imposed) puts them in their own group (imposed is NA). The first
  #    places go to test, the next ones to validation, the rest to train.
  #    Imposed units keep their side: case_when() keeps the first condition
  #    that is TRUE.
  units <- units |>
    dplyr::group_by(stratum, imposed) |>
    dplyr::mutate(position = sample.int(dplyr::n())) |>
    dplyr::ungroup() |>
    dplyr::mutate(
      side = dplyr::case_when(
        !is.na(imposed) ~ imposed,
        position <= n_test ~ "test",
        position <= n_test + n_val ~ "validation",
        .default = "train"
      )
    ) |>
    dplyr::select(-imposed, -n_test, -n_val, -position)

  units
}

# ---- Sides by time cutoff ------------------------------------------------------
# One row per unit, with its stratum and its side, given by its dates: nothing
# is drawn. One cutoff: train, then test. Two cutoffs: train, validation, test.
# A unit can have several dates (a station over several days), as long as a
# cutoff does not fall between them.
#' @noRd
cutoff_sides <- function(det, split_unit, cutoff) {
  # 0. A missing date has no side: NA >= cutoff gives NA, case_when() takes
  #    it as FALSE and the row would go to train without notice. Stop and
  #    name the units with a missing date.
  no_date <- unique(det[[split_unit]][is.na(det$date)])
  if (length(no_date) > 0) {
    stop(
      "Missing date(s) in unit(s): ",
      stringr::str_flatten(no_date, ", "),
      call. = FALSE
    )
  }

  # 1. Side of each (unit, date): from the last cutoff on (>=), test; from the
  #    first on, validation; before, train. case_when() keeps the first
  #    condition that is TRUE. With one cutoff, min() and max() are the same
  #    date: no validation. The order of the two dates does not matter.
  date_sides <- det |>
    dplyr::distinct(dplyr::across(dplyr::all_of(c(split_unit, "date")))) |>
    dplyr::mutate(
      side = dplyr::case_when(
        date >= max(cutoff) ~ "test",
        date >= min(cutoff) ~ "validation",
        .default = "train"
      )
    )

  # 2. One row per (unit, side): a unit with two rows is cut by a cutoff, its
  #    detections would go to two sides. Stop and name it.
  unit_sides <- date_sides |>
    dplyr::distinct(dplyr::across(dplyr::all_of(c(split_unit, "side"))))
  cut_units <- unit_sides |>
    dplyr::count(dplyr::across(dplyr::all_of(split_unit))) |>
    dplyr::filter(n > 1)
  if (nrow(cut_units) > 0) {
    stop(
      "Unit(s) cut by a cutoff: ",
      stringr::str_flatten(cut_units[[split_unit]], ", "),
      call. = FALSE
    )
  }

  # 3. One row per unit, with its stratum and its side.
  unit_stratum(det, split_unit) |>
    dplyr::left_join(unit_sides, by = split_unit)
}


#' Split the detections into train, validation and test, by unit
#'
#' Draws the units at random, stratum by stratum: in each stratum, a share
#' `prop_test` of the units goes to test, a share `prop_val` to validation,
#' the rest to train. The stratum of a unit is its dominant species (the
#' species with the most detections in it; on a tie, the first in
#' alphabetical order). Units can also be imposed in test or validation:
#' they count in the share, and the draw completes. Every detection follows
#' its unit. Stops when train or test is empty, or validation when
#' `prop_val > 0`. Warns when a stratum sits whole on one side (a rare
#' species with no place in test, for example), and names it.
#'
#' The cluster is the floor of the split: `make_split()` stops when a
#' cluster sits in several units, and names it. A video belongs to a single
#' station, so a station or a vessel never cuts a cluster: the stop
#' catches a failed join of the metadata, or a free column finer than the
#' video.
#'
#' A video without any detection is not in the VIAME CSV: add it to `det`
#' from the metadata table, as one row with `species` and `cluster_id` set
#' to `NA` ([dplyr::anti_join()], then [dplyr::bind_rows()]). Split by
#' station, vessel, free column or date: a unit without detection is drawn
#' like the others, in the stratum `"none"`, and its empty videos follow it.
#' Split by cluster: the empty videos are not drawn, they go to train (a
#' cluster split spreads a video over the sides).
#'
#' @param det The detections, one row per detection, with the column named
#'   in `split_unit` and the columns `species`, `video` and `cluster_id`
#'   (from [build_clusters()]). Plus one row per video without detection,
#'   with `species` set to `NA`.
#' @param split_unit The unit to draw: the name of a column of `det`
#'   (`"cluster_id"`, `"station"`, `"vessel"`...), or two names for a
#'   nested split (`c("vessel", "station")`): whole vessels in test, drawn
#'   without strata, then stations of the other vessels in validation,
#'   stratified.
#' @param prop_test Share of the units of each stratum drawn for test,
#'   rounded to a number of units with [round()]. With few units per
#'   stratum, the real share can be far from `prop_test`. Nested: share of
#'   the vessels. Refused with `cutoff`.
#' @param prop_val Share of the units drawn for validation, rounded the same
#'   way. `0` (the default) gives two sides only: train and test. Nested:
#'   share of all the stations. Refused with `cutoff`.
#' @param test_units,val_units Units imposed in test or in validation: values
#'   of the `split_unit` column. They count in the share of their stratum,
#'   and the draw completes the places left. They always go to their side,
#'   even beyond the share (a rare species with no place in test, for
#'   example). With `prop_test = 0` and `test_units`, only the imposed
#'   units go to test: a test fully chosen by hand (same for validation).
#'   Nested: `test_units` are vessels, `val_units` stations; the vessel of
#'   a station in `val_units` is not drawn for test.
#'   Not for extending an existing split: the old train units are not
#'   imposed, so one of them can be drawn for test. To extend a split by
#'   video, station or vessel, call `make_split()` on the new units only
#'   ([dplyr::anti_join()] with the old sides), then [dplyr::bind_rows()]
#'   with the old split. A split by cluster is not extended: [build_clusters()]
#'   renumbers the clusters, so the split is made again.
#' @param cutoff One or two dates (class `Date`) for a time split: nothing
#'   is drawn, each unit goes to the side of its date, from column `date` of
#'   `det`. One cutoff: before it, train; from it on (`>=`), test. Two
#'   cutoffs, in any order: before the first, train; from the first on,
#'   validation; from the second on, test. Text is refused, for `cutoff` and
#'   for column `date`: convert it with [as.Date()], with `format` for a date
#'   written another way. Stops when a date is missing
#'   (`NA`), and names its units. Nothing is drawn, so `prop_test`,
#'   `prop_val` and `seed` stop the function when they are written in the
#'   call, even `prop_test` and `prop_val` with their default value.
#'   `test_units`, `val_units` and a nested `split_unit` cannot be used with
#'   it either.
#' @param seed Seed of the random draw: the same call on the same data gives
#'   the same split. No default, like `split_unit`: the seed of the draw is
#'   written in the script, and forgetting it stops the function. It only
#'   applies inside the function: the random state of the session is
#'   restored on exit. Refused with `cutoff`.
#'
#' @return `det` unchanged (same rows, same order), with a column `side`:
#'   `"train"`, `"validation"` or `"test"`.
#' @export
make_split <- function(
  det,
  split_unit,
  prop_test = 0.2,
  prop_val = 0,
  test_units = NULL,
  val_units = NULL,
  cutoff = NULL,
  seed
) {
  # Random draw only (no cutoff): seed has no default, so that the seed of
  # the draw is written in the script. Forgetting it stops here, with a
  # message that names it, rather than with R's "argument missing" later.
  # The seed only holds until the function exits (withr), so that the random
  # draws of the rest of the script are not fixed without notice.
  if (is.null(cutoff)) {
    if (missing(seed)) {
      stop(
        "seed has no default: write it in the call (seed = 1, for example), ",
        "so that the draw can be repeated.",
        call. = FALSE
      )
    }
    withr::local_seed(seed)
  }

  # 0. One column, or two for a nested split. With three or more, the split
  #    would not be nested: the combination of columns would become the unit,
  #    and a vessel could land on two sides without notice.
  if (length(split_unit) > 2) {
    stop(
      "split_unit takes one or two column names, not ",
      length(split_unit),
      ".",
      call. = FALSE
    )
  }

  #    Required columns: without them, dplyr stops deep inside an internal
  #    function, with an obscure message. Name them all at once (a forgotten
  #    join_metadata() removes the unit column and date together).
  required <- c(
    "video",
    "cluster_id",
    "species",
    split_unit,
    if (!is.null(cutoff)) "date"
  )
  missing_cols <- setdiff(required, names(det))
  if (length(missing_cols) > 0) {
    stop(
      "Missing column(s) in det: ",
      stringr::str_flatten(missing_cols, ", "),
      call. = FALSE
    )
  }

  #    Split by cluster: a video without detection (row with species NA,
  #    added from the metadata table) has no cluster. It is not drawn: it
  #    goes to train, since a cluster split spreads a video over the sides
  #    (decision of 02/12/2026). Set aside here, back at step 5. det_all
  #    keeps every row, for the output.
  det_all <- det
  empty_video <- identical(split_unit, "cluster_id") & is.na(det$species)
  det <- det[!empty_video, ]

  #    A missing unit value (NA) would be drawn as one more unit: all the
  #    detections without a unit would go to the same side together. Stop
  #    and name the videos, where the metadata must be fixed. Nested, both
  #    columns are checked.
  for (col in split_unit) {
    no_unit <- unique(det$video[is.na(det[[col]])])
    if (length(no_unit) > 0) {
      stop(
        "Missing value(s) in ",
        col,
        " for video(s): ",
        stringr::str_flatten(no_unit, ", "),
        call. = FALSE
      )
    }
  }

  # 1. Floor: a cluster (key video, cluster_id) must sit in a single unit,
  #    or it could go half in train, half in test. distinct() keeps one row
  #    per (cluster, unit value); a cluster with more than one row sits in
  #    several units. With correct metadata it never happens for a station
  #    or a vessel (a video belongs to a single station): it catches a
  #    failed join, or a free column finer than the video.
  cut_clusters <- det |>
    dplyr::distinct(dplyr::across(dplyr::all_of(
      c("video", "cluster_id", split_unit)
    ))) |>
    dplyr::count(video, cluster_id) |>
    dplyr::filter(n > 1)
  if (nrow(cut_clusters) > 0) {
    stop(
      "Cluster(s) cut between several units: ",
      stringr::str_flatten(cut_clusters$cluster_id, ", "),
      call. = FALSE
    )
  }

  # 2. One row per unit, with its stratum and its side: by time cutoff when
  #    cutoff is given, by random draw otherwise.
  units <- if (is.null(cutoff)) {
    draw_sides(det, split_unit, prop_test, prop_val, test_units, val_units)
  } else {
    # With a cutoff, the date gives the side: an imposed unit would
    # contradict it. Stop rather than ignore the lists without notice.
    if (!is.null(test_units) || !is.null(val_units)) {
      stop(
        "test_units and val_units cannot be used with cutoff.",
        call. = FALSE
      )
    }
    # With a cutoff, nothing is drawn: prop_test, prop_val and seed have no
    # effect. Stop when one of them is written in the call (prop_test and
    # prop_val even with their default value), so that the user does not
    # believe in a share or a draw.
    if (!missing(seed) || !missing(prop_test) || !missing(prop_val)) {
      stop(
        "prop_test, prop_val and seed are not used with cutoff: the date gives the side.",
        call. = FALSE
      )
    }
    # With a nested split_unit, the date is read per station: the stations
    # of one vessel could fall on both sides of the cutoff, and the vessel
    # would be cut without notice.
    if (length(split_unit) == 2) {
      stop(
        "cutoff cannot be used with a nested split_unit.",
        call. = FALSE
      )
    }
    # Only the first and the last cutoffs are read (min(), max()): a third
    # one would be ignored without notice.
    if (length(cutoff) > 2) {
      stop(
        "cutoff takes one or two dates, not ",
        length(cutoff),
        ".",
        call. = FALSE
      )
    }
    # Dates as text are compared after a silent as.Date(): "01/09/2020" is
    # read as year 1. Only accept the class Date, for cutoff and for the
    # date column of det. how_to: how to convert, in both messages.
    how_to <- paste0(
      ': use as.Date("2020-09-01"), or ',
      'as.Date("01/09/2020", format = "%d/%m/%Y").'
    )
    if (!inherits(cutoff, "Date")) {
      stop("cutoff must be a Date", how_to, call. = FALSE)
    }
    if (!inherits(det$date, "Date")) {
      stop("Column date must be a Date", how_to, call. = FALSE)
    }
    cutoff_sides(det, split_unit, cutoff)
  }

  # 3. Stop when a side is empty: the split would be useless. Validation only
  #    counts when it was asked for: prop_val > 0 for the draw, two cutoffs
  #    for a time split (prop_val is not used there). setdiff() keeps the
  #    expected sides that no unit got. hint: what to check, draw or cutoff.
  with_val <- if (is.null(cutoff)) prop_val > 0 else length(cutoff) == 2
  expected_sides <- c("train", if (with_val) "validation", "test")
  empty_sides <- setdiff(expected_sides, units$side)
  if (length(empty_sides) > 0) {
    hint <- if (is.null(cutoff)) {
      paste0(
        "Each side gets round(prop * n) units: check prop_test and ",
        "prop_val against the number of units."
      )
    } else {
      "Check the cutoff dates against the dates of the units."
    }
    stop(
      "Empty side(s): ",
      stringr::str_flatten(empty_sides, ", "),
      ". ",
      hint,
      call. = FALSE
    )
  }

  # 4. Warn when a stratum sits whole on one side: the model would never be
  #    trained, or never evaluated, on that species. distinct() keeps one row
  #    per (stratum, side): a stratum with a single row is on a single side.
  single_side <- units |>
    dplyr::distinct(stratum, side) |>
    dplyr::group_by(stratum) |>
    dplyr::filter(dplyr::n() == 1) |>
    dplyr::ungroup()
  if (nrow(single_side) > 0) {
    warning(
      "Stratum on a single side: ",
      stringr::str_flatten(
        paste0(single_side$stratum, " (", single_side$side, ")"),
        ", "
      ),
      call. = FALSE
    )
  }

  # 5. Each detection takes the side of its unit. left_join() keeps the rows
  #    of det in their order, and each unit appears once in units: no row is
  #    duplicated. The stratum was only needed for the draw and the warning.
  #    The empty videos set aside in a split by cluster go to train.
  units <- dplyr::select(units, -stratum)
  dplyr::left_join(det_all, units, by = split_unit) |>
    dplyr::mutate(side = dplyr::if_else(empty_video, "train", side))
}
