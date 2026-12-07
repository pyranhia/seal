# =============================================================================
# check_leakage(): is a unit on several sides of a split?
# =============================================================================
# Reads the output of make_split(). For each level named in units, counts
# the units present on more than one side. 0 is expected for the unit of the
# split and every finer level: anything else is leakage. Also gives the
# composition of each side, species by species.

# ---- Units on several sides, for one level -------------------------------------
# det: the output of make_split(). unit: the name of one column of det.
#' @noRd
count_shared <- function(det, unit) {
  # 1. Number of sides of each unit. A video without detection has no track
  #    and no cluster (NA): left out, or all the NA of the split would make
  #    one unit, on several sides.
  sides <- det[!is.na(det[[unit]]), ] |>
    dplyr::group_by(dplyr::across(dplyr::all_of(unit))) |>
    dplyr::summarise(n_sides = dplyr::n_distinct(side)) |>
    dplyr::ungroup()

  # 2. One row for this level: number of units, and of units on more than
  #    one side. sum() of TRUE/FALSE counts the TRUE.
  tibble::tibble(
    unit = unit,
    n_units = nrow(sides),
    n_shared = sum(sides$n_sides > 1)
  )
}

#' Check that no unit sits on several sides of a split
#'
#' For each level named in `units`, counts the units present on more than
#' one side (train, validation, test). 0 is expected for the unit of the
#' split and every finer level. Also gives the composition of each side:
#' the number and share of the detections of each species.
#'
#' @param det The detections with their column `side`, from [make_split()].
#'   Columns used: `side`, `video`, `track_id`, `species` and the columns
#'   named in `units`. A video without detection (row with `species` set to
#'   `NA`, see [make_split()]) counts as a unit of its station, never as a
#'   track or a cluster, nor in the composition of its side.
#' @param units The levels to check, as a character vector. Each is a column
#'   name of `det` (for example `"cluster_id"` or `"station"`), or `"track"`,
#'   built by the function from `video` and `track_id` (the same `track_id`
#'   in two videos is two tracks). The function stops if a level is not a
#'   column of `det`, naming it.
#'
#' @return A list with `shared`: a tibble with one row per level and the
#'   columns `unit`, `n_units` (number of units) and `n_shared` (number of
#'   units on more than one side); and `species`: a tibble with one row per
#'   side and species, the columns `side`, `species`, `n` (number of
#'   detections, 0 when the species is absent from the side) and `pct`
#'   (share of the detections of the side, in %), sorted by side then
#'   species.
#' @export
check_leakage <- function(det, units) {
  # 0. Stop if a unit is not a column of det. "track" is added at step 1, so
  #    it is not missing. Without this check, the error comes from inside
  #    count_shared() and does not name the column.
  #    Result: character(0) in the usual case, else for example "station".
  missing_units <- setdiff(units, c("track", names(det)))
  if (length(missing_units) > 0) {
    stop(
      "units names columns that det does not have: ",
      paste(missing_units, collapse = ", "),
      ". cluster_id is added by build_clusters(), the other units by ",
      "join_metadata().",
      call. = FALSE
    )
  }

  # 1. The track key: the same track_id in two videos is two tracks.
  #    str_c() gives NA when track_id is NA (a video without detection).
  d <- det |>
    dplyr::mutate(track = stringr::str_c(video, " ", track_id))

  # 2. One row per level, stacked.
  shared <- units |>
    purrr::map(\(unit) count_shared(d, unit)) |>
    purrr::list_rbind()

  # 3. Number of detections of each species on each side. complete() adds
  #    the missing pairs with n = 0: a species absent from a side shows.
  #    The rows with species NA are videos without detection, not
  #    detections: left out.
  counts <- det |>
    dplyr::filter(!is.na(species)) |>
    dplyr::count(side, species) |>
    tidyr::complete(side, species, fill = list(n = 0L))

  # 4. Share of each species in its side, in %.
  species <- counts |>
    dplyr::group_by(side) |>
    dplyr::mutate(pct = 100 * n / sum(n)) |>
    dplyr::ungroup()

  list(shared = shared, species = species)
}
