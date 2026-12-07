# =============================================================================
# measure_leakage(): how much leaks between train and test, unit by unit
# =============================================================================
# For each unit (detection, track, cluster, station...), draw a random split
# of the units, then look at the test detections:
#   pct_shared_images: % whose image (video, frame_id) is also in train;
#   pct_shared_tracks: % whose track (video, track_id) is also in train;
#   pct_shared_videos: % whose video is also in train. Neighbouring frames of
#     a video are near copies: same video on both sides is leakage too.

# ---- One split at one unit, and its measures ---------------------------------
# d: the detections with the columns detection, track and image added by
# measure_leakage(). unit: the name of the column to split on.
#' @noRd
split_leakage <- function(d, unit, prop_test) {
  # 1. Draw the test units: a share prop_test of the units, at least one.
  #    sample.int() draws positions, then we take the units at those
  #    positions. sample(all_units, n) would be a trap: with a single numeric
  #    unit, 5 for example, sample(5, 1) draws from 1:5.
  all_units <- unique(d[[unit]])
  n_test <- max(1, round(prop_test * length(all_units)))
  test_units <- all_units[sample.int(length(all_units), n_test)]

  # 2. Each detection follows its unit: test or train.
  is_test <- d[[unit]] %in% test_units
  test <- dplyr::filter(d, is_test)
  train <- dplyr::filter(d, !is_test)

  # 3. The measures, on the test detections. mean() of TRUE/FALSE gives the
  #    share of TRUE. An empty train shares nothing: %in% gives FALSE.
  tibble::tibble(
    unit = unit,
    n_units = length(all_units),
    pct_test = 100 * nrow(test) / nrow(d),
    pct_shared_images = 100 * mean(test$image %in% train$image),
    pct_shared_tracks = 100 * mean(test$track %in% train$track),
    pct_shared_videos = 100 * mean(test$video %in% train$video)
  )
}

#' Measure leakage between train and test, unit by unit
#'
#' For each unit, draws one random split of the units into train and test,
#' then measures how many test detections share their image, their track or
#' their video with train.
#'
#' @param det The detections, `x$detections` from [read_viame_csv()], with
#'   the unit columns already joined (for example `cluster_id` from
#'   [build_clusters()], or a station column from the metadata). Columns
#'   used: `video`, `track_id`, `frame_id` and the columns named in `units`.
#' @param units The units to compare: names of columns of `det`, plus
#'   `"detection"` (one unit per row) and `"track"` (`video` and `track_id`
#'   together), added by the function.
#' @param prop_test Share of the units drawn for test, at least one unit.
#' @param seed Seed of the random draw, set again before each unit: a unit
#'   gives the same result alone or with other units. It only applies inside
#'   the function: the random state of the session is restored on exit.
#'
#' @return A tibble with one row per unit and the columns `unit`, `n_units`,
#'   `pct_test` (share of the detections in test, in %), `pct_shared_images`,
#'   `pct_shared_tracks` and `pct_shared_videos` (shares of the test
#'   detections, in %).
#' @export
measure_leakage <- function(
  det,
  units = c("detection", "track", "cluster_id"),
  prop_test = 0.2,
  seed = 1
) {
  # 0. Stop if a unit is not a column of det. "detection" and "track" are
  #    added at step 1, so they are not missing. Without this check, the
  #    error comes from sample.int() and does not name the column.
  #    Result: character(0) in the usual case, else for example "cluster_id"
  #    (measure_leakage(det) before build_clusters()).
  missing_units <- setdiff(units, c("detection", "track", names(det)))
  if (length(missing_units) > 0) {
    stop(
      "units names columns that det does not have: ",
      paste(missing_units, collapse = ", "),
      ". cluster_id is added by build_clusters(), the other units by ",
      "join_metadata().",
      call. = FALSE
    )
  }

  # 1. The columns the measures need: one unit per detection, the track key
  #    (the same track_id in two videos is two tracks) and the image key.
  d <- det |>
    dplyr::mutate(
      detection = dplyr::row_number(),
      track = stringr::str_c(video, " ", track_id),
      image = stringr::str_c(video, " ", frame_id)
    )

  # 2. One split and one row of measures per unit, stacked. The seed is set
  #    again before each unit: a unit gives the same draw alone or after
  #    other units. with_seed() restores the random state of the session
  #    after each draw, so the draws of the rest of the script are not fixed
  #    without notice.
  units |>
    purrr::map(
      \(unit) withr::with_seed(seed, split_leakage(d, unit, prop_test))
    ) |>
    purrr::list_rbind()
}
