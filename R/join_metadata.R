# =============================================================================
# join_metadata(): add the metadata of each video to its detections
# =============================================================================

#' Add the metadata of each video to its detections
#'
#' Joins `meta` to `det` by the column `video`. The other columns of `meta`
#' (vessel, station, date...) are added as they are. Stops when a video of
#' `det` has no row in `meta`, or several, and names it. A message names the videos of
#' `meta` missing from `det`: often the other half of a typo.
#'
#' @param det The detections, with a column `video`.
#' @param meta The metadata, one row per video, with a column `video` written
#'   as in `det`.
#'
#' @return `det` with the columns of `meta` added: same rows, same order.
#' @export
join_metadata <- function(det, meta) {
  # 1. Videos of meta missing from det: no harm to the split, but often the
  #    other half of a typo ("v2" in meta, "V2" in det). Before the stop of
  #    step 2, so that both halves show.
  no_det <- setdiff(meta$video, det$video)
  if (length(no_det) > 0) {
    message(
      "Video(s) of meta not in det: ",
      stringr::str_flatten(no_det, ", ")
    )
  }

  # 2. Videos of det missing from meta. Without this stop, left_join() would
  #    give them NA in every column of meta, with no warning.
  no_meta <- setdiff(det$video, meta$video)
  if (length(no_meta) > 0) {
    stop(
      "Video(s) without metadata: ",
      stringr::str_flatten(no_meta, ", "),
      call. = FALSE
    )
  }

  # 3. Videos with several rows in meta. Without this stop, left_join() would
  #    copy their detections, once per row. duplicated() is TRUE for each
  #    repeat: unique() names a video written three times only once.
  several <- unique(meta$video[duplicated(meta$video)])
  if (length(several) > 0) {
    stop(
      "Video(s) with several rows in meta: ",
      stringr::str_flatten(several, ", "),
      call. = FALSE
    )
  }

  # 4. The join.
  dplyr::left_join(det, meta, by = "video")
}
