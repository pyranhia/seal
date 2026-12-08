# =============================================================================
# truncate_train(): cap the number of train images of the too common species
# =============================================================================

#' Cap the train images of the too common species
#'
#' Removes images of the train of a split, so that no species keeps much more
#' than `cap` images. Works by image, never by detection nor by track: an
#' image keeps all its detections or loses them all.
#'
#' A species with more than `cap` images in train keeps one image in `k`,
#' `k = ceiling(n_images / cap)`, in each video, in the order of the frames,
#' the first one included. Only the images with a single species can be
#' removed: an image with a species under the cap, or with two species, is
#' always kept, and does not count in the one in `k`. The cap is a target,
#' not a guarantee: count the images after the call.
#'
#' Validation and test are not touched, nor the rows with `species` `NA`
#' (videos without detection). The images without annotation are not in
#' `det`: the function does not cap them.
#'
#' @param det A split: the output of [make_split()] (columns `video`,
#'   `frame_id`, `species`, `side`). An image is a (`video`, `frame_id`)
#'   couple.
#' @param cap Target number of train images per species, chosen by looking
#'   at the counts.
#'
#' @return `det` without the removed train images (same order for the rows
#'   that stay).
#' @export
truncate_train <- function(det, cap) {
  # 1. One row per train image and per species, with the number of species
  #    of the image.
  images_species <- det |>
    dplyr::filter(side == "train", !is.na(species)) |>
    dplyr::distinct(video, frame_id, species) |>
    dplyr::add_count(video, frame_id, name = "n_species")

  # 2. The species above the cap, and their step k.
  k_species <- images_species |>
    dplyr::count(species, name = "n_images") |>
    dplyr::filter(n_images > cap) |>
    dplyr::mutate(k = ceiling(n_images / cap))

  # 3. The images to remove: single-species images of these species, all but
  #    one in k in each video, in the order of the frames.
  removed <- images_species |>
    dplyr::filter(n_species == 1) |>
    dplyr::inner_join(k_species, by = "species") |>
    dplyr::arrange(video, frame_id) |>
    dplyr::group_by(video, species) |>
    dplyr::filter((dplyr::row_number() - 1) %% k != 0) |>
    dplyr::ungroup() |>
    dplyr::mutate(side = "train")

  # 4. Remove their rows, in train only.
  det |>
    dplyr::anti_join(removed, by = c("side", "video", "frame_id"))
}
