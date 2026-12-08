# =============================================================================
# find_duplicate_images(): the images present more than once in a folder
# =============================================================================

#' Find the images present more than once
#'
#' Computes the MD5 fingerprint of each file of an inventory and returns the
#' files whose content is also in another file, whatever their name or folder.
#' Two copies of one image can otherwise end up on two sides of the split.
#'
#' @param files The files to compare: the output of [inventory_files()],
#'   usually filtered on the extension of the images (column `path`, relative
#'   to `dir`).
#' @param dir The folder given to [inventory_files()].
#'
#' @return `files` restricted to the files that have at least one copy, with
#'   a column `md5` (their fingerprint). The copies of one image are side by
#'   side: rows sorted by `md5`, then `path`. No row when there is no copy.
#' @export
find_duplicate_images <- function(files, dir) {
  # 1. The fingerprint of each file. md5sum() needs the full path, and names
  #    its result with it: unname() keeps the values only.
  with_md5 <- files |>
    dplyr::mutate(md5 = unname(tools::md5sum(file.path(dir, path))))

  # 2. md5sum() gives NA for a file it does not find: stop, otherwise all
  #    the NA would look like copies of each other.
  not_found <- with_md5 |> dplyr::filter(is.na(md5))
  if (nrow(not_found) > 0) {
    stop(
      "File(s) not found in dir: ",
      stringr::str_flatten(not_found$path, ", "),
      call. = FALSE
    )
  }

  # 3. Keep the fingerprints seen more than once, copies side by side.
  with_md5 |>
    dplyr::group_by(md5) |>
    dplyr::filter(dplyr::n() > 1) |>
    dplyr::ungroup() |>
    dplyr::arrange(md5, path)
}
