# =============================================================================
# check_metadata(): the folders that miss a required metadata
# =============================================================================

#' List the folders that miss a required metadata
#'
#' Gives each file the metadata of its folder, then lists, for each folder,
#' the required metadata that are empty. A folder with no row in `meta` misses
#' all of them. Only the folders that hold files are checked.
#'
#' @param files The inventory of the files, from [inventory_files()], with a
#'   column `path` relative to the inventoried folder.
#' @param meta The metadata table, one row per folder, with a column `folder`
#'   written as in the paths of `files`.
#' @param required Names of the columns of `meta` that every file must have,
#'   e.g. `c("station", "vessel")`.
#'
#' @return A tibble with one row per folder and per missing metadata:
#'   * `folder`: the folder, as in the paths of `files`;
#'   * `metadata`: name of the missing metadata, one of `required`.
#'
#'   Folders in the order of `files`, then metadata in the order of
#'   `required`. No row when nothing is missing.
#' @export
check_metadata <- function(files, meta, required) {
  # In the package, dplyr and tidyr functions are written with their prefix
  # (dplyr::mutate(), tidyr::pivot_longer()): the package does not attach them.

  # 1. Folder of each file: the part of the path before the last "/".
  #    Result: one row per file (467 in dive_like), with a new column
  #    folder, e.g. "A_species_merlu" for "A_species_merlu/A_species_merlu.csv".
  files_folders <- files |>
    dplyr::select(path) |>
    dplyr::mutate(folder = dirname(path))

  # 2. Each file gets the row of its folder. A folder with no row in meta gets
  #    NA in every column of meta.
  #    Result: still one row per file (467), plus the columns of meta
  #    (station, vessel, date). The files of B_empty and A_station_cap_sardine
  #    (row written A_station_cap_Sardine) have NA in all three.
  files_meta <- files_folders |>
    dplyr::left_join(meta, by = "folder")

  # 3. One row per file and per required metadata. The values are turned into
  #    text first: one column cannot hold text and dates together.
  #    Result: with required = c("station", "vessel"), 2 rows per file
  #    (934): a column metadata ("station" or "vessel") and a column value
  #    (its value, NA when empty).
  long <- files_meta |>
    dplyr::select(path, folder, dplyr::all_of(required)) |>
    dplyr::mutate(dplyr::across(dplyr::all_of(required), as.character)) |>
    tidyr::pivot_longer(dplyr::all_of(required), names_to = "metadata")

  # 4. Only the empty cells, then one row per folder and per metadata: the
  #    files of a folder share its row of meta, so they miss the same ones.
  #    Result: 19 rows in dive_like, 9 with metadata "station" and 10 with
  #    "vessel".
  long |>
    dplyr::filter(is.na(value)) |>
    dplyr::distinct(folder, metadata)
}
