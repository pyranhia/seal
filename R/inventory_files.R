# =============================================================================
# inventory_files(): the list of the files of a folder
# =============================================================================

#' List the files of a folder
#'
#' Lists all the files of a folder and its subfolders, one row per file. The
#' files are never opened: only their name and size are read.
#'
#' @param dir Path of the folder.
#'
#' @return A tibble with one row per file:
#'   * `path`: path relative to `dir`, e.g.
#'     `"A_station_cap_sardine/A_station_cap_sardine.csv"`;
#'   * `name`: file name, e.g. `"A_station_cap_sardine.csv"`;
#'   * `extension`: extension without the dot, e.g. `"csv"` (`""` when the
#'     file has none);
#'   * `size`: size in bytes.
#' @export
inventory_files <- function(dir) {
  # 1. Paths of the files, relative to `dir` (full.names = FALSE, the
  #    default), sub-folders included.
  paths <- list.files(dir, recursive = TRUE)

  # 2. One row per file. file.size() needs the full path: file.path() puts
  #    `dir` back in front of each relative path.
  tibble::tibble(
    path = paths,
    name = basename(paths),
    extension = tools::file_ext(paths),
    size = file.size(file.path(dir, paths))
  )
}
