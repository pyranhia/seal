# =============================================================================
# dataset_fingerprint(): one fingerprint for the files VIAME receives
# =============================================================================

#' Fingerprint a folder of training files
#'
#' Computes one MD5 fingerprint for all the files of a folder (and its
#' subfolders): the image lists, truth files and `labels.txt` given to VIAME.
#' Two runs with the same fingerprint were trained on the same files.
#'
#' The lists written by [write_viame_lists()] (`*_list.txt`, `*_truth.txt`)
#' hold absolute paths, which depend on the machine that runs VIAME. In these
#' lists, each path counts only by its folder and file name (`A/a1.jpg`),
#' whatever its separator: the same split written for two machines gives the
#' same fingerprint. An image that changes side, folder or name still changes
#' it. Two folders with the same name under different parents cannot be told
#' apart.
#'
#' @param dir Path of the folder.
#'
#' @return A string of 32 hexadecimal characters.
#' @export
dataset_fingerprint <- function(dir) {
  # 1. Paths of the files, relative to `dir`. Sorted with method = "radix",
  #    which ignores the locale: same order on every machine.
  files <- sort(list.files(dir, recursive = TRUE), method = "radix")

  # 2. One MD5 fingerprint per file, computed on its content.
  hashes <- unname(tools::md5sum(file.path(dir, files)))

  # 3. The lists of write_viame_lists(): fingerprint computed on the short
  #    paths instead (folder and file name), not on the machine's paths.
  is_list <- grepl("_(list|truth)\\.txt$", basename(files))
  hashes[is_list] <- purrr::map_chr(
    file.path(dir, files[is_list]),
    list_fingerprint
  )

  # 4. One line per file, "path fingerprint", joined into one text.
  entries <- stringr::str_flatten(stringr::str_c(files, " ", hashes), "\n")

  # 5. The fingerprint of this text. bytes = needs R >= 4.5.0.
  tools::md5sum(bytes = charToRaw(entries))
}

# list_fingerprint(file): MD5 fingerprint of a list of paths, each path cut
# to its folder and file name ("A/a1.jpg"), with "/" or "\\" as separator.
# Internal, used by dataset_fingerprint().
list_fingerprint <- function(file) {
  parts <- stringr::str_split(readr::read_lines(file), "[/\\\\]")
  short <- purrr::map_chr(parts, \(p) {
    stringr::str_flatten(utils::tail(p, 2), "/")
  })
  tools::md5sum(bytes = charToRaw(stringr::str_flatten(short, "\n")))
}
