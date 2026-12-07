# =============================================================================
# write_viame_lists(): the lists given to viame train
# =============================================================================

#' Write the image lists of a split for viame train
#'
#' For each side of the split, writes the list of its images (one absolute
#' path per line) and the truth list matched line by line. The script passes
#' them to `viame train`: `--input-list` and
#' `--input-truth` for train, `--validation-list` and `--validation-truth`,
#' `--test-list` and `--test-truth`. `labels.txt` is copied next to them, for
#' `--labels`.
#'
#' The truth of a train image is its original CSV: during training, VIAME
#' matches truth by image name. The truth of a validation or test image is a
#' CSV of its own, written in `truth_validation/<CSV name>/` or
#' `truth_test/<CSV name>/` of `dir`: the comment lines of the original CSV,
#' then the lines of this image only, with the 3rd column (frame number) set
#' to 0. VIAME's final evaluation matches truth by position in the list line,
#' and an image alone is frame 0. An empty image gets the comment lines only.
#' These folders are emptied at each call.
#'
#' Empty images (image files of a folder absent from its CSV) take the side
#' of their folder. A folder cut between sides (split by cluster) puts its
#' empty images in train, with a message. A folder without any detection
#' gets its side from its row in `det` with `image_id` set to `NA` (see
#' [make_split()]).
#'
#' Each image path is the folder of its CSV followed by its `image_id`: the
#' images are expected next to their CSV. Folders come in the order of
#' `csv_paths`, images sorted by name in each folder.
#'
#' The lists may be read by VIAME on another machine (a Windows tower, a
#' Linux cluster), where the images are mounted under another path. With
#' `path_from` and `path_to`, the start of each path written in the lists
#' (images and truth) is swapped: each path takes the first `path_from` it
#' starts with, as a whole folder name. The rest of the path takes the
#' separator of its `path_to`: `\` if `path_to` holds one, `/` otherwise.
#' The work on this machine (images found, CSVs read and written) keeps the
#' real paths. The function stops if a path is under no `path_from`, before
#' any list is written.
#'
#' @param det Detections with a `side` column (the result of [make_split()],
#'   after truncation of the train if any). Needs `file` and `image_id`, as
#'   given by [read_viame_csv()]. A row with `image_id` set to `NA` stands
#'   for a folder without detection: it needs `file` and `side` only.
#' @param csv_paths Paths of the original VIAME CSV files, the ones read by
#'   [read_viame_csv()]. Matched to `det` by file name.
#' @param labels Path of the `labels.txt` file.
#' @param dir Output folder, created if needed.
#' @param path_from,path_to Prefixes to swap in the paths written, as two
#'   vectors of the same length, matched one to one: `path_from` as seen on
#'   this machine, `path_to` as seen by the machine that runs VIAME. For
#'   instance `path_from = "/Volumes/nas"`, `path_to = "Z:\\nas"`. `NULL`
#'   (the default): the paths of this machine are written.
#'
#' @return The paths of the lists and of `labels.txt`, invisibly (not the
#'   CSVs per image).
#' @export
write_viame_lists <- function(
  det,
  csv_paths,
  labels,
  dir,
  path_from = NULL,
  path_to = NULL
) {
  # Stop if path_from and path_to cannot be matched one to one (one of them
  # missing, or two lengths).
  if (length(path_from) != length(path_to)) {
    stop("path_from and path_to must have the same length", call. = FALSE)
  }

  # 1. Each CSV and its folder, as absolute paths. `file` in det keeps only
  #    the name of the CSV: it is the key to find its path.
  csvs <- tibble::tibble(
    file = basename(csv_paths),
    csv = normalizePath(csv_paths, winslash = "/"),
    folder = dirname(csv)
  )

  # Stop if two CSV files have the same name: det could not tell them apart.
  same_name <- unique(csvs$file[duplicated(csvs$file)])
  if (length(same_name) > 0) {
    stop(
      "CSV files with the same name in csv_paths: ",
      stringr::str_flatten(same_name, ", "),
      call. = FALSE
    )
  }

  # Stop if a CSV of det is not in csv_paths: its folder is unknown. Checked
  # here, before the images: their path would be "NA/<image>".
  no_path <- setdiff(unique(det$file), csvs$file)
  if (length(no_path) > 0) {
    stop(
      "CSV file(s) of det not in csv_paths: ",
      stringr::str_flatten(no_path, ", "),
      call. = FALSE
    )
  }

  # 2. One row per image of det, with its side and its CSV. A row with
  #    image_id NA is a video without detection, added by the script from
  #    the metadata table: not an image, it only gives its folder a side
  #    (step 3).
  empty_folders <- det |>
    dplyr::filter(is.na(image_id)) |>
    dplyr::distinct(file, side)
  with_fish <- det |>
    dplyr::filter(!is.na(image_id)) |>
    dplyr::distinct(file, image_id, side) |>
    dplyr::left_join(csvs, by = "file")

  # Stop if an image of det is not next to its CSV: VIAME would not find it.
  not_found <- with_fish |>
    dplyr::filter(!file.exists(file.path(folder, image_id))) |>
    dplyr::distinct(file, image_id)
  if (nrow(not_found) > 0) {
    stop(
      "Image(s) of det not found next to their CSV: ",
      stringr::str_flatten(
        stringr::str_c(not_found$image_id, " (", not_found$file, ")"),
        ", "
      ),
      call. = FALSE
    )
  }

  # Stop if an image is on several sides: its fish would be both learned and
  # scored (leakage through the image itself).
  several_sides <- with_fish |>
    dplyr::count(file, image_id) |>
    dplyr::filter(n > 1)
  if (nrow(several_sides) > 0) {
    stop(
      "Image(s) on several sides: ",
      stringr::str_flatten(
        stringr::str_c(several_sides$image_id, " (", several_sides$file, ")"),
        ", "
      ),
      call. = FALSE
    )
  }

  # 3. Empty images: image files of a folder that are not in its original
  #    CSV. Not "not in det": an image removed from det by the truncation is
  #    still in the CSV, and must not come back without its boxes. Image
  #    extensions of VIAME, whatever the case.
  image_exts <- c("jpg", "jpeg", "tif", "tiff", "png", "sgi", "bmp", "pgm")
  in_csv <- read_viame_csv(csv_paths)$detections |>
    dplyr::distinct(file, image_id)
  on_disk <- csvs |>
    dplyr::mutate(image_id = purrr::map(folder, list.files)) |>
    tidyr::unnest(image_id) |>
    dplyr::filter(tolower(tools::file_ext(image_id)) %in% image_exts)
  not_in_csv <- dplyr::anti_join(on_disk, in_csv, by = c("file", "image_id"))

  # The sides of each folder, read in det (folders without detection
  # included). A folder on several sides (a split by cluster) puts its empty
  # images in train: in test, an empty image would have a near copy in
  # train, its neighbour in the same video. A message names the CSV and
  # counts them.
  folder_sides <- with_fish |>
    dplyr::distinct(file, side) |>
    dplyr::bind_rows(empty_folders) |>
    dplyr::distinct(file, side) |>
    dplyr::group_by(file) |>
    dplyr::mutate(n_sides = dplyr::n()) |>
    dplyr::ungroup()
  cut_files <- folder_sides |>
    dplyr::filter(n_sides > 1) |>
    dplyr::pull(file)
  to_train <- not_in_csv |>
    dplyr::filter(file %in% cut_files) |>
    dplyr::count(file)
  if (nrow(to_train) > 0) {
    message(
      "Empty image(s) put in train, their folder is on several sides: ",
      stringr::str_flatten(
        stringr::str_c(to_train$file, " (", to_train$n, ")"),
        ", "
      )
    )
  }

  # The other empty images take the side of their folder: one side per
  # folder, train for a cut folder.
  one_side <- folder_sides |>
    dplyr::mutate(side = dplyr::if_else(n_sides > 1, "train", side)) |>
    dplyr::distinct(file, side)
  empty <- dplyr::inner_join(not_in_csv, one_side, by = "file")

  # 4. All images with their absolute path. Folders in the order of
  #    csv_paths, then images sorted by name.
  images <- dplyr::bind_rows(with_fish, empty) |>
    dplyr::mutate(path = file.path(folder, image_id)) |>
    dplyr::arrange(match(file, csvs$file), image_id)

  # 5. The truth of each image. Train: its original CSV (VIAME matches truth
  #    by image name during training). Validation and test: its own CSV,
  #    truth_<side>/<CSV name>/<image name>.csv (the final evaluation matches
  #    truth by position in the list line, an image alone being frame 0).
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  dir <- normalizePath(dir, winslash = "/")
  images <- images |>
    dplyr::mutate(
      truth = dplyr::if_else(
        side == "train",
        csv,
        file.path(
          dir,
          paste0("truth_", side),
          tools::file_path_sans_ext(file),
          paste0(tools::file_path_sans_ext(image_id), ".csv")
        )
      )
    )

  # The paths written in the lists: those of this machine, or those of the
  # machine that runs VIAME. Computed before any file is written: a path
  # under no path_from stops here.
  images <- dplyr::mutate(images, list_path = path, list_truth = truth)
  if (length(path_from) > 0) {
    images <- images |>
      dplyr::mutate(
        list_path = swap_prefix(path, path_from, path_to),
        list_truth = swap_prefix(truth, path_from, path_to)
      )
  }

  # The truth CSVs of a previous run are removed: produced here, never
  # edited, they are written again at each call.
  unlink(file.path(dir, c("truth_validation", "truth_test")), recursive = TRUE)

  # Each original CSV of validation and test is read once. Its CSV per image:
  # the comment lines, then the lines of this image only (2nd column), with
  # the 3rd column (frame_id) set to 0. An empty image gets the comment
  # lines only.
  scored <- dplyr::filter(images, side != "train")
  purrr::walk(unique(scored$csv), \(csv_file) {
    lines <- readr::read_lines(csv_file)
    comments <- lines[stringr::str_starts(lines, "#")]
    rows <- lines[!stringr::str_starts(lines, "#")]
    row_image <- stringr::str_split_fixed(rows, ",", n = 3)[, 2]
    rows <- sub("^([^,]*),([^,]*),[^,]*", "\\1,\\2,0", rows)
    csv_images <- dplyr::filter(scored, csv == csv_file)
    purrr::walk2(csv_images$image_id, csv_images$truth, \(image, truth) {
      dir.create(dirname(truth), showWarnings = FALSE, recursive = TRUE)
      readr::write_lines(c(comments, rows[row_image == image]), truth)
    })
  })

  # 6. Two files per side present in det, in the order train, validation,
  #    test: the list of images and its truth list, line by line.
  sides <- intersect(c("train", "validation", "test"), images$side)

  # The lists of the sides absent from det, left by a previous run in dir,
  # are removed: dataset_fingerprint(dir) must describe this split only.
  # Only the names written by this function are touched.
  absent <- setdiff(c("train", "validation", "test"), sides)
  stale <- file.path(
    dir,
    c(paste0(absent, "_list.txt"), paste0(absent, "_truth.txt"))
  )
  file.remove(stale[file.exists(stale)])

  written <- sides |>
    purrr::map(\(s) {
      side_images <- dplyr::filter(images, side == s)
      list_file <- file.path(dir, paste0(s, "_list.txt"))
      truth_file <- file.path(dir, paste0(s, "_truth.txt"))
      readr::write_lines(side_images$list_path, list_file)
      readr::write_lines(side_images$list_truth, truth_file)
      c(list_file, truth_file)
    }) |>
    unlist()

  # 7. labels.txt next to the lists.
  labels_file <- file.path(dir, "labels.txt")
  file.copy(labels, labels_file, overwrite = TRUE)

  invisible(c(written, labels_file))
}

# swap_prefix(paths, from, to): the start `from` of each path replaced by
# `to`. Internal, used by write_viame_lists().
swap_prefix <- function(paths, from, to) {
  # 1. The prefixes in the form of the paths: absolute, "/" as separator.
  #    The trailing separator of `to` is removed: the rest of the path
  #    brings its own.
  from <- normalizePath(from, winslash = "/", mustWork = FALSE)
  to <- sub("[/\\\\]+$", "", to)

  # 2. For each path, the first prefix it starts with (NA if none). A prefix
  #    matches a whole folder name: "/nas/A" is not the start of
  #    "/nas/AB/b1.jpg".
  which_from <- purrr::map_int(paths, \(p) {
    match(TRUE, p == from | startsWith(p, paste0(from, "/")))
  })

  # Stop if a path is under no prefix: it would be written as a path of
  # this machine. The error names the folders, not each image.
  lost <- paths[is.na(which_from)]
  if (length(lost) > 0) {
    stop(
      "Path(s) under no path_from, in: ",
      stringr::str_flatten(unique(dirname(lost)), ", "),
      call. = FALSE
    )
  }

  # 3. The rest of each path, with the separator of its `to`: "\\" if `to`
  #    holds one, "/" otherwise.
  rest <- substring(paths, nchar(from[which_from]) + 1)
  backslash <- grepl("\\", to[which_from], fixed = TRUE)
  rest <- dplyr::if_else(backslash, gsub("/", "\\", rest, fixed = TRUE), rest)

  paste0(to[which_from], rest)
}
