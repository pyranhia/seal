# =============================================================================
# Tests of write_viame_lists(): the lists given to viame train
# =============================================================================
# For each side of the split (train, validation, test), two files matched line
# by line: the list of images (one absolute path per line, for --input-list,
# --validation-list, --test-list) and the truth list (for --input-truth,
# --validation-truth, --test-truth).
#
# The truth is not the same on all sides. Train: the original CSV of each
# image (VIAME matches truth by image name during training). Validation and
# test: one CSV per image, written in truth_<side>/<CSV name>/ (VIAME's final
# evaluation matches truth by position in the list line: an image alone is
# frame 0, so its CSV holds its lines only, with frame_id set to 0).

# make_folder(root, name, images, lines): an image folder like a station.
# The images are empty files (only their names count) and the VIAME
# CSV of the folder is named after it. Returns the path of the CSV.
make_folder <- function(root, name, images, lines) {
  folder <- file.path(root, name)
  dir.create(folder)
  file.create(file.path(folder, images))
  csv <- file.path(folder, paste0(name, ".csv"))
  readr::write_lines(lines, csv)
  csv
}

test_that("each side lists its images and their truth", {
  # Station A: 2 images with one fish each. Station B: a comment line, then
  # b1.jpg with one fish and b2.jpg with two.
  root <- withr::local_tempdir()
  csv_a <- make_folder(
    root,
    "A",
    c("a1.jpg", "a2.jpg"),
    c(
      "0,a1.jpg,0,10,10,50,50,1,-1,merlu,1",
      "1,a2.jpg,1,10,10,50,50,1,-1,merlu,1"
    )
  )
  csv_b <- make_folder(
    root,
    "B",
    c("b1.jpg", "b2.jpg"),
    c(
      "# 1: Detection or Track-id,2: Video or Image Identifier",
      "0,b1.jpg,0,10,10,50,50,1,-1,raie,1",
      "1,b2.jpg,1,10,10,50,50,1,-1,raie,1",
      "2,b2.jpg,1,60,10,90,50,1,-1,merlu,1"
    )
  )
  csv_paths <- c(csv_a, csv_b)
  labels <- write_tmp(c("merlu", "raie"), ext = "txt")

  # A split by station written by hand: A in train, B in test, no validation.
  det <- read_viame_csv(csv_paths)$detections |>
    mutate(side = if_else(file == "A.csv", "train", "test"))

  out <- withr::local_tempdir()
  write_viame_lists(det, csv_paths, labels, out)

  # Absolute paths, written like the function writes them: on macOS the
  # temporary folder /var/... is really /private/var/...
  folder_a <- normalizePath(file.path(root, "A"), winslash = "/")
  folder_b <- normalizePath(file.path(root, "B"), winslash = "/")

  # Train: the 2 images of A, sorted by name, and A's CSV once per image.
  expect_identical(
    readr::read_lines(file.path(out, "train_list.txt")),
    file.path(folder_a, c("a1.jpg", "a2.jpg"))
  )
  expect_identical(
    readr::read_lines(file.path(out, "train_truth.txt")),
    rep(file.path(folder_a, "A.csv"), 2)
  )

  # Test: the images of B.
  expect_identical(
    readr::read_lines(file.path(out, "test_list.txt")),
    file.path(folder_b, c("b1.jpg", "b2.jpg"))
  )
  # Its truth: one CSV per image, in truth_test/B/ of the output folder.
  truth_b <- file.path(normalizePath(out, winslash = "/"), "truth_test", "B")
  expect_identical(
    readr::read_lines(file.path(out, "test_truth.txt")),
    file.path(truth_b, c("b1.csv", "b2.csv"))
  )
  # The CSV of b2.jpg: the comment line, then its two fish only (not the
  # fish of b1.jpg), with the 3rd column (frame_id) set to 0.
  expect_identical(
    readr::read_lines(file.path(truth_b, "b2.csv")),
    c(
      "# 1: Detection or Track-id,2: Video or Image Identifier",
      "1,b2.jpg,0,10,10,50,50,1,-1,raie,1",
      "2,b2.jpg,0,60,10,90,50,1,-1,merlu,1"
    )
  )

  # No validation side in det: no validation files.
  expect_false(file.exists(file.path(out, "validation_list.txt")))

  # labels.txt copied next to the lists, for --labels.
  expect_identical(
    readr::read_lines(file.path(out, "labels.txt")),
    c("merlu", "raie")
  )
})

test_that("empty images take the side of their folder", {
  # An empty image is in the folder but not in the CSV: VIAME reads it as an
  # image without fish (background). Station A: a1.jpg with a fish, a2.JPG
  # empty (upper case extension: still an image). Station B: b1.jpg with a
  # fish, b2.jpg empty.
  root <- withr::local_tempdir()
  csv_a <- make_folder(
    root,
    "A",
    c("a1.jpg", "a2.JPG"),
    "0,a1.jpg,0,10,10,50,50,1,-1,merlu,1"
  )
  csv_b <- make_folder(
    root,
    "B",
    c("b1.jpg", "b2.jpg"),
    c(
      "# 1: Detection or Track-id,2: Video or Image Identifier",
      "0,b1.jpg,0,10,10,50,50,1,-1,raie,1"
    )
  )
  csv_paths <- c(csv_a, csv_b)
  labels <- write_tmp(c("merlu", "raie"), ext = "txt")

  # A in train, B in test. The empty images are not in det.
  det <- read_viame_csv(csv_paths)$detections |>
    mutate(side = if_else(file == "A.csv", "train", "test"))

  out <- withr::local_tempdir()
  write_viame_lists(det, csv_paths, labels, out)

  folder_a <- normalizePath(file.path(root, "A"), winslash = "/")
  folder_b <- normalizePath(file.path(root, "B"), winslash = "/")

  # Train: a1.jpg and the empty a2.JPG, sorted by name. A.csv is in its
  # folder but is not an image: not listed.
  expect_identical(
    readr::read_lines(file.path(out, "train_list.txt")),
    file.path(folder_a, c("a1.jpg", "a2.JPG"))
  )
  # The empty image is matched to A.csv too: VIAME finds no line for it.
  expect_identical(
    readr::read_lines(file.path(out, "train_truth.txt")),
    rep(file.path(folder_a, "A.csv"), 2)
  )

  # Test: b1.jpg and the empty b2.jpg.
  expect_identical(
    readr::read_lines(file.path(out, "test_list.txt")),
    file.path(folder_b, c("b1.jpg", "b2.jpg"))
  )
  # In test, the empty image has its own CSV too: the comment line only, no
  # fish to find.
  truth_b <- file.path(normalizePath(out, winslash = "/"), "truth_test", "B")
  expect_identical(
    readr::read_lines(file.path(truth_b, "b2.csv")),
    "# 1: Detection or Track-id,2: Video or Image Identifier"
  )
})

test_that("an image removed by the truncation does not come back", {
  # a2.jpg has a fish in A.csv, but the truncation removed it from det. It is
  # not an empty image: listed without its boxes, its fish would be learned
  # as background.
  root <- withr::local_tempdir()
  csv_a <- make_folder(
    root,
    "A",
    c("a1.jpg", "a2.jpg", "a3.jpg"),
    c(
      "0,a1.jpg,0,10,10,50,50,1,-1,merlu,1",
      "1,a2.jpg,1,10,10,50,50,1,-1,merlu,1"
    )
  )
  csv_b <- make_folder(
    root,
    "B",
    "b1.jpg",
    "0,b1.jpg,0,10,10,50,50,1,-1,raie,1"
  )
  csv_paths <- c(csv_a, csv_b)
  labels <- write_tmp(c("merlu", "raie"), ext = "txt")

  # A in train, B in test, then the truncation of the train: a2.jpg removed.
  det <- read_viame_csv(csv_paths)$detections |>
    mutate(side = if_else(file == "A.csv", "train", "test")) |>
    filter(image_id != "a2.jpg")

  out <- withr::local_tempdir()
  write_viame_lists(det, csv_paths, labels, out)

  # Train: a1.jpg (a fish) and a3.jpg (empty), not a2.jpg.
  folder_a <- normalizePath(file.path(root, "A"), winslash = "/")
  expect_identical(
    readr::read_lines(file.path(out, "train_list.txt")),
    file.path(folder_a, c("a1.jpg", "a3.jpg"))
  )
})

test_that("empty images of a folder on several sides go to train", {
  # A split by cluster can cut a folder: here a1.jpg in train and a2.jpg in
  # test. The empty a3.jpg has no cluster: it goes to train, with a message
  # (an empty image in test would have a near copy in train, its neighbour
  # in the same video). B is whole in train: its empty b2.jpg is kept.
  root <- withr::local_tempdir()
  csv_a <- make_folder(
    root,
    "A",
    c("a1.jpg", "a2.jpg", "a3.jpg"),
    c(
      "0,a1.jpg,0,10,10,50,50,1,-1,merlu,1",
      "1,a2.jpg,1,10,10,50,50,1,-1,merlu,1"
    )
  )
  csv_b <- make_folder(
    root,
    "B",
    c("b1.jpg", "b2.jpg"),
    "0,b1.jpg,0,10,10,50,50,1,-1,raie,1"
  )
  csv_paths <- c(csv_a, csv_b)
  labels <- write_tmp(c("merlu", "raie"), ext = "txt")

  # Sides written by hand: only a2.jpg in test.
  det <- read_viame_csv(csv_paths)$detections |>
    mutate(side = if_else(image_id == "a2.jpg", "test", "train"))

  # The message names the CSV of the cut folder and the number of empty
  # images put in train.
  out <- withr::local_tempdir()
  expect_message(
    write_viame_lists(det, csv_paths, labels, out),
    "Empty image(s) put in train, their folder is on several sides: A.csv (1)",
    fixed = TRUE
  )

  folder_a <- normalizePath(file.path(root, "A"), winslash = "/")
  folder_b <- normalizePath(file.path(root, "B"), winslash = "/")

  # Train: a1.jpg and the empty a3.jpg, then B with its empty b2.jpg.
  expect_identical(
    readr::read_lines(file.path(out, "train_list.txt")),
    c(
      file.path(folder_a, c("a1.jpg", "a3.jpg")),
      file.path(folder_b, c("b1.jpg", "b2.jpg"))
    )
  )
  # Test: a2.jpg only.
  expect_identical(
    readr::read_lines(file.path(out, "test_list.txt")),
    file.path(folder_a, "a2.jpg")
  )
})

test_that("a folder without any detection takes the side of its row in det", {
  # C has no fish: its CSV holds the comment line only, and read_viame_csv()
  # gives no detection for it. The script adds it to det from the metadata
  # table: one row with its CSV (file) and its side, image_id NA (see
  # make_split()). That row is not an image: it only gives C its side.
  root <- withr::local_tempdir()
  csv_a <- make_folder(
    root,
    "A",
    "a1.jpg",
    "0,a1.jpg,0,10,10,50,50,1,-1,merlu,1"
  )
  csv_c <- make_folder(
    root,
    "C",
    c("c1.jpg", "c2.jpg"),
    "# 1: Detection or Track-id,2: Video or Image Identifier"
  )
  csv_paths <- c(csv_a, csv_c)
  labels <- write_tmp("merlu", ext = "txt")

  # A in train; C in test, from its row with image_id NA.
  det <- read_viame_csv(csv_paths)$detections |>
    mutate(side = "train") |>
    bind_rows(tibble::tibble(file = "C.csv", side = "test"))

  out <- withr::local_tempdir()
  write_viame_lists(det, csv_paths, labels, out)

  folder_a <- normalizePath(file.path(root, "A"), winslash = "/")
  folder_c <- normalizePath(file.path(root, "C"), winslash = "/")

  # Train: a1.jpg only (the NA row is not listed as an image).
  expect_identical(
    readr::read_lines(file.path(out, "train_list.txt")),
    file.path(folder_a, "a1.jpg")
  )
  # Test: the two empty images of C, each with a CSV of comment lines only.
  expect_identical(
    readr::read_lines(file.path(out, "test_list.txt")),
    file.path(folder_c, c("c1.jpg", "c2.jpg"))
  )
  truth_c <- file.path(normalizePath(out, winslash = "/"), "truth_test", "C")
  expect_identical(
    readr::read_lines(file.path(truth_c, "c1.csv")),
    "# 1: Detection or Track-id,2: Video or Image Identifier"
  )
})

test_that("an image of det missing from its folder stops", {
  # a2.jpg is in A.csv but not in the folder: a typo in the CSV, or an image
  # not extracted. Listed anyway, it would make viame train fail later, far
  # from the cause.
  root <- withr::local_tempdir()
  csv_a <- make_folder(
    root,
    "A",
    "a1.jpg",
    c(
      "0,a1.jpg,0,10,10,50,50,1,-1,merlu,1",
      "1,a2.jpg,1,10,10,50,50,1,-1,merlu,1"
    )
  )
  csv_b <- make_folder(
    root,
    "B",
    "b1.jpg",
    "0,b1.jpg,0,10,10,50,50,1,-1,raie,1"
  )
  csv_paths <- c(csv_a, csv_b)
  labels <- write_tmp(c("merlu", "raie"), ext = "txt")

  det <- read_viame_csv(csv_paths)$detections |>
    mutate(side = if_else(file == "A.csv", "train", "test"))

  # The error names the image and its CSV.
  out <- withr::local_tempdir()
  expect_error(
    write_viame_lists(det, csv_paths, labels, out),
    "Image(s) of det not found next to their CSV: a2.jpg (A.csv)",
    fixed = TRUE
  )
})

test_that("an image on several sides stops", {
  # a1.jpg has two fish, one in train and one in test. make_split() never
  # does this (a cluster holds all the tracks of an image), but sides edited
  # by hand, or a split column finer than the image, can.
  root <- withr::local_tempdir()
  csv_a <- make_folder(
    root,
    "A",
    "a1.jpg",
    c(
      "0,a1.jpg,0,10,10,50,50,1,-1,merlu,1",
      "1,a1.jpg,0,60,10,90,50,1,-1,merlu,1"
    )
  )
  labels <- write_tmp("merlu", ext = "txt")

  # Track 0 in train, track 1 in test: the same image on both sides.
  det <- read_viame_csv(csv_a)$detections |>
    mutate(side = if_else(track_id == 0, "train", "test"))

  out <- withr::local_tempdir()
  expect_error(
    write_viame_lists(det, csv_a, labels, out),
    "Image(s) on several sides: a1.jpg (A.csv)",
    fixed = TRUE
  )
})

test_that("two CSV files with the same name stop", {
  # Two folders A in two places, each with its A.csv. read_viame_csv() keeps
  # only the name of the file in `file`: det cannot tell them apart.
  root_1 <- withr::local_tempdir()
  root_2 <- withr::local_tempdir()
  csv_1 <- make_folder(
    root_1,
    "A",
    "a1.jpg",
    "0,a1.jpg,0,10,10,50,50,1,-1,merlu,1"
  )
  csv_2 <- make_folder(
    root_2,
    "A",
    "a1.jpg",
    "0,a1.jpg,0,10,10,50,50,1,-1,raie,1"
  )
  csv_paths <- c(csv_1, csv_2)
  labels <- write_tmp(c("merlu", "raie"), ext = "txt")

  det <- read_viame_csv(csv_paths)$detections |>
    mutate(side = if_else(species == "merlu", "train", "test"))

  out <- withr::local_tempdir()
  expect_error(
    write_viame_lists(det, csv_paths, labels, out),
    "CSV files with the same name in csv_paths: A.csv",
    fixed = TRUE
  )
})

test_that("a CSV of det missing from csv_paths stops", {
  # det was read from A.csv and B.csv, but only A.csv is given to the
  # function: the folder of B's images is unknown.
  root <- withr::local_tempdir()
  csv_a <- make_folder(
    root,
    "A",
    "a1.jpg",
    "0,a1.jpg,0,10,10,50,50,1,-1,merlu,1"
  )
  csv_b <- make_folder(
    root,
    "B",
    "b1.jpg",
    "0,b1.jpg,0,10,10,50,50,1,-1,raie,1"
  )
  labels <- write_tmp(c("merlu", "raie"), ext = "txt")

  det <- read_viame_csv(c(csv_a, csv_b))$detections |>
    mutate(side = if_else(file == "A.csv", "train", "test"))

  # The error names B.csv. Without this check, the error would be about the
  # images ("b1.jpg not found"), far from the cause.
  out <- withr::local_tempdir()
  expect_error(
    write_viame_lists(det, csv_a, labels, out),
    "CSV file(s) of det not in csv_paths: B.csv",
    fixed = TRUE
  )
})

test_that("the lists of a previous run are removed when their side is gone", {
  # First run with a validation side (B), second run in the same dir without
  # it (B moved to train). validation_list.txt and validation_truth.txt of
  # the first run must not stay: dataset_fingerprint(dir) would count them,
  # and the script could give them to VIAME.
  root <- withr::local_tempdir()
  csv_a <- make_folder(
    root,
    "A",
    "a1.jpg",
    "0,a1.jpg,0,10,10,50,50,1,-1,merlu,1"
  )
  csv_b <- make_folder(
    root,
    "B",
    "b1.jpg",
    "0,b1.jpg,0,10,10,50,50,1,-1,merlu,1"
  )
  csv_c <- make_folder(
    root,
    "C",
    "c1.jpg",
    "0,c1.jpg,0,10,10,50,50,1,-1,raie,1"
  )
  csv_paths <- c(csv_a, csv_b, csv_c)
  labels <- write_tmp(c("merlu", "raie"), ext = "txt")
  det <- read_viame_csv(csv_paths)$detections
  out <- withr::local_tempdir()

  # First run: A in train, B in validation, C in test.
  det_1 <- det |>
    mutate(
      side = case_when(
        file == "A.csv" ~ "train",
        file == "B.csv" ~ "validation",
        file == "C.csv" ~ "test"
      )
    )
  write_viame_lists(det_1, csv_paths, labels, out)
  expect_true(file.exists(file.path(out, "validation_list.txt")))
  expect_true(file.exists(file.path(out, "truth_validation", "B", "b1.csv")))

  # Second run: B in train, no validation.
  det_2 <- mutate(det_1, side = if_else(side == "validation", "train", side))
  write_viame_lists(det_2, csv_paths, labels, out)

  # Only the files of this split are left: truth_validation/ is gone with
  # the validation lists, truth_test/ holds the CSV of c1.jpg only.
  expect_setequal(
    list.files(out),
    c(
      "train_list.txt",
      "train_truth.txt",
      "test_list.txt",
      "test_truth.txt",
      "labels.txt",
      "truth_test"
    )
  )
  expect_identical(
    list.files(file.path(out, "truth_test"), recursive = TRUE),
    "C/c1.csv"
  )
})

# path_from and path_to: the lists are written on a Mac, but VIAME reads them
# on another machine (Windows tower, Linux cluster), where the NAS is mounted under
# another path. The start of each path written in the lists is swapped. All
# the work on the Mac (images found, CSVs read and written) keeps the real
# paths.

test_that("path_from and path_to swap the start of every path written", {
  # The output folder is on the NAS too, next to the stations: one prefix is
  # enough for the images, the train truth and the CSVs per image.
  root <- withr::local_tempdir()
  csv_a <- make_folder(
    root,
    "A",
    "a1.jpg",
    "0,a1.jpg,0,10,10,50,50,1,-1,merlu,1"
  )
  csv_b <- make_folder(
    root,
    "B",
    "b1.jpg",
    "0,b1.jpg,0,10,10,50,50,1,-1,raie,1"
  )
  csv_paths <- c(csv_a, csv_b)
  labels <- write_tmp(c("merlu", "raie"), ext = "txt")
  det <- read_viame_csv(csv_paths)$detections |>
    mutate(side = if_else(file == "A.csv", "train", "test"))

  out <- file.path(root, "out")
  write_viame_lists(
    det,
    csv_paths,
    labels,
    out,
    path_from = root,
    path_to = "/mnt/nas"
  )

  # Train: the image and its original CSV, under /mnt/nas.
  expect_identical(
    readr::read_lines(file.path(out, "train_list.txt")),
    "/mnt/nas/A/a1.jpg"
  )
  expect_identical(
    readr::read_lines(file.path(out, "train_truth.txt")),
    "/mnt/nas/A/A.csv"
  )
  # Test: the CSV per image, under /mnt/nas too.
  expect_identical(
    readr::read_lines(file.path(out, "test_truth.txt")),
    "/mnt/nas/out/truth_test/B/b1.csv"
  )
  # The CSV per image is still written at its real place, on the Mac.
  expect_true(file.exists(file.path(out, "truth_test", "B", "b1.csv")))
})

test_that("several prefixes, and the separator follows path_to", {
  # The output folder is not on the NAS: a second prefix for it. Both paths
  # of the Windows tower are written with "\": the rest of each path takes
  # "\" too. A trailing separator in path_to is not doubled.
  root <- withr::local_tempdir()
  csv_a <- make_folder(
    root,
    "A",
    "a1.jpg",
    "0,a1.jpg,0,10,10,50,50,1,-1,merlu,1"
  )
  csv_b <- make_folder(
    root,
    "B",
    "b1.jpg",
    "0,b1.jpg,0,10,10,50,50,1,-1,raie,1"
  )
  csv_paths <- c(csv_a, csv_b)
  labels <- write_tmp(c("merlu", "raie"), ext = "txt")
  det <- read_viame_csv(csv_paths)$detections |>
    mutate(side = if_else(file == "A.csv", "train", "test"))

  out <- withr::local_tempdir()
  write_viame_lists(
    det,
    csv_paths,
    labels,
    out,
    path_from = c(root, out),
    path_to = c("Z:\\nas\\", "D:\\runs")
  )

  expect_identical(
    readr::read_lines(file.path(out, "train_list.txt")),
    "Z:\\nas\\A\\a1.jpg"
  )
  expect_identical(
    readr::read_lines(file.path(out, "train_truth.txt")),
    "Z:\\nas\\A\\A.csv"
  )
  expect_identical(
    readr::read_lines(file.path(out, "test_list.txt")),
    "Z:\\nas\\B\\b1.jpg"
  )
  expect_identical(
    readr::read_lines(file.path(out, "test_truth.txt")),
    "D:\\runs\\truth_test\\B\\b1.csv"
  )
})

test_that("a path under no path_from stops before any list is written", {
  root <- withr::local_tempdir()
  csv_a <- make_folder(
    root,
    "A",
    "a1.jpg",
    "0,a1.jpg,0,10,10,50,50,1,-1,merlu,1"
  )
  csv_b <- make_folder(
    root,
    "AB",
    "b1.jpg",
    "0,b1.jpg,0,10,10,50,50,1,-1,raie,1"
  )
  csv_paths <- c(csv_a, csv_b)
  labels <- write_tmp(c("merlu", "raie"), ext = "txt")
  det <- read_viame_csv(csv_paths)$detections |>
    mutate(side = if_else(file == "A.csv", "train", "test"))
  out <- withr::local_tempdir()

  # path_from without path_to, or two lengths: the pairs are unclear.
  expect_error(
    write_viame_lists(det, csv_paths, labels, out, path_from = root),
    "path_from and path_to must have the same length",
    fixed = TRUE
  )

  # A prefix matches whole folder names: root/A is not the start of
  # root/AB/b1.jpg. Only A is given: the image of AB is under no prefix
  # (the CSVs per image of the output folder neither). The error names its
  # folder.
  expect_error(
    write_viame_lists(
      det,
      csv_paths,
      labels,
      out,
      path_from = file.path(root, "A"),
      path_to = "/mnt/nas/A"
    ),
    paste0(
      "Path(s) under no path_from, in: ",
      normalizePath(file.path(root, "AB"), winslash = "/")
    ),
    fixed = TRUE
  )
  # Stopped before writing: no list in the output folder.
  expect_false(file.exists(file.path(out, "train_list.txt")))
})
