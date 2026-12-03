# =============================================================================
# The DIVE-like data set, end to end
# =============================================================================
# The set is built by data-raw/dive_like.R and written in
# inst/extdata/dive_like/: 15 folders, each with its empty images and one
# VIAME CSV named like the folder. It copies the structure of a real DIVE
# export (12th attribute column, track_id numbered in each folder, an empty
# folder), with invented values. These tests read the files as a user would,
# and check what we know by construction of the set. If the generator or
# read_viame_csv() changes and breaks one of these facts, the test fails.

# The folder of the set. system.file() finds it in the installed package (or
# in the source package with devtools::load_all()).
dive_dir <- system.file("extdata", "dive_like", package = "seal")

# All the CSV files of the set (one per folder), read once for all the tests
# of this file.
dive <- list.files(
  dive_dir,
  pattern = "\\.csv$",
  recursive = TRUE,
  full.names = TRUE
) |>
  read_viame_csv()

# ---- Reading -----------------------------------------------------------------
# The 15 files are read with no rejected line, even with the attribute column.
# 696 detections: 694 drawn by the generator, plus 2 boxes copied from
# A_species_merlu into A_species_chinchard (images in two folders).
# B_empty.csv holds the 2 comment lines only: it gives no row in detections,
# so it is checked in summary, which keeps one row per file.
test_that("dive_like: the 15 files are read with no rejected line", {
  expect_equal(nrow(dive$problems), 0)
  expect_equal(nrow(dive$detections), 696)

  # The empty folder: no detection, but a row in summary.
  empty <- dive$summary |> filter(file == "B_empty.csv")
  expect_equal(empty$detections, 0)
})

# The validation of the whole set, done once for the next tests.
dive_v <- validate_viame(dive)

# ---- Validation: no error ----------------------------------------------------
# The set is clean: none of the 7 rules of level "error" finds anything, so
# stop_on_errors() lets the set through. Warnings (single_frame_track) and
# infos (out_of_image) do find something, but they never stop the chain.
# Two checks, which break for different reasons: the first one if the
# generator writes faulty lines, the second one if stop_on_errors() starts
# stopping on something else than errors.
test_that("dive_like: no error rule is triggered, stop_on_errors() passes", {
  errors <- dive_v$report |> filter(level == "error")
  expect_equal(errors$n, rep(0, 7))
  expect_no_error(stop_on_errors(dive_v))
})

# ---- Validation: negative boxes ----------------------------------------------
# The generator starts the tracks anywhere across the image: 32 boxes go past
# the left or top edge (negative coordinates). Real DIVE exports have such
# boxes (a fish at the left edge of the image). They are legitimate: the model
# must learn to detect fish cut by the edge. So out_of_image is an "info":
# flagged, never removed.
test_that("dive_like: out_of_image finds the 32 negative boxes", {
  out <- dive_v$report |> filter(rule == "out_of_image")
  expect_equal(out$n, 32)
})

# ---- Validation: tracks seen on one image ------------------------------------
# single_frame_track flags the tracks seen on one image only. In this set:
#   - stations and class folders are annotated image by image, with no
#     tracking: each detection is its own track, so every detection is
#     flagged (514). On such data the warning does not point at a mistake: it
#     says the folder has no tracks. The rule only makes sense for videos;
#   - species folders follow their main species in tracks of 2 to 8 images,
#     never flagged. The other species are tracks of one detection, all
#     flagged (18 per folder, plus the 2 merlu boxes copied into
#     A_species_chinchard).
# The key of a track is (video, track_id): track_id restarts from 0 in each
# folder.
test_that("dive_like: single_frame_track flags the untracked detections only", {
  single <- dive_v$details |> filter(rule == "single_frame_track")

  # 1. Stations and class folders: as many flagged tracks as detections.
  flat_det <- dive$detections |> filter(!startsWith(video, "A_species_"))
  flat_single <- single |> filter(!startsWith(video, "A_species_"))
  expect_equal(nrow(flat_single), nrow(flat_det))

  # 2. Species folders: the flagged tracks are exactly the tracks of another
  #    species than the main one (read in the folder name: A_species_merlu ->
  #    merlu).
  other_tracks <- dive$detections |>
    filter(startsWith(video, "A_species_")) |>
    mutate(main_species = sub("A_species_", "", video)) |>
    filter(species != main_species) |>
    distinct(video, track_id) |>
    arrange(video, track_id)
  flagged_tracks <- single |>
    filter(startsWith(video, "A_species_")) |>
    distinct(video, track_id) |>
    arrange(video, track_id)
  expect_equal(flagged_tracks, other_tracks)
})

# ---- Attributes --------------------------------------------------------------
# read_viame_csv() keeps what follows the species/score pairs in `attributes`
# (NA when the line has none). In the training, the boxes made or corrected by
# hand are filtered with dplyr on this column. The set has two attributes
# written by DIVE:
#   - "(trk-atr) userCreated true": a track drawn by hand. "trk-atr" is an
#     attribute of the TRACK: it is on every line of the track, or on none.
#     A box drawn by hand has a confidence of 1;
#   - "(atr) userModified true": a box of the model, corrected by hand. It
#     keeps the score of the model, below 1.
# %in% and not ==: NA == "..." gives NA, then sum() gives NA, and filter()
# drops the NA rows: a faulty track would go unseen. NA %in% "..." gives FALSE.
test_that("dive_like: userCreated covers whole tracks, confidence matches the attribute", {
  # 1. TRUE when the line carries userCreated.
  created <- dive$detections |>
    mutate(user_created = attributes %in% "(trk-atr) userCreated true")

  # 2. Per track: number of lines, number of userCreated lines.
  by_track <- created |>
    group_by(video, track_id) |>
    summarise(n_lines = n(), n_created = sum(user_created), .groups = "drop")

  # 3. No track with userCreated on some of its lines only.
  partial <- by_track |> filter(n_created > 0, n_created < n_lines)
  expect_equal(nrow(partial), 0)

  # 4. Drawn by hand: confidence 1. Corrected by hand: confidence below 1.
  #    all() of an empty vector is TRUE: if the attributes were lost (all NA),
  #    the two checks would pass. expect_gt() makes sure both are found.
  user_created <- dive$detections |>
    filter(attributes %in% "(trk-atr) userCreated true")
  user_modified <- dive$detections |>
    filter(attributes %in% "(atr) userModified true")
  expect_gt(nrow(user_created), 0)
  expect_gt(nrow(user_modified), 0)
  expect_true(all(user_created$confidence == 1))
  expect_true(all(user_modified$confidence < 1))
})

# ---- Images in two folders ---------------------------------------------------
# As in real collections, a few images are in two folders: the generator
# copies 2 images of A_species_merlu into A_species_chinchard, under the same
# file name. In each CSV, image_id is the file name of the image: the same
# image_id in two videos is the same image. Duplicates are found with dplyr,
# no function needed: one row per (image_id, video), then the image_id seen
# in more than one video.
test_that("dive_like: 2 images are in both A_species_merlu and A_species_chinchard", {
  # 1. One row per image and folder (an image has one row per detection).
  image_folders <- dive$detections |>
    distinct(image_id, video)

  # 2. The images found in more than one folder.
  duplicates <- image_folders |>
    group_by(image_id) |>
    filter(n() > 1) |>
    ungroup()

  # 3. 2 images, each one in the two folders.
  expect_equal(n_distinct(duplicates$image_id), 2)
  expect_setequal(duplicates$video, c("A_species_merlu", "A_species_chinchard"))
  expect_equal(nrow(duplicates), 4)
})
