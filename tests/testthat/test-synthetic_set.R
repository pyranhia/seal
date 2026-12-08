# =============================================================================
# The synthetic data set, end to end
# =============================================================================
# The set is built by data-raw/synthetic_set.R and written in
# inst/extdata/synthetic/: one VIAME CSV per video, metadata.csv and
# labels.txt. These tests read the files as a user would, and check what we
# know by construction of the set. If the generator changes and breaks one of
# these facts, the test fails.

# The folder of the set. system.file() finds it in the installed package (or
# in the source package with devtools::load_all()).
synthetic_dir <- system.file("extdata", "synthetic", package = "seal")

# The detections of all the CSV files of the set (one per video), read once
# for all the tests of this file: reading the 65 files takes about 6 seconds.
# Video files only: their names start with a vessel (B) or a fixed camera (F).
synthetic_det <- list.files(
  synthetic_dir,
  pattern = "^[BF].*\\.csv$",
  full.names = TRUE
) |>
  read_viame_csv() |>
  purrr::pluck("detections")

# ---- The chained video ------------------------------------------------------
# B05_S01_V01 has 8 tracks of 15 frames, each one starting 10 frames after the
# previous one: track 0 shares frames with track 1, track 1 with track 2, and
# so on. Track 0 and track 7 share no frame, but the link spreads step by step:
# the 8 tracks form one single cluster.
test_that("synthetic set: the chained video is one single cluster", {
  clusters <- synthetic_det |>
    build_clusters() |>
    filter(video == "B05_S01_V01")

  expect_equal(nrow(clusters), 8)
  expect_equal(unique(clusters$cluster_id), "B05_S01_V01_C01")
})

# ---- The bait and the plant -------------------------------------------------
# The videos of B01 and B02 show a bait and a plant on every frame. These two
# tracks share a frame with every fish: they link all the tracks of the video
# into one single cluster. Filtering them out (dplyr, in the script) gives the
# fish clusters back.
# B01_S03_V01: 1 cluster with the bait and the plant, 4 without (known from
# the files of the set).
test_that("synthetic set: the bait makes one cluster, filtering it gives the fish clusters", {
  det <- synthetic_det |>
    filter(video == "B01_S03_V01")

  with_bait <- build_clusters(det)
  expect_equal(n_distinct(with_bait$cluster_id), 1)

  without_bait <- det |>
    filter(!species %in% c("non_fish_bait", "non_fish_plant")) |>
    build_clusters()
  expect_equal(n_distinct(without_bait$cluster_id), 4)
})

# ---- A split by station, end to end ------------------------------------------
# The chain of a script: read the CSV files, join the metadata, build the
# clusters, split by station, check the leakage.
# A station holds whole videos, and a video holds whole clusters and tracks:
# no station, video, cluster or track may be on both sides. The vessel is
# coarser than the station: its stations can go to different sides, so
# vessels are shared. That is expected, and it is why a model meant to work on
# new vessels needs a split by vessel.
test_that("synthetic set: a split by station shares no station, video, cluster or track", {
  meta <- readr::read_csv(
    file.path(synthetic_dir, "metadata.csv"),
    show_col_types = FALSE
  )

  det <- synthetic_det |>
    join_metadata(meta)
  clusters <- build_clusters(det)
  det_clusters <- det |>
    left_join(clusters, by = c("video", "track_id"))

  # One station is the only one whose dominant species is unspecified_fish:
  # its stratum cannot be cut, and make_split() warns about it (known from the
  # files of the set).
  expect_warning(
    det_split <- make_split(
      det_clusters,
      split_unit = "station",
      prop_test = 0.2,
      seed = 1
    ),
    "Stratum on a single side: unspecified_fish"
  )
  leak <- check_leakage(
    det_split,
    units = c("vessel", "station", "video", "cluster_id", "track")
  )

  finer <- leak$shared |> filter(unit != "vessel")
  expect_equal(finer$n_shared, c(0, 0, 0, 0))

  vessel <- leak$shared |> filter(unit == "vessel")
  expect_gt(vessel$n_shared, 0)
})
