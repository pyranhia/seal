# =============================================================================
# measure_leakage(): how much leaks between train and test, unit by unit
# =============================================================================
# For each unit (detection, track, cluster, station...), measure_leakage()
# draws a random split of the units, then looks at the test detections:
#   pct_shared_images: % whose image (video, frame_id) is also in train;
#   pct_shared_tracks: % whose track (video, track_id) is also in train;
#   pct_shared_videos: % whose video is also in train. Neighbouring frames of
#     a video are near copies: same video on both sides is leakage too, even
#     without any shared image.
# A random draw is hard to test: the cases below give the same result
# whatever the draw.

# ---- Split by track leaks images, split by cluster does not --------------------
# Two tracks, always on the same two images, so in one cluster:
#   V1      frame 0   frame 1
#   track 0    x         x
#   track 1    x         x
# With prop_test = 0.5:
#   - track level: 2 tracks, so 1 in test and 1 in train, whatever the draw.
#     Every image of the test track is also in train: 100 % of shared images.
#     No track is cut in two: 0 % of shared tracks. Same video: 100 %.
#   - cluster level: 1 cluster, it goes whole to test, train is empty: 0 %
#     everywhere.
test_that("measure_leakage: split by track leaks images, split by cluster does not", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~track_id, ~frame_id, ~cluster_id,
    "V1",   0,         0,         "V1_C01",
    "V1",   0,         1,         "V1_C01",
    "V1",   1,         0,         "V1_C01",
    "V1",   1,         1,         "V1_C01"
  )
  leak <- measure_leakage(
    det,
    units = c("track", "cluster_id"),
    prop_test = 0.5
  )
  # fmt: skip
  expected <- tibble::tribble(
    ~unit,        ~n_units, ~pct_test, ~pct_shared_images, ~pct_shared_tracks, ~pct_shared_videos,
    "track",      2,        50,        100,                0,                  100,
    "cluster_id", 1,        100,       0,                  0,                  0
  )
  expect_equal(leak, expected)
})

# ---- The draw of a unit does not depend on the other units -------------------
# The seed is set again before each unit. So a unit gives the same row alone
# or after other units in `units`. Without that, the draw of "track" would
# follow the draw of "detection", and its numbers would change with the list.
# Ten tracks of 1 to 10 detections (55 rows), each on its own frames: pct_test
# depends on which tracks are drawn, so a different draw shows.
test_that("measure_leakage: a unit gives the same row alone or after others", {
  det <- tibble::tibble(
    video = "V1",
    track_id = rep(1:10, times = 1:10),
    frame_id = seq_along(track_id)
  )
  alone <- measure_leakage(det, units = "track")
  after <- measure_leakage(det, units = c("detection", "track")) |>
    filter(unit == "track")
  expect_equal(after, alone)
})

# ---- A unit that is not a column of det -----------------------------------------
# units names columns of det, plus "detection" and "track", added by the
# function. Without the check, a missing column stops in sample.int() with
# "In index: 2 ... invalid first argument", which does not say what is
# missing. The usual case: measure_leakage(det) with the default units,
# before build_clusters() has added cluster_id.
test_that("measure_leakage: stops and names the units that are not columns of det", {
  # Detections without cluster_id and without station.
  det <- tibble::tibble(
    video = "V1",
    track_id = c(0, 1),
    frame_id = c(0, 1)
  )

  # Both missing columns are named, in the order of units.
  expect_error(
    measure_leakage(det, units = c("track", "cluster_id", "station")),
    "cluster_id, station",
    fixed = TRUE
  )

  # "detection" and "track" are not columns of det, but the function adds
  # them: no error.
  expect_no_error(measure_leakage(det, units = c("detection", "track")))
})
