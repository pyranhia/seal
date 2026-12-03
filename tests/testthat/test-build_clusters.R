# =============================================================================
# build_clusters(): group the tracks that share at least one frame
# =============================================================================
# A track follows one fish over several frames. Its key is (video, track_id):
# the same track_id in two videos is two different tracks.
# Two tracks of the same video that appear on the same frame (same image) are
# linked. If they ended up on both sides of a split (train and test), the same
# image would be in both: that is leakage. So linked tracks form a "cluster",
# and the split draws clusters, not tracks.
#
# Fields of a VIAME line: track_id, image_id, frame_id, bb_left, bb_top,
# bb_right, bb_bottom, confidence, length_cm, then species,score pairs.

# read_detections(lines): writes the lines to a temporary CSV, reads it with
# read_viame_csv() and returns the detections.
read_detections <- function(lines) {
  read_viame_csv(write_tmp(lines))$detections
}

# ---- Tracks sharing a frame ---------------------------------------------------
# Four tracks:
#   V1 track 0: frames 0, 1, 2
#   V1 track 1: frames 2, 3, 4   -> shares frame 2 with track 0
#   V1 track 2: frames 10, 11    -> no frame in common with the others
#   V2 track 0: frames 0, 1      -> same track_id as V1 track 0, OTHER video
# Expected: 3 clusters, {V1 0, V1 1}, {V1 2}, {V2 0}.
test_that("build_clusters: tracks sharing a frame are in the same cluster", {
  det <- read_detections(c(
    "0,V1.data@7,0,10,10,50,50,1,-1,merlu,1",
    "0,V1.data@107,1,10,10,50,50,1,-1,merlu,1",
    "0,V1.data@207,2,10,10,50,50,1,-1,merlu,1",
    "1,V1.data@207,2,60,60,90,90,1,-1,merlu,1",
    "1,V1.data@307,3,60,60,90,90,1,-1,merlu,1",
    "1,V1.data@407,4,60,60,90,90,1,-1,merlu,1",
    "2,V1.data@1007,10,10,10,50,50,1,-1,merlu,1",
    "2,V1.data@1107,11,10,10,50,50,1,-1,merlu,1",
    "0,V2.data@7,0,10,10,50,50,1,-1,merlu,1",
    "0,V2.data@107,1,10,10,50,50,1,-1,merlu,1"
  ))
  # One row per track. Clusters are numbered within each video (C01, C02...),
  # in the order of track_id.
  # V2 track 0 catches a grouping on track_id alone (it would join V1 track 0).
  # fmt: skip
  expected <- tibble::tribble(
    ~video, ~track_id, ~cluster_id,
    "V1",   0,         "V1_C01",
    "V1",   1,         "V1_C01",
    "V1",   2,         "V1_C02",
    "V2",   0,         "V2_C01"
  )
  expect_equal(build_clusters(det), expected)
})

# ---- The link spreads from track to track -------------------------------------
# Same tracks, but V1 track 2 is now also on frame 4:
#   V1 track 0: frames 0, 1, 2
#   V1 track 1: frames 2, 3, 4   -> shares frame 2 with track 0
#   V1 track 2: frames 4, 10, 11 -> shares frame 4 with track 1
#   V2 track 0: frames 0, 1
# Tracks 0 and 2 have no frame in common, but both are linked to track 1: the
# link spreads (0 - 1 - 2), so the three tracks of V1 form ONE cluster.
# Expected: 2 clusters, {V1 0, V1 1, V1 2}, {V2 0}.
test_that("build_clusters: the link spreads from track to track", {
  det <- read_detections(c(
    "0,V1.data@7,0,10,10,50,50,1,-1,merlu,1",
    "0,V1.data@107,1,10,10,50,50,1,-1,merlu,1",
    "0,V1.data@207,2,10,10,50,50,1,-1,merlu,1",
    "1,V1.data@207,2,60,60,90,90,1,-1,merlu,1",
    "1,V1.data@307,3,60,60,90,90,1,-1,merlu,1",
    "1,V1.data@407,4,60,60,90,90,1,-1,merlu,1",
    "2,V1.data@407,4,10,10,50,50,1,-1,merlu,1", # new line: track 2 on frame 4
    "2,V1.data@1007,10,10,10,50,50,1,-1,merlu,1",
    "2,V1.data@1107,11,10,10,50,50,1,-1,merlu,1",
    "0,V2.data@7,0,10,10,50,50,1,-1,merlu,1",
    "0,V2.data@107,1,10,10,50,50,1,-1,merlu,1"
  ))
  # A function that only links tracks sharing a frame directly (one pass, no
  # spreading) would give track 2 a cluster of its own: V1_C02.
  # fmt: skip
  expected <- tibble::tribble(
    ~video, ~track_id, ~cluster_id,
    "V1",   0,         "V1_C01",
    "V1",   1,         "V1_C01",
    "V1",   2,         "V1_C01",
    "V2",   0,         "V2_C01"
  )
  expect_equal(build_clusters(det), expected)
})
