# =============================================================================
# check_leakage(): is a unit on several sides of a split?
# =============================================================================
# check_leakage() reads the output of make_split(): the detections with their
# column side (train, validation, test). For each level named in units, it
# counts the units present on more than one side. 0 is expected for the unit
# of the split and every finer level: anything else is leakage.

# ---- A unit on two sides is counted ---------------------------------------------
# Split by cluster: V1_C01 in train, V1_C02 in test. Both clusters are in
# station S1, so S1 is on two sides. S2 stays in train.
#   station  cluster   side
#   S1        V1_C01    train
#   S1        V1_C02    test    -> S1 on two sides: 1 shared station
#   S2        V2_C01    train
# Cluster level: each cluster is on one side only: 0 shared clusters.
test_that("check_leakage: a unit on two sides is counted", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~track_id, ~species, ~cluster_id, ~station, ~side,
    "V1",   0,         "cod",    "V1_C01",    "S1",      "train",
    "V1",   1,         "cod",    "V1_C02",    "S1",      "test",
    "V2",   0,         "cod",    "V2_C01",    "S2",      "train"
  )
  leak <- check_leakage(det, units = c("cluster_id", "station"))
  # fmt: skip
  expected <- tibble::tribble(
    ~unit,        ~n_units, ~n_shared,
    "cluster_id", 3,        0,
    "station",   2,        1
  )
  expect_equal(leak$shared, expected)
})

# ---- "track" is the pair (video, track_id) -------------------------------------
# The same track_id in two videos is two tracks. units = "track" uses video
# and track_id together, as in measure_leakage().
#   video  track_id  side
#   V1     0         train
#   V1     0         test    -> track V1 0 on two sides: 1 shared track
#   V2     0         test    -> track V2 0, one side only
# With track_id alone, there would be 1 track instead of 2.
test_that("check_leakage: track is the pair (video, track_id)", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~track_id, ~species, ~side,
    "V1",   0,         "cod",    "train",
    "V1",   0,         "cod",    "test",
    "V2",   0,         "cod",    "test"
  )
  leak <- check_leakage(det, units = "track")
  # fmt: skip
  expected <- tibble::tribble(
    ~unit,   ~n_units, ~n_shared,
    "track", 2,        1
  )
  expect_equal(leak$shared, expected)
})

# ---- Species: composition of each side ----------------------------------------
# For each side, the number of detections of each species and their share of
# the side, in %. A species absent from a side gets a row with n = 0: a rare
# species with no detection in test shows, instead of vanishing.
#   train: 3 cod, 1 bass  -> cod 75 %, bass 25 %
#   test:  2 cod, 0 bass  -> cod 100 %, bass 0 % (row added)
# Rows sorted by side, then species, in alphabetical order.
test_that("check_leakage: species gives the composition of each side", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~track_id, ~species, ~side,
    "V1",   0,         "cod",    "train",
    "V1",   1,         "cod",    "train",
    "V1",   2,         "cod",    "train",
    "V1",   3,         "bass",   "train",
    "V2",   0,         "cod",    "test",
    "V2",   1,         "cod",    "test"
  )
  leak <- check_leakage(det, units = "track")
  # fmt: skip
  expected <- tibble::tribble(
    ~side,   ~species, ~n, ~pct,
    "test",  "bass",   0,  0,
    "test",  "cod",    2,  100,
    "train", "bass",   1,  25,
    "train", "cod",    3,  75
  )
  expect_equal(leak$species, expected)
})

# ---- Videos without detection -------------------------------------------------
# A video without detection is one row with species, track_id and cluster_id
# NA, added by the script from the metadata table (see make_split()).
#   video  station  track_id  cluster_id  species  side
#   V1     S1       0         V1_C01      cod      train
#   V2     S2       0         V2_C01      cod      test
#   V3     S3       NA        NA          NA       train   <- empty
#   V4     S4       NA        NA          NA       test    <- empty
# The two empty videos have no track and no cluster: their NA must not count
# as one unit on two sides (a false leakage). The empty stations are units
# of their side: 4 stations. They hold no detection: no species NA in the
# composition, and the shares are those of the fish only.
test_that("check_leakage: videos without detection are not leakage", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~station, ~track_id, ~cluster_id, ~species, ~side,
    "V1",   "S1",     0,         "V1_C01",    "cod",    "train",
    "V2",   "S2",     0,         "V2_C01",    "cod",    "test",
    "V3",   "S3",     NA,        NA,          NA,       "train",
    "V4",   "S4",     NA,        NA,          NA,       "test"
  )
  leak <- check_leakage(det, units = c("station", "cluster_id", "track"))

  expect_equal(
    leak$shared,
    tibble::tibble(
      unit = c("station", "cluster_id", "track"),
      n_units = c(4L, 2L, 2L),
      n_shared = c(0L, 0L, 0L)
    )
  )
  # fmt: skip
  expected <- tibble::tribble(
    ~side,   ~species, ~n, ~pct,
    "test",  "cod",    1,  100,
    "train", "cod",    1,  100
  )
  expect_equal(leak$species, expected)
})

# ---- A unit that is not a column of det -----------------------------------------
# units names columns of det, plus "track", added by the function. Without the
# check, a missing column stops inside the function ("Can't subset rows with
# !is.na(det[[unit]])"), which does not say what is missing. Same check as in
# measure_leakage().
test_that("check_leakage: stops and names the units that are not columns of det", {
  # A split without cluster_id and without station.
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~track_id, ~species, ~side,
    "V1",   0,         "cod",    "train",
    "V2",   0,         "cod",    "test"
  )

  # Both missing columns are named, in the order of units.
  expect_error(
    check_leakage(det, units = c("track", "cluster_id", "station")),
    "cluster_id, station",
    fixed = TRUE
  )

  # "track" is not a column of det, but the function adds it: no error.
  expect_no_error(check_leakage(det, units = "track"))
})
