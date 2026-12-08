# =============================================================================
# make_split(): split the detections into train, validation and test, by unit
# =============================================================================
# The unit (split_unit) is what is drawn: a cluster of tracks, a station, a
# vessel, or any column. Every detection of a unit goes to the same side.
# A random draw is hard to test: the cases below check what does not depend
# on the draw.

# ---- Output: the detections with a side column, each unit whole --------------
# Two stations of the same species, two detections each:
#   station  video  cluster_id  detections
#   S1        V1     V1_C01      2
#   S2        V2     V2_C01      2
# video and cluster_id are not used yet: the floor rule (no cluster cut in
# two) will need them.
# With prop_test = 0.5: one station in test, the other in train. Which one
# depends on the draw, so the test only checks what does not:
#   - det comes back unchanged (same rows, same order), with a side column;
#   - each station has a single side;
#   - the sides are train and test.
test_that("make_split: each unit goes whole to one side", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~cluster_id, ~station, ~species,
    "V1",   "V1_C01",    "S1",      "cod",
    "V1",   "V1_C01",    "S1",      "cod",
    "V2",   "V2_C01",    "S2",      "cod",
    "V2",   "V2_C01",    "S2",      "cod"
  )
  s <- make_split(det, split_unit = "station", prop_test = 0.5, seed = 1)

  # det unchanged, plus side
  expect_equal(dplyr::select(s, -side), det)
  # one row per (station, side): two rows means one side per station
  sides <- dplyr::distinct(s, station, side)
  expect_equal(nrow(sides), 2)
  expect_setequal(sides$side, c("train", "test"))
})

# ---- Places: round(prop * n) units in test and in validation -----------------
# Ten stations of the same species, one detection each. With prop_test = 0.2
# and prop_val = 0.3:
#   test:       round(0.2 * 10) = 2 stations;
#   validation: round(0.3 * 10) = 3 stations, the next places of the queue;
#   train:      the 5 left.
# Which stations go where depends on the draw. The counts do not.
test_that("make_split: round(prop * n) units in test and validation", {
  det <- tibble::tibble(
    video = paste0("V", 1:10),
    cluster_id = paste0("V", 1:10, "_C01"),
    station = paste0("S", 1:10),
    species = "cod"
  )
  s <- make_split(
    det,
    split_unit = "station",
    prop_test = 0.2,
    prop_val = 0.3,
    seed = 1
  )

  # count() sorts the sides alphabetically: test, train, validation
  expect_equal(
    dplyr::count(s, side),
    tibble::tibble(side = c("test", "train", "validation"), n = c(2L, 5L, 3L))
  )
})

# ---- Stop when a side is empty -------------------------------------------------
# Each side gets round(prop * n) units. With few units, or shares that add up
# to too much, a side can end up empty: the split is then useless, so
# make_split() stops and names the empty side. Three cases, none depends on
# the draw:
#   2 stations, prop_test = 0.2:  round(0.4) = 0 in test        -> test empty
#   3 stations, 0.6 and 0.6:      round(1.8) = 2 in test, 2 in validation,
#                                  but only 3 stations            -> train empty
#   2 stations, 0.5 and 0.2:      1 in test, round(0.4) = 0 in validation,
#                                  although prop_val > 0           -> validation empty
# With prop_val = 0, an empty validation is expected: no error (test 1).
# The expected text starts with "Empty side(s):": "test" alone would also
# match "prop_test" further in the message. fixed = TRUE reads it as plain
# text, not as a regular expression (where the brackets have a meaning).
test_that("make_split: stops when a side is empty", {
  det2 <- tibble::tibble(
    video = c("V1", "V2"),
    cluster_id = c("V1_C01", "V2_C01"),
    station = c("S1", "S2"),
    species = "cod"
  )
  det3 <- tibble::tibble(
    video = c("V1", "V2", "V3"),
    cluster_id = c("V1_C01", "V2_C01", "V3_C01"),
    station = c("S1", "S2", "S3"),
    species = "cod"
  )

  expect_error(
    make_split(det2, split_unit = "station", prop_test = 0.2, seed = 1),
    "Empty side(s): test",
    fixed = TRUE
  )
  expect_error(
    make_split(
      det3,
      split_unit = "station",
      prop_test = 0.6,
      prop_val = 0.6,
      seed = 1
    ),
    "Empty side(s): train",
    fixed = TRUE
  )
  expect_error(
    make_split(
      det2,
      split_unit = "station",
      prop_test = 0.5,
      prop_val = 0.2,
      seed = 1
    ),
    "Empty side(s): validation",
    fixed = TRUE
  )
})

# ---- Stratum of a unit: its dominant species -----------------------------------
# unit_stratum() is internal (not exported): testthat can still call it.
# A unit holds several species: its stratum is the species with the most
# detections in it. On a tie, alphabetical order decides (a documented choice,
# not a truth: it can be revised).
#   station  detections        stratum
#   S1        cod x2, hake x1   cod   (majority)
#   S2        hake x1, cod x1   cod   (tie: cod before hake)
#   S3        hake x1           hake
# In S2, hake comes first in det: the tie must not depend on the row order.
test_that("unit_stratum: dominant species, alphabetical order on a tie", {
  # fmt: skip
  det <- tibble::tribble(
    ~station, ~species,
    "S1",      "cod",
    "S1",      "hake",
    "S1",      "cod",
    "S2",      "hake",
    "S2",      "cod",
    "S3",      "hake"
  )
  expect_equal(
    unit_stratum(det, "station"),
    tibble::tibble(
      station = c("S1", "S2", "S3"),
      stratum = c("cod", "cod", "hake")
    )
  )
})

# ---- Units without detection: stratum "none" -----------------------------------
# A video without any detection is not in the VIAME CSV. The script adds it to
# det from the metadata table: one row with species NA (anti_join() of the
# metadata on det, then bind_rows()).
#   station  species
#   S1       cod
#   S1       NA       <- an empty video of S1
#   S1       NA       <- another empty video of S1
#   S2       NA       <- S2 has no detection at all
# S1: stratum cod, even if its NA rows outnumber its fish.
# S2: stratum "none".
test_that("unit_stratum: a unit without detection is in stratum none", {
  # fmt: skip
  det <- tibble::tribble(
    ~station, ~species,
    "S1",      "cod",
    "S1",      NA,
    "S1",      NA,
    "S2",      NA
  )
  expect_equal(
    unit_stratum(det, "station"),
    tibble::tibble(station = c("S1", "S2"), stratum = c("cod", "none"))
  )
})

# A split by station: empty stations are drawn like the others, in their own
# stratum "none". Four stations of cod, two empty (one row each, species NA,
# cluster_id NA: build_clusters() gives no cluster to a video without track).
# prop_test = 0.5:
#   cod:  round(0.5 * 4) = 2 in test, 2 in train
#   none: round(0.5 * 2) = 1 in test, 1 in train
# Which station goes where depends on the draw. The counts per stratum do not.
# Without the "none" stratum, the two empty stations would have no stratum
# (NA), or would join the queue of cod.
test_that("make_split: empty stations are drawn in their own stratum", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~cluster_id, ~station, ~species,
    "V1",   "V1_C01",    "S1",      "cod",
    "V2",   "V2_C01",    "S2",      "cod",
    "V3",   "V3_C01",    "S3",      "cod",
    "V4",   "V4_C01",    "S4",      "cod",
    "V5",   NA,          "S5",      NA,
    "V6",   NA,          "S6",      NA
  )
  s <- make_split(det, split_unit = "station", prop_test = 0.5, seed = 1)

  # det unchanged, plus side: the empty rows keep their side
  expect_equal(dplyr::select(s, -side), det)
  # one row per station: count() puts the TRUE group (empty) after FALSE
  expect_equal(
    s |>
      dplyr::mutate(empty = is.na(species)) |>
      dplyr::count(empty, side),
    tibble::tibble(
      empty = c(FALSE, FALSE, TRUE, TRUE),
      side = c("test", "train", "test", "train"),
      n = c(2L, 2L, 1L, 1L)
    )
  )
})

# A split by cluster: a video without detection has no cluster (cluster_id
# NA). Its images would have a near copy in another side if the video had
# fish; an empty video is not drawn, it goes to train. Its NA cluster_id must
# not stop the function (stop on a missing unit value, for the rows with
# fish only).
#   video  cluster_id  species
#   V1     V1_C01      cod
#   V1     V1_C02      cod
#   V2     NA          NA      <- empty video: train
# prop_test = 0.5: one cluster of V1 in test, the other in train.
test_that("make_split: empty videos go to train in a split by cluster", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~cluster_id, ~species,
    "V1",   "V1_C01",    "cod",
    "V1",   "V1_C02",    "cod",
    "V2",   NA,          NA
  )
  s <- make_split(det, split_unit = "cluster_id", prop_test = 0.5, seed = 1)

  expect_equal(dplyr::select(s, -side), det)
  expect_equal(s$side[3], "train")
  expect_setequal(s$side[1:2], c("train", "test"))
})

# ---- Stratified draw: one queue per stratum ------------------------------------
# Three stations of cod and three of hake, one detection each (so the
# stratum of a station is its species). prop_test = 0.5.
# Each species has its own queue and its own places:
#   cod:  round(0.5 * 3) = 2 in test, 1 in train
#   hake: round(0.5 * 3) = 2 in test, 1 in train
# So 4 stations in test. A single queue for all 6 stations would give
# round(0.5 * 6) = 3: whatever the draw, it cannot pass this test.
# One detection per station: counting rows is counting stations.
test_that("make_split: one queue per stratum", {
  det <- tibble::tibble(
    video = paste0("V", 1:6),
    cluster_id = paste0("V", 1:6, "_C01"),
    station = paste0("S", 1:6),
    species = rep(c("cod", "hake"), each = 3)
  )
  s <- make_split(det, split_unit = "station", prop_test = 0.5, seed = 1)

  # fmt: skip
  expected <- tibble::tribble(
    ~species, ~side,   ~n,
    "cod",    "test",  2L,
    "cod",    "train", 1L,
    "hake",   "test",  2L,
    "hake",   "train", 1L
  )
  expect_equal(dplyr::count(s, species, side), expected)
})

# ---- Seed: same call, same split; the session's random state is untouched -----
# 1. Two calls with the same seed give the same split. (Two different seeds
#    may give the same split by chance: with 10 stations and 2 in test, about
#    once in 45. So the test does not check that.)
# 2. make_split() must not change the random state of the session.
#    withr::with_seed(1, expr) runs expr with the seed 1, then puts the random
#    state back. We draw runif(1) with the seed 1, once alone, once after a
#    make_split(): if make_split() leaves the random state as it found it,
#    both draws are the same number.
test_that("make_split: same seed, same split; random state restored", {
  det <- tibble::tibble(
    video = paste0("V", 1:10),
    cluster_id = paste0("V", 1:10, "_C01"),
    station = paste0("S", 1:10),
    species = "cod"
  )

  # 1. Same seed, same split
  s1 <- make_split(det, split_unit = "station", seed = 42)
  s2 <- make_split(det, split_unit = "station", seed = 42)
  expect_equal(s1, s2)

  # 2. Random state restored
  alone <- withr::with_seed(1, runif(1))
  after_split <- withr::with_seed(1, {
    make_split(det, split_unit = "station", seed = 42)
    runif(1)
  })
  expect_equal(after_split, alone)
})

# ---- Seed: no default for a random draw --------------------------------------
# seed has no default value, like split_unit: the seed of the draw is written
# in the script. Before, seed = 1 by default: a split drawn without seed was
# compared by mistake with a split drawn with seed = 13 (rehearsal of the
# 07/12/2026). Without a default, forgetting seed stops with an error that
# names the argument, instead of drawing silently with seed 1.
# Neighbour case: with a time cutoff nothing is drawn, so seed is not needed
# (it is even refused, see the cutoff tests below).
test_that("make_split: stops when seed is missing for a random draw", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~cluster_id, ~station, ~species, ~date,
    "V1",   "V1_C01",    "S1",      "cod",    as.Date("2020-06-01"),
    "V2",   "V2_C01",    "S2",      "cod",    as.Date("2020-08-01")
  )

  # random draw without seed: stop
  expect_error(
    make_split(det, split_unit = "station", prop_test = 0.5),
    "seed has no default",
    fixed = TRUE
  )
  # time cutoff without seed: no error
  expect_no_error(
    make_split(det, split_unit = "station", cutoff = as.Date("2020-07-01"))
  )
})

# ---- Imposed units: they count in the share, the draw completes ----------------
# Five stations of cod (S1 to S5) and two of hake (S6, S7), one detection each.
#
# 1. A split fully fixed by the lists. prop_test = 0.2, prop_val = 0.2:
#   cod:  round(0.2 * 5) = 1 place in test, 1 in validation.
#         S2 is imposed in test, S4 in validation: they take those places,
#         nothing is left to draw. S1, S3, S5 go to train.
#   hake: round(0.2 * 2) = round(0.4) = 0 place in test.
#         S7 is imposed in test anyway (the rare species case): it goes there,
#         beyond the share. S6 goes to train.
# 2. The draw completes. prop_test = 0.4, only S2 imposed:
#   cod: round(0.4 * 5) = 2 places in test: S2, plus one cod station drawn.
#   Not 3: the imposed unit counts in the share.
test_that("make_split: imposed units count in the share, the draw completes", {
  det <- tibble::tibble(
    video = paste0("V", 1:7),
    cluster_id = paste0("V", 1:7, "_C01"),
    station = paste0("S", 1:7),
    species = rep(c("cod", "hake"), times = c(5, 2))
  )

  # 1. Fully fixed by the lists
  s <- make_split(
    det,
    split_unit = "station",
    prop_test = 0.2,
    prop_val = 0.2,
    test_units = c("S2", "S7"),
    val_units = "S4",
    seed = 1
  )
  expect_equal(
    s$side,
    c("train", "test", "train", "validation", "train", "train", "test")
  )

  # 2. The draw completes
  s <- make_split(
    det,
    split_unit = "station",
    prop_test = 0.4,
    test_units = "S2",
    seed = 1
  )
  test_cod <- dplyr::filter(s, side == "test", species == "cod")
  expect_true("S2" %in% test_cod$station)
  expect_equal(nrow(test_cod), 2)
})

# ---- Invalid imposed units: stop and name them ---------------------------------
# A unit that is not in det (a typo, "S22" for "S2") would be ignored without
# notice. A unit in both lists has no side (without this check, it would go
# to test: the first condition of case_when()). In both cases make_split()
# stops and names the units at fault, not the whole list: in the first case,
# S1 exists, only S22 is named.
test_that("make_split: stops on unknown imposed units or units in both lists", {
  det <- tibble::tibble(
    video = paste0("V", 1:4),
    cluster_id = paste0("V", 1:4, "_C01"),
    station = paste0("S", 1:4),
    species = "cod"
  )

  expect_error(
    make_split(
      det,
      split_unit = "station",
      test_units = c("S1", "S22"),
      seed = 1
    ),
    "Unknown unit(s) in test_units: S22",
    fixed = TRUE
  )
  expect_error(
    make_split(
      det,
      split_unit = "station",
      prop_val = 0.25,
      val_units = "S9",
      seed = 1
    ),
    "Unknown unit(s) in val_units: S9",
    fixed = TRUE
  )
  expect_error(
    make_split(
      det,
      split_unit = "station",
      prop_val = 0.25,
      test_units = "S1",
      val_units = c("S1", "S2"),
      seed = 1
    ),
    "Unit(s) in both test_units and val_units: S1",
    fixed = TRUE
  )
})

# ---- Floor: no cluster cut between two units -----------------------------------
# Two tracks that share a frame are in the same cluster, and must stay on the
# same side. The clusters are built inside a video, and a video belongs to a
# single station: with correct metadata, a station never cuts a cluster.
# It happens with a failed join of the metadata: a video given two stations
# (a duplicate in the metadata table, for example). Its clusters then sit in
# two units, and could go half in train, half in test.
#   station  video  cluster_id
#   S1        V1     V1_C01
#   S1        V2     V2_C01
#   S2        V2     V2_C01    <- V2 in S1 and S2: metadata error
#   S2        V3     V3_C01
# make_split() checks the data before the draw: it stops and names the cut
# clusters (key video, cluster_id), here V2_C01 only.
# Neighbour case, without the third row: S1 holds two whole videos, which is
# fine (a station can hold several videos): no error.
test_that("make_split: stops when a unit value cuts a cluster", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~cluster_id, ~station, ~species,
    "V1",   "V1_C01",    "S1",      "cod",
    "V2",   "V2_C01",    "S1",      "cod",
    "V2",   "V2_C01",    "S2",      "cod",
    "V3",   "V3_C01",    "S2",      "cod"
  )

  # V2_C01 is in S1 and S2: stop, and name it
  expect_error(
    make_split(det, split_unit = "station", prop_test = 0.5, seed = 1),
    "Cluster(s) cut between several units: V2_C01",
    fixed = TRUE
  )
  # Without the third row, each cluster is whole: no error
  expect_no_error(
    make_split(det[-3, ], split_unit = "station", prop_test = 0.5, seed = 1)
  )
})

# ---- Missing unit value: stop and name the videos ------------------------------
# A missing value (NA) in the unit column would be drawn as one more unit: all
# the detections without a unit, from different stations, would go to the
# same side together, without notice. Stop and name the videos, where the
# metadata must be fixed.
#   video  vessel  station
#   V1     B1      S1
#   V2     B1      NA        no station: no unit
#   V3     B2      S3
# Station split -> stop, naming the column and V2.
# Nested split, NA in vessel instead -> same stop, naming vessel.
# No neighbour case: the other tests run without NA, without error.
test_that("make_split: stops when the unit column has a missing value", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~cluster_id, ~vessel, ~station, ~species,
    "V1",   "V1_C01",    "B1",    "S1",      "cod",
    "V2",   "V2_C01",    "B1",    NA,        "cod",
    "V3",   "V3_C01",    "B2",    "S3",      "cod"
  )

  # NA in station: stop
  expect_error(
    make_split(det, "station", prop_test = 0.5, seed = 1),
    "Missing value(s) in station for video(s): V2",
    fixed = TRUE
  )

  # nested, NA in vessel (station filled in): stop, naming vessel
  det_nested <- det |>
    dplyr::mutate(station = c("S1", "S2", "S3"), vessel = c("B1", NA, "B2"))
  expect_error(
    make_split(det_nested, c("vessel", "station"), prop_test = 0.5, seed = 1),
    "Missing value(s) in vessel for video(s): V2",
    fixed = TRUE
  )
})

# ---- split_unit with more than two columns: stop -------------------------------
# One column, or two for a nested split. With three, the split is not nested:
# the combination of the three columns becomes the unit, and a vessel could
# land on two sides without notice.
#   video  vessel  station
#   V1     B1      S1
#   V2     B1      S2
#   V3     B2      S3
# split_unit with three columns (vessel, station, video) -> stop.
# No neighbour case: the other tests run with one and two columns, without
# error.
test_that("make_split: stops when split_unit has more than two columns", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~cluster_id, ~vessel, ~station, ~species,
    "V1",   "V1_C01",    "B1",    "S1",      "cod",
    "V2",   "V2_C01",    "B1",    "S2",      "cod",
    "V3",   "V3_C01",    "B2",    "S3",      "cod"
  )

  expect_error(
    make_split(det, c("vessel", "station", "video"), prop_test = 0.5, seed = 1),
    "split_unit takes one or two column names, not 3",
    fixed = TRUE
  )
})

# ---- Missing column: stop and name them all ------------------------------------
# Without a required column, dplyr stops deep inside an internal function,
# with an obscure message. make_split() names all the missing columns at once.
# Required: video, cluster_id, species, the split_unit column(s), and date
# with a cutoff.
#   video  cluster_id  species      (no station, no date)
#   V1     V1_C01      cod
#   V2     V2_C01      cod
# Split by station with a cutoff, join_metadata() forgotten -> stop, naming
# station and date.
# No neighbour case: the other tests run with all the columns, without error.
test_that("make_split: stops when a column is missing", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~cluster_id, ~species,
    "V1",   "V1_C01",    "cod",
    "V2",   "V2_C01",    "cod"
  )

  expect_error(
    make_split(det, "station", cutoff = as.Date("2020-07-01")),
    "Missing column(s) in det: station, date",
    fixed = TRUE
  )
})

# ---- Small strata: warn when a stratum sits whole on one side ------------------
# A rare species has few units. With round(prop * n), its share of test can
# fall to 0: all its units go to train, and the model is never evaluated on
# it. Not always an error (with a single station, nothing better can be
# done): make_split() does not stop, it warns and names each stratum whole on
# one side, with that side.
#   cod:  S1 to S5  round(0.2 * 5) = 1 in test, 4 in train  -> both sides
#   hake: S6, S7    round(0.2 * 2) = round(0.4) = 0 in test -> all in train
# Neighbour case, prop_test = 0.5: cod round(2.5) = 2 in test, hake
# round(1) = 1: both species on both sides, no warning.
# Neither case depends on the draw: the places are fixed by the rounding.
test_that("make_split: warns when a stratum sits whole on one side", {
  det <- tibble::tibble(
    video = paste0("V", 1:7),
    cluster_id = paste0("V", 1:7, "_C01"),
    station = paste0("S", 1:7),
    species = rep(c("cod", "hake"), times = c(5, 2))
  )

  # hake: no place in test, both stations in train
  expect_warning(
    make_split(det, split_unit = "station", prop_test = 0.2, seed = 1),
    "Stratum on a single side: hake (train)",
    fixed = TRUE
  )
  # prop_test = 0.5: each species on both sides, no warning
  expect_no_warning(
    make_split(det, split_unit = "station", prop_test = 0.5, seed = 1)
  )
})

# ---- Nested split: whole vessels in test, validation among the rest ------------
# split_unit = c("vessel", "station"): the test is drawn by vessel (a vessel
# never seen in training), the validation by station among the other
# vessels. The vessels are drawn without strata (too few of them); the
# stations of validation are stratified by dominant species (here a single
# species: one stratum).
#   vessel  stations
#   A       S1, S2, S3
#   B       S4
#   C       S5
# prop_test = 0.34: round(0.34 * 3 vessels) = 1 vessel, with all its stations.
# prop_val = 0.2: round(0.2 * 5 stations) = 1 station, among the vessels
# left (prop_val is a share of all the stations).
# Which vessel goes to test depends on the draw. The test checks what does
# not. Vessel A has 3 stations so that the old code (a draw of stations:
# round(0.34 * 5) = 2 in test) fails whatever the draw: no vessel has exactly
# 2 stations, so 2 stations never make a whole vessel.
test_that("make_split nested: whole vessels in test, validation among the rest", {
  det <- tibble::tibble(
    vessel = c("A", "A", "A", "B", "C"),
    station = paste0("S", 1:5),
    video = paste0("V", 1:5),
    cluster_id = paste0("V", 1:5, "_C01"),
    species = "cod"
  )
  s <- make_split(
    det,
    split_unit = c("vessel", "station"),
    prop_test = 0.34,
    prop_val = 0.2,
    seed = 1
  )

  # 1. One vessel in test, with all its stations
  test_rows <- dplyr::filter(s, side == "test")
  test_vessel <- unique(test_rows$vessel)
  expect_length(test_vessel, 1)
  expect_setequal(test_rows$station, det$station[det$vessel == test_vessel])

  # 2. One station in validation, not from the test vessel
  val_rows <- dplyr::filter(s, side == "validation")
  expect_equal(nrow(val_rows), 1)
  expect_false(val_rows$vessel %in% test_vessel)
})

# ---- Nested split: imposed vessels count in the share, the draw completes ------
# Nested, test_units are vessels and val_units stations. As with one unit,
# the imposed units count in the share, and the draw completes.
#   vessel  stations
#   A       S1, S2
#   B       S3
#   C       S4
#   D       S5
# 1. A split fully fixed by the lists. prop_test = 0.25, prop_val = 0.2:
#   test:       round(0.25 * 4 vessels) = 1 place. A and B are imposed: both
#               go to test, beyond the share. Nothing left to draw.
#   validation: round(0.2 * 5 stations) = 1 place, taken by S4 (imposed).
#   train:      S5.
# 2. The draw completes. prop_test = 0.5: round(0.5 * 4) = 2 places, only A
#   imposed: A plus one vessel drawn among B, C, D. Two vessels, not three.
test_that("make_split nested: imposed vessels count in the share, the draw completes", {
  det <- tibble::tibble(
    vessel = c("A", "A", "B", "C", "D"),
    station = paste0("S", 1:5),
    video = paste0("V", 1:5),
    cluster_id = paste0("V", 1:5, "_C01"),
    species = "cod"
  )

  # 1. Fully fixed by the lists
  s <- make_split(
    det,
    c("vessel", "station"),
    prop_test = 0.25,
    prop_val = 0.2,
    test_units = c("A", "B"),
    val_units = "S4",
    seed = 1
  )
  expect_equal(s$side, c("test", "test", "test", "validation", "train"))

  # 2. The draw completes
  s <- make_split(
    det,
    c("vessel", "station"),
    prop_test = 0.5,
    test_units = "A",
    seed = 1
  )
  test_vessels <- unique(s$vessel[s$side == "test"])
  expect_true("A" %in% test_vessels)
  expect_length(test_vessels, 2)
})

# ---- Nested split: the vessel of a validation station is not drawn for test ---
# A station imposed in validation must not end up in test with its vessel.
# So its vessel is taken out of the draw of the test vessels.
#   vessel  stations
#   A       S1
#   B       S2, S3     S2 imposed in validation
# prop_test = 0.5: 1 vessel. B is out of the draw: A goes to test.
# prop_val = 0.34: round(0.34 * 3) = 1 place, taken by S2. S3 goes to train.
# Without the rule, B is drawn once in two: one call could pass by chance.
# So the call is repeated with 20 seeds: all 20 draws avoid B by chance with
# a probability of (1/2)^20, less than one in a million.
test_that("make_split nested: the vessel of an imposed validation station is not drawn for test", {
  det <- tibble::tibble(
    vessel = c("A", "B", "B"),
    station = paste0("S", 1:3),
    video = paste0("V", 1:3),
    cluster_id = paste0("V", 1:3, "_C01"),
    species = "cod"
  )

  # Whatever the seed, B is out of the draw: A is the only vessel for test
  for (seed in 1:20) {
    s <- make_split(
      det,
      c("vessel", "station"),
      prop_test = 0.5,
      prop_val = 0.34,
      val_units = "S2",
      seed = seed
    )
    expect_equal(s$side, c("test", "validation", "train"))
  }
})

# ---- Nested split: contradicting lists -----------------------------------------
# Nested, a contradiction is a station imposed in validation while its
# vessel is imposed in test: it cannot be on both sides. make_split() stops
# and names the stations at fault.
#   vessel  stations
#   A       S1, S2      A imposed in test, S2 imposed in validation
#   B       S3
#   C       S4
# Neighbour case: val_units = "S3", on vessel B: no contradiction (A in test,
# S3 in validation, S4 in train).
# prop_test = 0.34: round(0.34 * 3) = 1 vessel, taken by A.
# prop_val = 0.25: round(0.25 * 4) = 1 station.
test_that("make_split nested: stops when a validation station is on a test vessel", {
  det <- tibble::tibble(
    vessel = c("A", "A", "B", "C"),
    station = paste0("S", 1:4),
    video = paste0("V", 1:4),
    cluster_id = paste0("V", 1:4, "_C01"),
    species = "cod"
  )

  # S2 is on vessel A: it cannot be in validation and in test
  expect_error(
    make_split(
      det,
      c("vessel", "station"),
      prop_test = 0.34,
      prop_val = 0.25,
      test_units = "A",
      val_units = "S2",
      seed = 1
    ),
    "Station(s) in val_units on a vessel of test_units: S2",
    fixed = TRUE
  )
  # S3 is on vessel B: no contradiction
  expect_no_error(
    make_split(
      det,
      c("vessel", "station"),
      prop_test = 0.34,
      prop_val = 0.25,
      test_units = "A",
      val_units = "S3",
      seed = 1
    )
  )
})

# ---- Nested split: no vessel left to draw for test -----------------------------
# The vessels holding a station imposed in validation are set aside from the
# draw of the test (previous tests). When they are all set aside, nothing is
# left to draw: make_split() stops with a clear message.
#   vessel  stations
#   A       S1, S2      S1 imposed in validation: A set aside
#   B       S3, S4      S3 imposed in validation: B set aside
# prop_test = 0.5: 1 vessel to draw, 0 left -> stop.
# Neighbour case: val_units = "S1" only. B is left: it goes to test, S1 to
# validation, S2 to train.
test_that("make_split nested: stops when no vessel is left to draw for test", {
  det <- tibble::tibble(
    vessel = c("A", "A", "B", "B"),
    station = paste0("S", 1:4),
    video = paste0("V", 1:4),
    cluster_id = paste0("V", 1:4, "_C01"),
    species = "cod"
  )

  # A and B both hold a validation station: no vessel left for test
  expect_error(
    make_split(
      det,
      c("vessel", "station"),
      prop_test = 0.5,
      prop_val = 0.5,
      val_units = c("S1", "S3"),
      seed = 1
    ),
    "Test needs 1 vessel(s) to draw, only 0 left: the vessels of val_units are set aside.",
    fixed = TRUE
  )
  # Only A is set aside: B goes to test
  expect_no_error(
    make_split(
      det,
      c("vessel", "station"),
      prop_test = 0.5,
      prop_val = 0.25,
      val_units = "S1",
      seed = 1
    )
  )
})

# ---- Nested split: validation asks for more stations than left ---------------
# prop_val is a share of ALL the stations, test included. When a big vessel
# goes to test, the places of validation can be more than the stations left:
# make_split() stops with a clear message.
#   vessel  stations
#   A       S1, S2, S3     imposed in test
#   B       S4
#   C       S5
# prop_test = 0.34: 1 place, taken by A. prop_val = 0.6: round(0.6 * 5) = 3
# places, but only 2 stations left outside A -> stop. The shares add up to
# 0.94, less than 1: their sum does not tell whether the split is possible.
# Neighbour case: prop_val = 0.2, 1 place for 2 stations: no error.
test_that("make_split nested: stops when validation asks for more stations than left", {
  det <- tibble::tibble(
    vessel = c("A", "A", "A", "B", "C"),
    station = paste0("S", 1:5),
    video = paste0("V", 1:5),
    cluster_id = paste0("V", 1:5, "_C01"),
    species = "cod"
  )

  # 3 places in validation, 2 stations left outside vessel A: stop
  expect_error(
    make_split(
      det,
      c("vessel", "station"),
      prop_test = 0.34,
      prop_val = 0.6,
      test_units = "A",
      seed = 1
    ),
    "Validation asks for 3 station(s), only 2 left outside the test vessels.",
    fixed = TRUE
  )
  # 1 place, 2 stations left: no error
  expect_no_error(
    make_split(
      det,
      c("vessel", "station"),
      prop_test = 0.34,
      prop_val = 0.2,
      test_units = "A",
      seed = 1
    )
  )
})

# ---- Nested split: warn when a stratum sits whole on one side -----------------
# Nested, the warning reads the dominant species of each station, not of
# each vessel: a vessel mixes species, its dominant one hides the others.
#   vessel  station  species  side
#   A       S1        cod      train
#   B       S2        cod      test   B imposed in test
#   B       S3        hake     test
# cod on both sides, hake only in test -> warning "hake (test)".
# Read by vessel, A and B would both be cod (tie on B: alphabetical order),
# on both sides: no warning. The test fails if the warning reads vessels.
# prop_test = 0.2 (default): round(0.2 * 2) = 0 place, B imposed beyond the
# share. Nothing is drawn: the sides do not depend on the draw.
# Neighbour case: S4 (hake) on vessel A, in train -> hake on both sides, no
# warning.
test_that("make_split nested: warns when a stratum sits whole on one side", {
  # fmt: skip
  det <- tibble::tribble(
    ~vessel, ~station, ~video, ~cluster_id, ~species,
    "A",     "S1",      "V1",   "V1_C01",    "cod",
    "B",     "S2",      "V2",   "V2_C01",    "cod",
    "B",     "S3",      "V3",   "V3_C01",    "hake"
  )

  # hake only on vessel B, imposed in test
  expect_warning(
    make_split(det, c("vessel", "station"), test_units = "B", seed = 1),
    "Stratum on a single side: hake (test)",
    fixed = TRUE
  )
  # S4 brings hake to train: no warning
  det_t4 <- tibble::add_row(
    det,
    vessel = "A",
    station = "S4",
    video = "V4",
    cluster_id = "V4_C01",
    species = "hake"
  )
  expect_no_warning(
    make_split(det_t4, c("vessel", "station"), test_units = "B", seed = 1)
  )
})

# ---- Time cutoff: sides by date, no draw ----------------------------------------
# With cutoff, nothing is drawn: each station goes to the side of its date.
# One cutoff: before it, train; from it on (>=), test.
#   station  date        side
#   S1        2020-06-01  train
#   S2        2020-07-01  test    on the cutoff: the most recent side
#   S3        2020-08-01  test
# The sides do not depend on the draw: the test checks each row. prop_test
# keeps its default value: with a cutoff, it is not used.
test_that("make_split cutoff: before the cutoff in train, from it on in test", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~cluster_id, ~station, ~species, ~date,
    "V1",   "V1_C01",    "S1",      "cod",    as.Date("2020-06-01"),
    "V2",   "V2_C01",    "S2",      "cod",    as.Date("2020-07-01"),
    "V3",   "V3_C01",    "S3",      "cod",    as.Date("2020-08-01")
  )
  s <- make_split(det, split_unit = "station", cutoff = as.Date("2020-07-01"))

  # det unchanged, plus side
  expect_equal(dplyr::select(s, -side), det)
  # S2 sits on the cutoff: test
  expect_equal(s$side, c("train", "test", "test"))
})

# ---- Time cutoff: two cutoffs, three sides ------------------------------------
# With two cutoffs: before the first, train; from the first on (>=), until the
# second, validation; from the second on (>=), test. Test is the most recent:
# the model is evaluated on what comes after all the rest.
#   station  date        side
#   S1        2020-06-01  train
#   S2        2020-07-01  validation  on the first cutoff
#   S3        2020-08-01  validation
#   S4        2020-09-01  test        on the second cutoff
#   S5        2020-10-01  test
test_that("make_split cutoff: two cutoffs give train, validation and test", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~cluster_id, ~station, ~species, ~date,
    "V1",   "V1_C01",    "S1",      "cod",    as.Date("2020-06-01"),
    "V2",   "V2_C01",    "S2",      "cod",    as.Date("2020-07-01"),
    "V3",   "V3_C01",    "S3",      "cod",    as.Date("2020-08-01"),
    "V4",   "V4_C01",    "S4",      "cod",    as.Date("2020-09-01"),
    "V5",   "V5_C01",    "S5",      "cod",    as.Date("2020-10-01")
  )
  s <- make_split(
    det,
    split_unit = "station",
    cutoff = as.Date(c("2020-07-01", "2020-09-01"))
  )

  # det unchanged, plus side
  expect_equal(dplyr::select(s, -side), det)
  # S2 and S4 sit on a cutoff: the most recent side
  expect_equal(
    s$side,
    c("train", "validation", "validation", "test", "test")
  )
})

# ---- Time cutoff: stop when a cutoff falls inside a unit ----------------------
# A unit can have several dates (a station over several days): no problem as
# long as all its dates are on the same side. When a cutoff falls between two
# of its dates, the unit would have two sides: make_split() stops and names
# it, as for a cut cluster.
#   station  video  date
#   S1        V1     2020-06-30
#   S1        V2     2020-07-01
#   S2        V3     2020-08-01
# Cutoff on 2020-07-01: S1 has a day on each side -> stop.
# Neighbour case, cutoff on 2020-08-01: both days of S1 are before it -> no
# error, S1 goes whole to train.
test_that("make_split cutoff: stops when a cutoff falls inside a unit", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~cluster_id, ~station, ~species, ~date,
    "V1",   "V1_C01",    "S1",      "cod",    as.Date("2020-06-30"),
    "V2",   "V2_C01",    "S1",      "cod",    as.Date("2020-07-01"),
    "V3",   "V3_C01",    "S2",      "cod",    as.Date("2020-08-01")
  )

  # the cutoff falls inside S1: stop
  expect_error(
    make_split(det, split_unit = "station", cutoff = as.Date("2020-07-01")),
    "Unit(s) cut by a cutoff: S1",
    fixed = TRUE
  )
  # both days of S1 before the cutoff: S1 whole in train
  s <- make_split(det, split_unit = "station", cutoff = as.Date("2020-08-01"))
  expect_equal(s$side, c("train", "train", "test"))
})

# ---- Time cutoff: imposed lists refused ---------------------------------------
# With a cutoff, the date gives the side. An imposed unit would contradict
# it: S1 (June) imposed in test would put the test before the train, and the
# model would be evaluated on the past, not on what comes next. Both lists
# stop, so that they are never ignored without notice. No neighbour case: the
# cutoff tests above run without lists, without error.
test_that("make_split cutoff: stops when imposed lists are given", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~cluster_id, ~station, ~species, ~date,
    "V1",   "V1_C01",    "S1",      "cod",    as.Date("2020-06-01"),
    "V2",   "V2_C01",    "S2",      "cod",    as.Date("2020-08-01"),
    "V3",   "V3_C01",    "S3",      "cod",    as.Date("2020-10-01")
  )
  cutoffs <- as.Date(c("2020-07-01", "2020-09-01"))

  # a unit imposed in test: stop
  expect_error(
    make_split(det, "station", cutoff = cutoffs, test_units = "S1"),
    "test_units and val_units cannot be used with cutoff",
    fixed = TRUE
  )
  # a unit imposed in validation: stop
  expect_error(
    make_split(det, "station", cutoff = cutoffs, val_units = "S3"),
    "test_units and val_units cannot be used with cutoff",
    fixed = TRUE
  )
})

# ---- Time cutoff: draw arguments refused --------------------------------------
# With a cutoff, nothing is drawn: prop_test, prop_val and seed have no
# effect. Written in the call, they let the user believe in a share or a
# draw: prop_test = 0.3 does not give 30 % of test, and another seed does not
# give another split. Each of the three stops when it is written in the call,
# even with its default value (prop_test = 0.2 or seed = 1): what counts is
# that the user wrote it.
# Neighbour case: the same call without these arguments, no error.
test_that("make_split cutoff: stops when prop_test, prop_val or seed are given", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~cluster_id, ~station, ~species, ~date,
    "V1",   "V1_C01",    "S1",      "cod",    as.Date("2020-06-01"),
    "V2",   "V2_C01",    "S2",      "cod",    as.Date("2020-08-01")
  )
  cutoff <- as.Date("2020-07-01")
  msg <- "prop_test, prop_val and seed are not used with cutoff"

  # each argument written in the call: stop
  expect_error(
    make_split(det, "station", cutoff = cutoff, prop_test = 0.3),
    msg,
    fixed = TRUE
  )
  expect_error(
    make_split(det, "station", cutoff = cutoff, prop_val = 0.2),
    msg,
    fixed = TRUE
  )
  # seed = 1 is the default value: written, it still stops
  expect_error(
    make_split(det, "station", cutoff = cutoff, seed = 1),
    msg,
    fixed = TRUE
  )
  # without these arguments: no error
  expect_no_error(make_split(det, "station", cutoff = cutoff))
})

# ---- Time cutoff: stop when validation is empty with two cutoffs -------------
# With two cutoffs, validation is expected (prop_val is refused with a cutoff).
# When no unit falls between the two dates, validation is empty: stop, as for
# the draw.
#   station  date
#   S1        2020-06-01
#   S2        2020-10-01
# Cutoffs on 2020-07-01 and 2020-09-01: nothing between them -> stop.
# Neighbour case, one cutoff on 2020-07-01: one cutoff gives only train and
# test, so validation is not expected -> no error.
# The expected text starts with "Empty side(s):", as in the draw test above.
test_that("make_split cutoff: stops when validation is empty with two cutoffs", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~cluster_id, ~station, ~species, ~date,
    "V1",   "V1_C01",    "S1",      "cod",    as.Date("2020-06-01"),
    "V2",   "V2_C01",    "S2",      "cod",    as.Date("2020-10-01")
  )

  # two cutoffs, nothing between them: stop
  expect_error(
    make_split(
      det,
      "station",
      cutoff = as.Date(c("2020-07-01", "2020-09-01"))
    ),
    "Empty side(s): validation",
    fixed = TRUE
  )
  # one cutoff: validation not expected
  expect_no_error(
    make_split(det, "station", cutoff = as.Date("2020-07-01"))
  )
})

# ---- Time cutoff: nested split_unit refused ----------------------------------
# With a cutoff, each unit gets its side from its date. With a nested
# split_unit (vessel, station), the date is read per station, so the two
# stations of a vessel can land on both sides: the vessel is cut, without
# notice.
#   vessel  station  date
#   B1      S1        2020-06-01
#   B1      S2        2020-08-01
#   B2      S3        2020-08-01
# Cutoff on 2020-07-01: S1 in train, S2 in test, so B1 on both sides -> stop.
# No neighbour case: the cutoff tests above run with one column, without
# error.
test_that("make_split cutoff: stops with a nested split_unit", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~cluster_id, ~vessel, ~station, ~species, ~date,
    "V1",   "V1_C01",    "B1",    "S1",      "cod",    as.Date("2020-06-01"),
    "V2",   "V2_C01",    "B1",    "S2",      "cod",    as.Date("2020-08-01"),
    "V3",   "V3_C01",    "B2",    "S3",      "cod",    as.Date("2020-08-01")
  )

  expect_error(
    make_split(
      det,
      split_unit = c("vessel", "station"),
      cutoff = as.Date("2020-07-01")
    ),
    "cutoff cannot be used with a nested split_unit",
    fixed = TRUE
  )
})

# ---- Time cutoff: stop when a unit has a missing date --------------------------
# With a cutoff, the date gives the side. A missing date (NA) has no side:
# NA >= cutoff gives NA, case_when() takes it as FALSE, and the row would fall
# into train without notice.
#   station  date
#   S1        2020-06-01
#   S2        NA          no date: which side? unknown
#   S3        2020-08-01
# Cutoff on 2020-07-01 -> stop, naming S2.
# No neighbour case: the cutoff tests above run with all dates, without error.
test_that("make_split cutoff: stops when a unit has a missing date", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~cluster_id, ~station, ~species, ~date,
    "V1",   "V1_C01",    "S1",      "cod",    as.Date("2020-06-01"),
    "V2",   "V2_C01",    "S2",      "cod",    as.Date(NA),
    "V3",   "V3_C01",    "S3",      "cod",    as.Date("2020-08-01")
  )

  expect_error(
    make_split(det, "station", cutoff = as.Date("2020-07-01")),
    "Missing date(s) in unit(s): S2",
    fixed = TRUE
  )
})

# ---- Time cutoff: stop with more than two cutoffs ------------------------------
# Only the first and the last cutoffs are read (min(), max()): a third one
# would be ignored without notice.
#   station  date
#   S1        2020-06-01
#   S2        2020-08-01
#   S3        2020-10-01
# Three cutoffs (2020-07-01, 2020-09-01, 2020-11-01): only the first and the
# last would count -> stop. Here, the old code also stopped, but on an empty
# test, which points to the wrong cause.
# No neighbour case: the tests above run with one and two cutoffs, without
# error.
test_that("make_split cutoff: stops with more than two cutoffs", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~cluster_id, ~station, ~species, ~date,
    "V1",   "V1_C01",    "S1",      "cod",    as.Date("2020-06-01"),
    "V2",   "V2_C01",    "S2",      "cod",    as.Date("2020-08-01"),
    "V3",   "V3_C01",    "S3",      "cod",    as.Date("2020-10-01")
  )

  expect_error(
    make_split(
      det,
      "station",
      cutoff = as.Date(c("2020-07-01", "2020-09-01", "2020-11-01"))
    ),
    "cutoff takes one or two dates, not 3",
    fixed = TRUE
  )
})

# ---- Time cutoff: stop when cutoff or column date is not a Date ---------------
# A Date compared with text converts the text with a silent as.Date():
# "2020-07-01" works, but "01/07/2020" is read as year 1, and a station of
# October 2020 would go to train without notice. Only the class Date is
# accepted, for cutoff and for column date of det, even text that would work.
#   station  date
#   S1        2020-06-01
#   S2        2020-08-01
# cutoff as text "2020-07-01", date as Date -> stop, naming cutoff.
# cutoff as Date, date as text -> stop, naming column date.
# No neighbour case: the tests above run with Dates, without error.
test_that("make_split cutoff: stops when cutoff or column date is not a Date", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~cluster_id, ~station, ~species, ~date,
    "V1",   "V1_C01",    "S1",      "cod",    as.Date("2020-06-01"),
    "V2",   "V2_C01",    "S2",      "cod",    as.Date("2020-08-01")
  )

  # cutoff as text: stop
  expect_error(
    make_split(det, "station", cutoff = "2020-07-01"),
    "cutoff must be a Date",
    fixed = TRUE
  )

  # column date as text (French writing): stop
  det_text <- dplyr::mutate(det, date = c("01/06/2020", "01/08/2020"))
  expect_error(
    make_split(det_text, "station", cutoff = as.Date("2020-07-01")),
    "Column date must be a Date",
    fixed = TRUE
  )
})

# ---- Time cutoff: stop when train or test is empty -----------------------------
# With a cutoff, train and test are always expected. A cutoff after all the
# dates leaves test empty; a cutoff before all the dates leaves train empty.
# The hint points to the dates, not to prop.
#   station  date
#   S1        2020-06-01
#   S2        2020-08-01
# Cutoff on 2020-12-01: both before it -> test empty.
# Cutoff on 2020-01-01: both from it on -> train empty.
# No neighbour case: the cutoff tests above have both sides, without error.
test_that("make_split cutoff: stops when train or test is empty", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~cluster_id, ~station, ~species, ~date,
    "V1",   "V1_C01",    "S1",      "cod",    as.Date("2020-06-01"),
    "V2",   "V2_C01",    "S2",      "cod",    as.Date("2020-08-01")
  )

  # cutoff after all the dates: test empty
  expect_error(
    make_split(det, "station", cutoff = as.Date("2020-12-01")),
    "Empty side(s): test. Check the cutoff dates",
    fixed = TRUE
  )
  # cutoff before all the dates: train empty
  expect_error(
    make_split(det, "station", cutoff = as.Date("2020-01-01")),
    "Empty side(s): train. Check the cutoff dates",
    fixed = TRUE
  )
})

# ---- Time cutoff: warn when a stratum sits whole on one side -------------------
# With a cutoff, the dates give the sides: a species seen only before the
# cutoff (or only after) sits whole on one side. Same warning as the draw.
#   station  species  date        side
#   S1        cod      2020-06-01  train
#   S2        hake     2020-06-15  train
#   S3        cod      2020-08-01  test
# cutoff 2020-07-01: cod on both sides, hake only before -> "hake (train)".
# Nothing is drawn: the sides do not depend on the draw.
# Neighbour case: S4 (hake) on 2020-08-15, after the cutoff -> hake on both
# sides, no warning.
test_that("make_split cutoff: warns when a stratum sits whole on one side", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~cluster_id, ~station, ~species, ~date,
    "V1",   "V1_C01",    "S1",      "cod",    as.Date("2020-06-01"),
    "V2",   "V2_C01",    "S2",      "hake",   as.Date("2020-06-15"),
    "V3",   "V3_C01",    "S3",      "cod",    as.Date("2020-08-01")
  )

  # hake only before the cutoff: train
  expect_warning(
    make_split(det, "station", cutoff = as.Date("2020-07-01")),
    "Stratum on a single side: hake (train)",
    fixed = TRUE
  )
  # S4 brings hake after the cutoff: no warning
  det_t4 <- tibble::add_row(
    det,
    video = "V4",
    cluster_id = "V4_C01",
    station = "S4",
    species = "hake",
    date = as.Date("2020-08-15")
  )
  expect_no_warning(
    make_split(det_t4, "station", cutoff = as.Date("2020-07-01"))
  )
})
