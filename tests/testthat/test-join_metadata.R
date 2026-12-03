# =============================================================================
# join_metadata(): add the metadata of each video to its detections
# =============================================================================
# Before a split by vessel or station, each detection needs the metadata of
# its video. join_metadata() joins them by the column video. The only thing
# it assumes about meta is that column: the other columns pass through as
# they are.

# ---- The columns of meta are added, rows unchanged -------------------------------
# Two videos, two rows of metadata. Each detection gets the station of its
# video. The rows of det keep their number and their order: V2 comes first in
# det, it stays first.
#   video  track_id      video  station
#   V2     0             V1     S1
#   V1     0             V2     S2
#   V1     1
test_that("join_metadata: the columns of meta are added, rows unchanged", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~track_id,
    "V2",   0,
    "V1",   0,
    "V1",   1
  )
  # fmt: skip
  meta <- tibble::tribble(
    ~video, ~station,
    "V1",   "S1",
    "V2",   "S2"
  )
  joined <- join_metadata(det, meta)
  # fmt: skip
  expected <- tibble::tribble(
    ~video, ~track_id, ~station,
    "V2",   0,         "S2",
    "V1",   0,         "S1",
    "V1",   1,         "S1"
  )
  expect_equal(joined, expected)
})

# ---- Stop when a video has no metadata ------------------------------------------
# left_join() keeps every row of det: a video missing from meta would get NA
# in every column of meta, with no warning, and fall into an NA group at the
# split. Here meta writes "v2" instead of "V2", as a typo in a spreadsheet
# would: V2 has no metadata, the function stops and names it. V3 checks
# that every missing video is named, not only the first.
#   video in det   video in meta
#   V1             V1
#   V2             v2      -> V2 has no metadata
#   V3                     -> V3 has no metadata
test_that("join_metadata: stop when a video has no metadata", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~track_id,
    "V1",   0,
    "V2",   0,
    "V3",   0
  )
  # fmt: skip
  meta <- tibble::tribble(
    ~video, ~station,
    "V1",   "S1",
    "v2",   "S2"
  )
  # The typo shows twice: "v2" in a message (in meta, not in det, see the
  # next test), then V2 in the error. expect_message() catches the message,
  # expect_error() the error.
  expect_message(
    expect_error(
      join_metadata(det, meta),
      "Video(s) without metadata: V2, V3",
      fixed = TRUE
    ),
    "Video(s) of meta not in det: v2",
    fixed = TRUE
  )
})

# ---- A message names the videos of meta missing from det -------------------------
# A row of meta whose video is not in det does not harm the split, so no stop.
# But it is often the other half of a typo: "v2" in meta, "V2" in det. A
# message names these videos, and the join goes on.
#   video in det   video in meta
#   V1             V1
#                  V9      -> in meta only: named in a message
test_that("join_metadata: a message names the videos of meta missing from det", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~track_id,
    "V1",   0
  )
  # fmt: skip
  meta <- tibble::tribble(
    ~video, ~station,
    "V1",   "S1",
    "V9",   "S9"
  )
  expect_message(
    joined <- join_metadata(det, meta),
    "Video(s) of meta not in det: V9",
    fixed = TRUE
  )
  # The join goes on: V9 adds no row.
  expect_equal(nrow(joined), 1)
})

# ---- Stop when a video has several rows in meta ----------------------------------
# left_join() copies a detection once per matching row of meta: with V1 twice
# in meta, every detection of V1 would be there twice, with two stations.
# The function stops and names each video once, even V2, written three times.
#   video in meta
#   V1    S1
#   V1    S9      -> V1 twice
#   V2    S2
#   V2    S2
#   V2    S2      -> V2 three times, named once
test_that("join_metadata: stop when a video has several rows in meta", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~track_id,
    "V1",   0,
    "V2",   0
  )
  # fmt: skip
  meta <- tibble::tribble(
    ~video, ~station,
    "V1",   "S1",
    "V1",   "S9",
    "V2",   "S2",
    "V2",   "S2",
    "V2",   "S2"
  )
  expect_error(
    join_metadata(det, meta),
    "Video(s) with several rows in meta: V1, V2",
    fixed = TRUE
  )
})
