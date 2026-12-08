# =============================================================================
# truncate_train(): cap the number of train images of the too common species
# =============================================================================
# J2 blocs 2 and 5: the participants truncate the train of their split in one
# call (decisions of the 26/11/2026 and 27/11/2026):
# - by image, never by detection nor by track: an image keeps all its fish;
# - train only, after the split: validation and test stay as they are;
# - a species with more than `cap` images in train has a step
#   k = ceiling(n_images / cap);
# - an image can be removed only if all its species are above the cap: an
#   image with a species under the cap is always kept;
# - an image with several species takes the largest step of its species;
# - one image in k is kept, regularly spaced in each video (order of the
#   frames), counted apart for each combination of species (A alone, B alone,
#   A and B together);
# - the rows with species NA (videos without detection) stay.
#
# The tests use small tables written by hand: the images are (video,
# frame_id) couples.

# ---- One image in k, in each video, by image ---------------------------------
# Species A: 8 images in train, 4 in V1 and 4 in V2. cap = 4: k = 8 / 4 = 2,
# one image in 2 is kept in each video, the first one included: frames 1 and
# 3 of V1, frames 1 and 3 of V2. Frame 1 of V1 holds two fish of A: both stay
# (by image, not by detection).
# Neighbour case: species B, 1 image, under the cap: kept.
test_that("truncate_train() keeps one image in k of each video", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~frame_id, ~species, ~side,
    "V1",   1,         "A",      "train",
    "V1",   1,         "A",      "train",
    "V1",   2,         "A",      "train",
    "V1",   3,         "A",      "train",
    "V1",   4,         "A",      "train",
    "V2",   1,         "A",      "train",
    "V2",   2,         "A",      "train",
    "V2",   3,         "A",      "train",
    "V2",   4,         "A",      "train",
    "V2",   5,         "B",      "train"
  )

  out <- truncate_train(det, cap = 4)

  # the rows of det, in the same order, without frames 2 and 4 of A
  expect_equal(out, det[c(1, 2, 4, 6, 8, 10), ])
})

# ---- An image with a species under the cap is always kept --------------------
# Species A: 6 images, cap = 2: k = 3. Frame 2 also holds B, 1 image, under
# the cap: it cannot be removed, and it does not count in the one-in-k: the
# images that can be removed are 1, 3, 4, 5, 6, and one in 3 is kept (1 and
# 5). Frame 2 stays with its two fish.
test_that("truncate_train() keeps the images with a species under the cap", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~frame_id, ~species, ~side,
    "V1",   1,         "A",      "train",
    "V1",   2,         "A",      "train",
    "V1",   2,         "B",      "train",
    "V1",   3,         "A",      "train",
    "V1",   4,         "A",      "train",
    "V1",   5,         "A",      "train",
    "V1",   6,         "A",      "train"
  )

  out <- truncate_train(det, cap = 2)

  expect_equal(out$frame_id, c(1, 2, 2, 5))
})

# ---- Two species above the cap share images ----------------------------------
# cap = 2. In V1: frames 1 to 4 hold A alone, frames 5 to 8 hold A and B,
# frames 9 and 10 hold B alone.
# - A: 8 images, k = ceiling(8 / 2) = 4. B: 6 images, k = ceiling(6 / 2) = 3.
# - A and B are both above the cap: frames 5 to 8 can be removed, with the
#   largest step, 4.
# - Each combination has its own count: A alone (1 to 4, k = 4) keeps 1;
#   A and B (5 to 8, k = 4) keeps 5; B alone (9 and 10, k = 3) keeps 9.
# Kept: frames 1, 5 and 9, with all their fish.
# With a single count for the whole video, B alone would keep 10, not 9.
test_that("truncate_train() removes images where all species are above the cap", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~frame_id, ~species, ~side,
    "V1",   1,         "A",      "train",
    "V1",   2,         "A",      "train",
    "V1",   3,         "A",      "train",
    "V1",   4,         "A",      "train",
    "V1",   5,         "A",      "train",
    "V1",   5,         "B",      "train",
    "V1",   6,         "A",      "train",
    "V1",   6,         "B",      "train",
    "V1",   7,         "A",      "train",
    "V1",   7,         "B",      "train",
    "V1",   8,         "A",      "train",
    "V1",   8,         "B",      "train",
    "V1",   9,         "B",      "train",
    "V1",   10,        "B",      "train"
  )

  out <- truncate_train(det, cap = 2)

  expect_equal(out$frame_id, c(1, 5, 5, 9))
})

# ---- Two videos, mixed combinations, a protected image ------------------------
# cap = 4. Species A and B above the cap, C under it. The combinations
# alternate inside each video, V2 comes before V1 in the table, and frame 1 of
# V1 holds two fish of A.
#
#   V1: 1 A, 2 AB, 3 A, 4 B, 5 AB, 6 A, 7 AC, 8 A, 9 B, 10 AB, 11 A, 12 B
#   V2: 1 A, 2 A, 3 AB, 4 B, 5 A, 6 AB
#
# - A: 9 images in V1 + 5 in V2 = 14, k = ceiling(14 / 4) = 4.
# - B: 6 + 3 = 9, k = ceiling(9 / 4) = 3.
# - C: 1 image, under the cap: frame 7 of V1 is kept, and does not count.
# - V1, A alone (1, 3, 6, 8, 11), k = 4: keeps 1 and 11.
# - V1, A and B (2, 5, 10), largest step 4: keeps 2.
# - V1, B alone (4, 9, 12), k = 3: keeps 4.
# - V2, A alone (1, 2, 5): keeps 1. A and B (3, 6): keeps 3. B alone (4):
#   keeps 4.
# Kept: frames 1, 2, 4, 7, 11 of V1 and 1, 3, 4 of V2, with all their fish,
# in the order of det.
test_that("truncate_train() counts each combination apart, in each video", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~frame_id, ~species, ~side,
    "V2",   1,         "A",      "train",
    "V2",   2,         "A",      "train",
    "V2",   3,         "A",      "train",
    "V2",   3,         "B",      "train",
    "V2",   4,         "B",      "train",
    "V2",   5,         "A",      "train",
    "V2",   6,         "A",      "train",
    "V2",   6,         "B",      "train",
    "V1",   1,         "A",      "train",
    "V1",   1,         "A",      "train",
    "V1",   2,         "A",      "train",
    "V1",   2,         "B",      "train",
    "V1",   3,         "A",      "train",
    "V1",   4,         "B",      "train",
    "V1",   5,         "A",      "train",
    "V1",   5,         "B",      "train",
    "V1",   6,         "A",      "train",
    "V1",   7,         "A",      "train",
    "V1",   7,         "C",      "train",
    "V1",   8,         "A",      "train",
    "V1",   9,         "B",      "train",
    "V1",   10,        "A",      "train",
    "V1",   10,        "B",      "train",
    "V1",   11,        "A",      "train",
    "V1",   12,        "B",      "train"
  )

  out <- truncate_train(det, cap = 4)

  # the rows of det, in the same order, for the kept images only
  expect_equal(out, det[c(1, 3, 4, 5, 9, 10, 11, 12, 14, 18, 19, 24), ])
})

# ---- Validation, test and rows with species NA are not touched ----------------
# Species A: 4 images in train (cap = 2, k = 2), and 4 images in validation and
# in test, which do not count. V4 is a video without detection (species NA,
# frame_id NA): its row stays.
test_that("truncate_train() leaves validation, test and the NA rows", {
  # fmt: skip
  det <- tibble::tribble(
    ~video, ~frame_id, ~species, ~side,
    "V1",   1,         "A",      "train",
    "V1",   2,         "A",      "train",
    "V1",   3,         "A",      "train",
    "V1",   4,         "A",      "train",
    "V2",   1,         "A",      "validation",
    "V2",   2,         "A",      "validation",
    "V3",   1,         "A",      "test",
    "V3",   2,         "A",      "test",
    "V4",   NA,        NA,       "train"
  )

  out <- truncate_train(det, cap = 2)

  # train: frames 1 and 3 of V1, and the row of V4
  expect_equal(out, det[c(1, 3, 5:9), ])
})
