# =============================================================================
# truncate_train(): cap the number of train images of the too common species
# =============================================================================
# J2 bloc 5: the participants truncate the train of their split in one call.
# They wrote the same steps by hand in bloc 2 (decisions of the 26/11/2026 and
# 27/11/2026, simplified on the 05/12/2026):
# - by image, never by detection nor by track: an image keeps all its fish;
# - train only, after the split: validation and test stay as they are;
# - a species with more than `cap` images in train keeps one image in k,
#   k = ceiling(n_images / cap), regularly spaced in each video (order of the
#   frames);
# - only the images with a single species can be removed: an image with two
#   species is always kept;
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

# ---- An image with two species is always kept --------------------------------
# Species A: 6 images, cap = 2: k = 3. Frame 2 also holds B: it cannot be
# removed, and it does not count in the one-in-k: the images that can be
# removed are 1, 3, 4, 5, 6, and one in 3 is kept (1 and 5). Frame 2 stays
# with its two fish.
test_that("truncate_train() keeps the images with several species", {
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
