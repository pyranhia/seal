# =============================================================================
# find_duplicate_images(): the images present more than once in a folder
# =============================================================================
# J2 bloc 5, step "Lire et contrôler l'export": the same image can sit in two
# folders, under two names (FishTrack23: 9 150 images, 9 148 fingerprints).
# Two copies can end up on two sides of the split. The participants pass the
# inventory of their images (inventory_files(), then filter() on the
# extension) and the folder. find_duplicate_images() returns one row per
# image that has at least one copy, with its MD5 fingerprint: two files with
# the same fingerprint have the same content, whatever their name.
#
# The images of the DIVE-like set are all empty (0 bytes), so they all have
# the same fingerprint: the tests write their own small files in a temporary
# folder.

# ---- One row per copy, copies side by side ----------------------------------
# Three files: a1.jpg and b7.jpg have the same content under two names, in two
# folders; c1.jpg differs. The two copies come out, with the same fingerprint,
# and c1.jpg does not.
test_that("find_duplicate_images() returns the copies with their fingerprint", {
  dir <- withr::local_tempdir()
  dir.create(file.path(dir, "A"))
  dir.create(file.path(dir, "B"))
  writeLines("fish", file.path(dir, "A", "a1.jpg"))
  writeLines("fish", file.path(dir, "B", "b7.jpg"))
  writeLines("background", file.path(dir, "A", "c1.jpg"))
  files <- inventory_files(dir)

  dup <- find_duplicate_images(files, dir)

  # the columns of the inventory, plus md5
  expect_named(dup, c("path", "name", "extension", "size", "md5"))
  # the two copies, not c1.jpg
  expect_equal(dup$path, c("A/a1.jpg", "B/b7.jpg"))
  # one fingerprint for both
  expect_equal(dup$md5[1], dup$md5[2])
})

# ---- No copy: an empty table ------------------------------------------------
# Neighbour case: two different files. No row, but the same columns, so that
# the script can count the rows without a special case.
test_that("find_duplicate_images() returns no row when there is no copy", {
  dir <- withr::local_tempdir()
  writeLines("fish", file.path(dir, "a1.jpg"))
  writeLines("background", file.path(dir, "c1.jpg"))
  files <- inventory_files(dir)

  dup <- find_duplicate_images(files, dir)

  expect_named(dup, c("path", "name", "extension", "size", "md5"))
  expect_equal(nrow(dup), 0)
})

# ---- A file not found stops the function -------------------------------------
# tools::md5sum() gives NA, with no error, for a file it does not find (wrong
# folder given with the inventory). All the NA would then look like copies of
# each other. The function stops and names the files it did not find.
test_that("find_duplicate_images() stops and names the files not found", {
  dir <- withr::local_tempdir()
  writeLines("fish", file.path(dir, "a1.jpg"))
  files <- inventory_files(dir)
  other_dir <- withr::local_tempdir()

  expect_error(
    find_duplicate_images(files, other_dir),
    "File(s) not found in dir: a1.jpg",
    fixed = TRUE
  )
})
