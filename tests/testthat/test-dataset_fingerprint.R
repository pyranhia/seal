# =============================================================================
# Tests of dataset_fingerprint(): one fingerprint for a folder of files
# =============================================================================
# The folder stands for what VIAME receives (image lists, labels.txt...). Two
# runs with the same fingerprint were trained on the same files.
#
# The tests never check the exact value of a fingerprint ("3f2a..."): it cannot
# be guessed without running the function. They compare fingerprints instead.

test_that("the fingerprint changes when a file's content changes", {
  # A temporary folder, deleted at the end of the test, with two small files
  # standing for what VIAME receives: a list of images and a labels file.
  dir <- withr::local_tempdir()
  readr::write_lines(c("img/a.png", "img/b.png"), file.path(dir, "train.txt"))
  readr::write_lines(c("cod", "hake"), file.path(dir, "labels.txt"))

  # Computed twice on the same folder: same fingerprint.
  before <- dataset_fingerprint(dir)
  expect_identical(dataset_fingerprint(dir), before)

  # One species changed in labels.txt: the fingerprint changes.
  readr::write_lines(c("cod", "whiting"), file.path(dir, "labels.txt"))
  expect_false(dataset_fingerprint(dir) == before)
})

test_that("the fingerprint changes when a file is added or removed", {
  dir <- withr::local_tempdir()
  readr::write_lines(c("img/a.png", "img/b.png"), file.path(dir, "train.txt"))
  readr::write_lines(c("cod", "hake"), file.path(dir, "labels.txt"))
  before <- dataset_fingerprint(dir)

  # A validation list added next to the others: the fingerprint changes.
  readr::write_lines("img/c.png", file.path(dir, "validation.txt"))
  added <- dataset_fingerprint(dir)
  expect_false(added == before)

  # The same file removed: back to the first fingerprint. It depends only on
  # what is in the folder, not on its history.
  file.remove(file.path(dir, "validation.txt"))
  expect_identical(dataset_fingerprint(dir), before)
})

test_that("the fingerprint changes when a file is renamed", {
  dir <- withr::local_tempdir()
  readr::write_lines(c("img/a.png", "img/b.png"), file.path(dir, "train.txt"))
  readr::write_lines(c("cod", "hake"), file.path(dir, "labels.txt"))
  before <- dataset_fingerprint(dir)

  # The image list renamed, its content unchanged: the fingerprint changes,
  # because the path is part of the hashed text.
  file.rename(file.path(dir, "train.txt"), file.path(dir, "training.txt"))
  expect_false(dataset_fingerprint(dir) == before)
})

test_that("the same files in another folder give the same fingerprint", {
  # Two different temporary folders, same files with the same content: the
  # folder on one computer and the same folder on another machine.
  dir_1 <- withr::local_tempdir()
  dir_2 <- withr::local_tempdir()
  for (dir in c(dir_1, dir_2)) {
    readr::write_lines(c("img/a.png", "img/b.png"), file.path(dir, "train.txt"))
    readr::write_lines(c("cod", "hake"), file.path(dir, "labels.txt"))
  }

  # Paths are taken relative to the folder: its location does not count.
  expect_identical(dataset_fingerprint(dir_1), dataset_fingerprint(dir_2))
})

# The lists written by write_viame_lists() (*_list.txt, *_truth.txt) hold
# absolute paths, which depend on the machine that runs VIAME: the NAS is
# mounted under /Volumes/nas on a Mac, Z:\nas on a Windows tower. In these
# lists, each path counts only by its folder and file name ("A/a1.jpg").

test_that("the same split written for two machines gives the same fingerprint", {
  # The same split, with the paths of a Mac and of a Windows tower: another
  # mount point and another separator.
  dir_mac <- withr::local_tempdir()
  readr::write_lines(
    c("/Volumes/nas/A/a1.jpg", "/Volumes/nas/A/a2.jpg"),
    file.path(dir_mac, "train_list.txt")
  )
  readr::write_lines(
    "/Users/me/runs/truth_test/B/b1.csv",
    file.path(dir_mac, "test_truth.txt")
  )
  dir_win <- withr::local_tempdir()
  readr::write_lines(
    c("Z:\\nas\\A\\a1.jpg", "Z:\\nas\\A\\a2.jpg"),
    file.path(dir_win, "train_list.txt")
  )
  readr::write_lines(
    "D:\\runs\\truth_test\\B\\b1.csv",
    file.path(dir_win, "test_truth.txt")
  )

  expect_identical(dataset_fingerprint(dir_mac), dataset_fingerprint(dir_win))
})

test_that("an image that changes side or folder changes the fingerprint", {
  # a1.jpg of station A in train, b1.jpg of station B in test.
  dir <- withr::local_tempdir()
  readr::write_lines("/Volumes/nas/A/a1.jpg", file.path(dir, "train_list.txt"))
  readr::write_lines("/Volumes/nas/B/b1.jpg", file.path(dir, "test_list.txt"))
  before <- dataset_fingerprint(dir)

  # a1.jpg moved to test: the side is in the name of the list, still counted.
  file.remove(file.path(dir, "train_list.txt"))
  readr::write_lines(
    c("/Volumes/nas/A/a1.jpg", "/Volumes/nas/B/b1.jpg"),
    file.path(dir, "test_list.txt")
  )
  expect_false(dataset_fingerprint(dir) == before)

  # Back to the first split, but a1.jpg read in folder C: the folder counts.
  readr::write_lines("/Volumes/nas/C/a1.jpg", file.path(dir, "train_list.txt"))
  readr::write_lines("/Volumes/nas/B/b1.jpg", file.path(dir, "test_list.txt"))
  expect_false(dataset_fingerprint(dir) == before)
})
