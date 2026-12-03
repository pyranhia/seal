# =============================================================================
# inventory_files(): the list of the files of a folder
# =============================================================================
# J1 bloc 2: before checking the metadata, the participants list what their
# folder holds. inventory_files() gives one row per file, sub-folders
# included: path (relative to the folder), name, extension, size in bytes. It
# never opens a file: it indexes without decoding.
#
# The tests run on the DIVE-like set (data-raw/dive_like.R), whose
# content is known by construction: 15 folders, each with its empty images
# (0 bytes) and one VIAME CSV named like the folder. 452 images + 15 CSV =
# 467 files.
dive_dir <- system.file("extdata", "dive_like", package = "seal")

# ---- One row per file --------------------------------------------------------
# The four columns, one row per file, and the path written from the folder
# given to the function: the station is read in the path, and the table is the
# same on every computer.
test_that("inventory_files() gives one row per file, with a relative path", {
  inv <- inventory_files(dive_dir)

  expect_named(inv, c("path", "name", "extension", "size"))
  expect_equal(nrow(inv), 467)
  expect_true(
    "A_station_cap_sardine/A_station_cap_sardine.csv" %in% inv$path
  )
})

# ---- Extension and size ------------------------------------------------------
# The set holds two kinds of files: the images (.jpg), all empty (0 bytes), and
# one CSV per folder, never empty (even B_empty.csv holds its 2 comment
# lines). file.size() gives NA, with no error nor warning, for a path it does
# not find: a NA size means the function looked for the file in the wrong
# place.
test_that("inventory_files() reads the extension and the size of each file", {
  inv <- inventory_files(dive_dir)

  # 1. 452 images and 15 CSV, nothing else.
  expect_equal(sum(inv$extension == "jpg"), 452)
  expect_equal(sum(inv$extension == "csv"), 15)

  # 2. Every size is found: no NA.
  expect_false(anyNA(inv$size))

  # 3. The images weigh 0 bytes, the CSV more.
  images <- inv |> filter(extension == "jpg")
  csv <- inv |> filter(extension == "csv")
  expect_true(all(images$size == 0))
  expect_true(all(csv$size > 0))
})
