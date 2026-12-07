# =============================================================================
# The FishTrack23 copy of J1 bloc 2
# =============================================================================
# The copy is built by data-raw/fishtrack23.R and written in
# inst/extdata/fishtrack23/: 13 folders, one per video, each with its VIAME
# CSV and an empty video file. Its metadata table,
# inst/extdata/fishtrack23_metadata.csv, has three holes on purpose
# (decision of 30/11/2026):
# - SEFSC-SeaMap-761901310-Cam2-1: no row in the table;
# - CDFW-LakeCam-June-SpiderBlocks1: its row is written ...-Spiderblocks1
#   (case), so it does not match the folder;
# - SEFSC-SeaMap-761901309-Cam1-4: station empty.
# The corrected script of J1 bloc 2 announces what check_metadata() finds. These
# tests check it, so that the corrected script stays right if the generator or
# check_metadata() changes.

ft_dir <- system.file("extdata", "fishtrack23", package = "seal")
ft_meta <- system.file(
  "extdata",
  "fishtrack23_metadata.csv",
  package = "seal"
)

# ---- The three holes, and nothing else ---------------------------------------
# The table has one row per folder, so check_metadata() checks folders, not
# files: one row per folder and per missing metadata. With station and vessel
# required:
# - Cam2-1 (no row in the table): station and vessel, 2 rows;
# - SpiderBlocks1 (case): station and vessel, 2 rows;
# - Cam1-4 (station empty): station, 1 row.
# 5 rows in all. The 10 other folders do not show.
# Order: folders as in the inventory (sorted by path), then metadata in the
# order of required.
test_that("check_metadata() finds the three holes of the FishTrack23 copy", {
  files <- inventory_files(ft_dir)
  meta <- readr::read_csv(ft_meta, show_col_types = FALSE)

  res <- check_metadata(files, meta, required = c("station", "vessel"))

  expected <- tibble::tribble(
    ~folder                           , ~metadata ,
    "CDFW-LakeCam-June-SpiderBlocks1" , "station" ,
    "CDFW-LakeCam-June-SpiderBlocks1" , "vessel"  ,
    "SEFSC-SeaMap-761901309-Cam1-4"   , "station" ,
    "SEFSC-SeaMap-761901310-Cam2-1"   , "station" ,
    "SEFSC-SeaMap-761901310-Cam2-1"   , "vessel"
  )
  expect_equal(res, expected)
})

# ---- The other half of the typo ----------------------------------------------
# check_metadata() starts from the files: a row of the table that matches no
# folder does not show in its result. The corrected script of J1 bloc 2 looks
# for it with an anti_join() of the table on the folders of the inventory.
# Expected: one row, the misspelled CDFW-LakeCam-June-Spiderblocks1. Cam2-1,
# which has no row, gives nothing here: the anti_join() goes from the table to
# the folders, not the other way.
test_that("one row of the FishTrack23 table matches no folder", {
  files <- inventory_files(ft_dir)
  meta <- readr::read_csv(ft_meta, show_col_types = FALSE)

  folders <- files |>
    distinct(folder = dirname(path))
  orphans <- meta |>
    anti_join(folders, by = "folder")

  expect_equal(orphans$folder, "CDFW-LakeCam-June-Spiderblocks1")
})
