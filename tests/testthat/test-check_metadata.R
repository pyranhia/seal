# =============================================================================
# check_metadata(): the folders that miss a required metadata
# =============================================================================
# J1 bloc 2: the participants have the inventory of their folder
# (inventory_files()) and a metadata table they filled by hand, one row per
# folder. check_metadata() answers: which folders cannot be placed in the
# split, because their station or their vessel is missing? One row per folder
# and per missing metadata: the files of a folder share its row of the table.
#
# The tests run on the DIVE-like set (data-raw/dive_like.R) and its
# metadata table (section 8 of the same script), whose holes are known by
# construction:
# - species and class folders (3 A_species_*, 4 B_class_*): station, vessel
#   and date empty;
# - B_empty: no row in the table;
# - A_station_cap_sardine: its row is written A_station_cap_Sardine (case),
#   so it does not match the folder;
# - A_station_ile_aux_bigorneaux: vessel empty;
# - A_station_hippocampes: date empty.
dive_dir <- system.file("extdata", "dive_like", package = "seal")
dive_meta <- system.file(
  "extdata",
  "dive_like_metadata.csv",
  package = "seal"
)

# ---- One row per folder and per missing metadata -----------------------------
# With station and vessel required:
# - no station: 7 folders (species and class) + B_empty + cap_sardine = 9;
# - no vessel: the same 9 + ile_aux_bigorneaux = 10.
# hippocampes does not show: only its date is missing, and the date is not
# required here.
test_that("check_metadata() gives one row per folder and per missing metadata", {
  files <- inventory_files(dive_dir)
  meta <- readr::read_csv(dive_meta, show_col_types = FALSE)

  res <- check_metadata(files, meta, required = c("station", "vessel"))

  expect_named(res, c("folder", "metadata"))
  # count() sorts by metadata: station first, then vessel.
  counts <- res |> count(metadata)
  expect_equal(counts$metadata, c("station", "vessel"))
  expect_equal(counts$n, c(9, 10))
})

# ---- Nothing when nothing is missing -----------------------------------------
# Once their table is complete, the participants run check_metadata() again
# and must get an empty table: the function must not flag a file by mistake.
# Case: the files of the 7 A_station_* folders, with only station required,
# after fixing the case of A_station_cap_Sardine in the table (what the
# participants do after the first run). All 7 then have their station, so no
# row. Not vessel: ile_aux_bigorneaux has none.
# The 2 columns must still be there: a script that runs count(metadata) on the
# result must work on an empty table too.
test_that("check_metadata() returns nothing when the table is complete", {
  files <- inventory_files(dive_dir) |>
    filter(startsWith(path, "A_station_"))
  meta <- readr::read_csv(dive_meta, show_col_types = FALSE) |>
    mutate(
      folder = if_else(
        folder == "A_station_cap_Sardine",
        "A_station_cap_sardine",
        folder
      )
    )

  res <- check_metadata(files, meta, required = c("station"))

  expect_named(res, c("folder", "metadata"))
  expect_equal(nrow(res), 0)
})
