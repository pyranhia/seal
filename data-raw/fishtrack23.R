# =============================================================================
# data-raw/fishtrack23.R: build the FishTrack23 copy of seal (J1 bloc 2)
# =============================================================================
# What it is for: the folder tree checked in J1 bloc 2 with inventory_files()
# and check_metadata(), and its metadata table. It shows the structure we
# recommend: one folder per video, with its VIAME CSV, and a metadata table
# next to the tree.
#
# Source: 13 sequences of FishTrack23 (CC BY 4.0, Dawkins et al., WACV 2024),
# downloaded in data-raw/fishtrack23/ (ignored by git). The CSVs are copied
# unchanged. The videos are replaced by empty files (0 bytes) with the same
# name: inventory_files() lists them without opening them, and the package
# stays small.
#
# Run it by hand from the root of the package. It writes
# inst/extdata/fishtrack23/ and inst/extdata/fishtrack23_metadata.csv.
# =============================================================================

library(dplyr)
library(readr)
library(tibble)

# Without this folder, list.files() would find nothing, silently.
source_dir <- "data-raw/fishtrack23"
stopifnot(dir.exists(source_dir))
out_dir <- "inst/extdata/fishtrack23"

# ---- 1. Folders and files ----------------------------------------------------
# One folder per sequence, named as in FishTrack23. Result: 13 folders, each
# with its CSV (copied) and its video (empty file).
sequences <- list.files(source_dir)

for (s in sequences) {
  dir.create(file.path(out_dir, s), recursive = TRUE, showWarnings = FALSE)
  file.copy(
    file.path(source_dir, s, paste0(s, ".csv")),
    file.path(out_dir, s, paste0(s, ".csv")),
    overwrite = TRUE
  )
  file.create(file.path(out_dir, s, paste0(s, ".mp4")))
}

# ---- 2. Metadata table -------------------------------------------------------
# One row per folder. vessel = platform, station = deployment, both read in the
# folder name (decision of 26/11/2026). source from the FishTrack23 paper:
# camera in a pelagic trawl (Ifremer), stationary array on the bottom (SEFSC
# SeaMap), camera traps placed by divers (CDFW).
# vessel and station are read in the folder names: the FishTrack23 paper
# documents neither (only source comes from the paper).
#
# Holes on purpose (decision of 30/11/2026):
# - SEFSC-SeaMap-761901310-Cam2-1 has no row: a folder added last and
#   forgotten in the table;
# - CDFW-LakeCam-June-SpiderBlocks1 is written ...-Spiderblocks1: its files
#   miss station and vessel, and the row matches no folder (two symptoms of
#   one typo);
# - SEFSC-SeaMap-761901309-Cam1-4 has an empty station.
metadata <- tribble(
  ~folder                           , ~vessel         , ~station            , ~source        ,
  "IFREMER-Trawl-GP024711-F1191"    , "IFREMER-Trawl" , "GP024711"          , "trawl"        ,
  "IFREMER-Trawl-GP024711-F2123"    , "IFREMER-Trawl" , "GP024711"          , "trawl"        ,
  "IFREMER-Trawl-GP024711-F3072"    , "IFREMER-Trawl" , "GP024711"          , "trawl"        ,
  "SEFSC-SeaMap-761901309-Cam1-3"   , "SEFSC-SeaMap"  , "761901309"         , "fixed_camera" ,
  "SEFSC-SeaMap-761901309-Cam1-4"   , "SEFSC-SeaMap"  , NA                  , "fixed_camera" ,
  "SEFSC-SeaMap-761901309-Cam2-3"   , "SEFSC-SeaMap"  , "761901309"         , "fixed_camera" ,
  "SEFSC-SeaMap-761901310-Cam1-1"   , "SEFSC-SeaMap"  , "761901310"         , "fixed_camera" ,
  "SEFSC-SeaMap-761901310-Cam2-6"   , "SEFSC-SeaMap"  , "761901310"         , "fixed_camera" ,
  "SEFSC-SeaMap-761901310-Cam3-5"   , "SEFSC-SeaMap"  , "761901310"         , "fixed_camera" ,
  "CDFW-LakeCam-April-Tules1"       , "CDFW-LakeCam"  , "April-Tules"       , "fixed_camera" ,
  "CDFW-LakeCam-June-Spiderblocks1" , "CDFW-LakeCam"  , "June-SpiderBlocks" , "fixed_camera" ,
  "CDFW-LakeCam-Feb-Tules1"         , "CDFW-LakeCam"  , "Feb-Tules"         , "fixed_camera"
)

# Next to the folder, not inside it: otherwise inventory_files() would list it.
write_csv(metadata, "inst/extdata/fishtrack23_metadata.csv", na = "")
