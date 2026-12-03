# =============================================================================
# data-raw/dive_like.R: build the "DIVE-like" VIAME data set of seal
# =============================================================================
# What it is for: test fixtures with the structure of a real DIVE export. No
# value comes from real data: species counts, folder names, dates and boxes
# are made up.
#
# Structure of the set:
# - one folder per data set, with 1 VIAME CSV and its images; 2 groups of
#   folders (A and B), each with its own convention for image names:
#     group A: image_DYYYY-MM-DDTHH-MM-SS-ffffffZ_0.jpg
#     group B: YYYYMMDD_HHMMSS_nnn.jpg
# - CSV: 2 comment lines (column description, then exported_by and
#   exported_time), 9 fixed fields, 1 species/score pair, and an optional
#   attribute after the pair: "(atr) userModified true" (box corrected by hand)
#   or "(trk-atr) userCreated true" (track created by hand);
# - length (9th field) always -1;
# - score 1 for manual annotations, between 0.1 and 1 for model detections; a
#   corrected box keeps its score below 1;
# - track_id unique only within a file; real tracks over several images in the
#   species folders, one id per detection elsewhere;
# - several detections per image, empty images, one fully empty folder, and a
#   few images present in two folders;
# - classes very unbalanced: one class near 35 %, a long tail, down to a
#   single example.
#
# The images are empty files (0 bytes): enough to list them, not to open them.
#
# Run it by hand from the root of the package. It writes the files in
# inst/extdata/dive_like/. The order of the random draws matters: the seed
# gives the same set only if the draws happen in the same order.
# =============================================================================

library(dplyr)
library(tidyr)
library(tibble)

set.seed(2026)

# ---- 1. Classes --------------------------------------------------------------
# 15 common species of the Bay of Biscay (general knowledge, not from
# real data), with the number of detections each one gets in the whole set.
# The counts are exact, not drawn: the unbalance must be the same at every run,
# and the rarest class must have exactly 1 example. They add up to 694.
# Names in lower case without accents, like in data-raw/synthetic_set.R.
classes <- tribble(
  ~species        , ~n_detections , ~latin_name                  ,
  "merlu"         ,           245 , "Merluccius merluccius"      ,
  "chinchard"     ,           120 , "Trachurus trachurus"        ,
  "maquereau"     ,            90 , "Scomber scombrus"           ,
  "tacaud"        ,            60 , "Trisopterus luscus"         ,
  "sardine"       ,            45 , "Sardina pilchardus"         ,
  "grondin_rouge" ,            35 , "Chelidonichthys cuculus"    ,
  "anchois"       ,            25 , "Engraulis encrasicolus"     ,
  "baudroie"      ,            20 , "Lophius piscatorius"        ,
  "cardine"       ,            15 , "Lepidorhombus whiffiagonis" ,
  "sole"          ,            12 , "Solea solea"                ,
  "congre"        ,            10 , "Conger conger"              ,
  "raie_bouclee"  ,             8 , "Raja clavata"               ,
  "saint_pierre"  ,             5 , "Zeus faber"                 ,
  "encornet"      ,             3 , "Loligo vulgaris"            ,
  "bar"           ,             1 , "Dicentrarchus labrax"
)

# ---- 2. Folders --------------------------------------------------------------
# One row per folder (one data set): 15 folders in 2 groups.
#   group A: 7 folders per station (fully manual), 3 folders per species
#            (manual and model mixed, real tracks);
#   group B: 4 folders per class (manual and model mixed) and 1 folder with
#            images but no annotation at all (on purpose).
# Columns:
#   kind          station, species, class or empty
#   main_species  the species of a species or class folder: about 70 % of its
#                 detections (section 4). NA for stations and the empty folder.
#   n_images      number of images of the folder, about 30.
#   n_detections  number of detections of the folder, set by hand. They add
#                 up to the 694 detections of section 1. The class folders are
#                 smaller: 70 % of a folder of 60 would ask for 42 baudroie,
#                 and there are only 20.
#   start         date and time of the first image (UTC); the next images
#                 follow 1 second apart. Stations in May 2019, species folders
#                 in April-May 2026, group B in May 2026.
# The station names are made up (and meant to be fun).
folders <- tribble(
  ~folder                        , ~group , ~kind     , ~main_species   , ~n_images , ~n_detections , ~start                ,
  "A_station_roche_grincheuse"   , "A"    , "station" , NA              ,        30 ,            53 , "2019-05-06 08:30:00" ,
  "A_station_baie_des_bulots"    , "A"    , "station" , NA              ,        28 ,            52 , "2019-05-09 09:10:00" ,
  "A_station_merlu_perdu"        , "A"    , "station" , NA              ,        32 ,            53 , "2019-05-13 07:45:00" ,
  "A_station_epuisettes"         , "A"    , "station" , NA              ,        29 ,            52 , "2019-05-15 10:00:00" ,
  "A_station_hippocampes"        , "A"    , "station" , NA              ,        31 ,            53 , "2019-05-20 08:15:00" ,
  "A_station_cap_sardine"        , "A"    , "station" , NA              ,        30 ,            53 , "2019-05-23 11:20:00" ,
  "A_station_ile_aux_bigorneaux" , "A"    , "station" , NA              ,        30 ,            53 , "2019-05-27 09:40:00" ,
  "A_species_merlu"              , "A"    , "species" , "merlu"         ,        30 ,            60 , "2026-04-14 06:50:00" ,
  "A_species_chinchard"          , "A"    , "species" , "chinchard"     ,        30 ,            60 , "2026-04-28 07:05:00" ,
  "A_species_maquereau"          , "A"    , "species" , "maquereau"     ,        30 ,            60 , "2026-05-12 06:35:00" ,
  "B_class_sardine"              , "B"    , "class"   , "sardine"       ,        30 ,            50 , "2026-05-01 10:15:00" ,
  "B_class_grondin_rouge"        , "B"    , "class"   , "grondin_rouge" ,        30 ,            40 , "2026-05-04 14:30:00" ,
  "B_class_anchois"              , "B"    , "class"   , "anchois"       ,        30 ,            30 , "2026-05-07 09:00:00" ,
  "B_class_baudroie"             , "B"    , "class"   , "baudroie"      ,        30 ,            25 , "2026-05-11 16:45:00" ,
  "B_empty"                      , "B"    , "empty"   , NA              ,        30 ,             0 , "2026-05-15 13:00:00"
) |>
  mutate(start = as.POSIXct(start, tz = "UTC"))

# Safety check: the folders share exactly the detections of section 1.
stopifnot(sum(folders$n_detections) == sum(classes$n_detections))

# ---- 3. Images ---------------------------------------------------------------
# One row per image. Within a folder, the images follow each other 1 second
# apart, from `start`. Two conventions for the names, one per group:
#   group A: image_D2019-05-06T08-30-00-000000Z_0.jpg
#   group B: 20260501_101500_000.jpg
# In format(), the letters without % ("image_D", "T", "Z_0.jpg") are written
# as they are; %Y, %m, %d, %H, %M, %S are the year, month, day, hour, minute
# and second of `time`. The fraction of second (000000, 000) is always 0, since
# the images are 1 second apart.
# frame_id: number of the image in its folder, from 0 (the 3rd field of the
# CSV).

# 1. One row per image: uncount() repeats each folder row n_images times, and
#    .id numbers the copies of each folder from 1.
image_rows <- folders |>
  select(folder, group, n_images, start) |>
  uncount(n_images, .id = "image_rank")

# 2. Number, time and name of each image.
images <- image_rows |>
  mutate(
    frame_id = image_rank - 1,
    # Adding a number to a date-time adds seconds.
    time = start + frame_id,
    image_id = if_else(
      group == "A",
      format(time, "image_D%Y-%m-%dT%H-%M-%S-000000Z_0.jpg", tz = "UTC"),
      format(time, "%Y%m%d_%H%M%S_000.jpg", tz = "UTC")
    )
  ) |>
  select(folder, frame_id, image_id)

# ---- 4. Detections and tracks ------------------------------------------------
# 4.1 Species of each detection.
# The "bag" holds the 694 species labels of section 1 (245 merlu, 120
# chinchard...). Each folder draws its detections from it, so that at the end
# the bag is empty and every species keeps its exact count.
# Species and class folders take 70 % of their detections in their main
# species, and the other 30 % in the other species (never the main one, so
# that the share stays at 70 %). The stations take what is left.

# 1. Number of main and other detections of each species or class folder.
#    round() of R rounds halves to the even number: 0.7 * 25 = 17.5 gives 18.
mixed_folders <- folders |>
  filter(!is.na(main_species)) |>
  mutate(
    n_main = round(0.7 * n_detections),
    n_other = n_detections - n_main
  ) |>
  select(folder, main_species, n_main, n_other)

# 2. Main detections: one row per detection, the species is the main one.
main_det <- mixed_folders |>
  select(folder, species = main_species, n_main) |>
  uncount(n_main)

# 3. The bag without the main detections, shuffled. bag_id identifies each
#    label, to take it out of the bag once drawn.
bag <- classes |>
  left_join(count(main_det, species, name = "n_main"), by = "species") |>
  mutate(n_left = n_detections - coalesce(n_main, 0)) |>
  select(species, n_left) |>
  uncount(n_left) |>
  slice_sample(prop = 1) |>
  mutate(bag_id = row_number())

# 4. Other detections of the species and class folders, one folder at a time:
#    the first n_other labels of the bag that are not the main species, then
#    out of the bag.
other_det <- tibble(folder = character(), species = character())
for (i in seq_len(nrow(mixed_folders))) {
  picked <- bag |>
    filter(species != mixed_folders$main_species[i]) |>
    slice_head(n = mixed_folders$n_other[i])
  bag <- bag |>
    filter(!bag_id %in% picked$bag_id)
  other_det <- bind_rows(
    other_det,
    tibble(folder = mixed_folders$folder[i], species = picked$species)
  )
}

# 5. Stations: what is left in the bag, dealt in order.
station_det <- folders |>
  filter(kind == "station") |>
  select(folder, n_detections) |>
  uncount(n_detections) |>
  mutate(species = bag$species)

# 6. One row per detection, with its folder and species.
det_species <- bind_rows(main_det, other_det, station_det) |>
  arrange(folder)

# Safety checks: same counts per species as section 1, per folder as
# section 2.
stopifnot(
  identical(
    count(det_species, species) |> arrange(species),
    classes |>
      transmute(species, n = as.integer(n_detections)) |>
      arrange(species)
  ),
  identical(
    count(det_species, folder) |> arrange(folder),
    folders |>
      filter(n_detections > 0) |>
      transmute(folder, n = as.integer(n_detections)) |>
      arrange(folder)
  )
)

# 4.2 Images of the stations and class folders.
# About 20 % of the images stay empty. Each of the others gets 1 detection,
# then the detections left go to these full images at random (no maximum per
# image). One track per detection: track_id numbers the detections of each
# folder from 0, in the order of the images. The species folders are done in
# 4.3: their tracks must follow each other on the images. The empty folder
# needs nothing: its images are in `images`, with no detection.

# 1. Number of full images of each folder (80 %). Each full image takes at
#    least 1 detection, so the folder must have at least n_full detections.
flat_folders <- folders |>
  filter(kind %in% c("station", "class")) |>
  mutate(n_full = round(0.8 * n_images)) |>
  select(folder, n_full, n_detections)
stopifnot(all(flat_folders$n_detections >= flat_folders$n_full))

# 2. Full images: the images of each folder in a random order, the first
#    n_full kept. (slice_sample() wants the same n for all groups.)
full_images <- images |>
  inner_join(flat_folders, by = "folder") |>
  group_by(folder) |>
  slice_sample(prop = 1) |>
  filter(row_number() <= n_full) |>
  ungroup()

# 3. Image of each detection: 1 per full image, then the detections left
#    (n_detections - n_full) each draw a full image at random, with
#    replacement. reframe() gives each folder as many rows as it needs.
#    (sample() of a single number x draws in 1:x: fine here, every folder has
#    more than 20 full images.)
first_places <- full_images |>
  select(folder, frame_id)
extra_places <- full_images |>
  group_by(folder) |>
  reframe(
    frame_id = sample(frame_id, first(n_detections - n_full), replace = TRUE)
  )

# 4. One row per detection, in the order of the images. det_rank numbers the
#    detections of each folder, to pair them with the species in step 5.
flat_places <- bind_rows(first_places, extra_places) |>
  arrange(folder, frame_id) |>
  group_by(folder) |>
  mutate(det_rank = row_number()) |>
  ungroup()

# 5. Species of 4.1, shuffled within each folder, numbered the same way.
flat_species <- det_species |>
  semi_join(flat_folders, by = "folder") |>
  group_by(folder) |>
  slice_sample(prop = 1) |>
  mutate(det_rank = row_number()) |>
  ungroup()

# 6. Places and species paired, image names added from section 3; one track
#    per detection, numbered from 0.
det_flat <- flat_places |>
  inner_join(flat_species, by = c("folder", "det_rank")) |>
  left_join(images, by = c("folder", "frame_id")) |>
  mutate(track_id = det_rank - 1) |>
  select(folder, frame_id, image_id, track_id, species)

# Safety check: every detection of 4.1 has a place.
stopifnot(nrow(det_flat) == nrow(flat_species))

# 4.3 Images and tracks of the species folders.
# A track is the same fish followed on images that follow each other, one
# detection per image. The detections of the main species (70 %) are cut into
# tracks of 2 to 8 detections. The others come one by one from the bag of 4.1,
# often a single fish of their species: each is a track of 1 detection (rule
# single_frame_track will flag them, as in real data). Each track starts on an
# image drawn at random and goes on over the next images. Images where no track
# goes stay empty. track_id numbers the tracks of each folder from 0, in the
# order of their first image.

# Cut n detections into tracks of 2 to 8 detections; returns their lengths.
# A draw that would leave a single detection is moved by 1, so that no main
# track has 1 detection.
cut_tracks <- function(n) {
  lengths <- integer()
  while (n > 0) {
    len <- min(sample(2:8, 1), n)
    if (n - len == 1) {
      len <- if (len < 8) len + 1 else len - 1
    }
    lengths <- c(lengths, len)
    n <- n - len
  }
  lengths
}

# 1. The species folders, with their number of images.
species_folders <- folders |>
  filter(kind == "species") |>
  select(folder, main_species, n_images)

# 2. Tracks of the main species: one row per track, n_det its length.
main_tracks <- det_species |>
  inner_join(species_folders, by = "folder") |>
  filter(species == main_species) |>
  group_by(folder, species, n_images) |>
  reframe(n_det = cut_tracks(n()))

# 3. Tracks of the other species: one row per detection, of length 1.
other_tracks <- det_species |>
  inner_join(species_folders, by = "folder") |>
  filter(species != main_species) |>
  mutate(n_det = 1) |>
  select(folder, species, n_images, n_det)

# 4. First image of each track, drawn so that the track ends before the last
#    image of its folder (start between 0 and n_images - n_det). Tracks
#    numbered from 0 in the order of their first image.
tracks <- bind_rows(main_tracks, other_tracks) |>
  mutate(start = floor(runif(n(), 0, n_images - n_det + 1))) |>
  arrange(folder, start) |>
  group_by(folder) |>
  mutate(track_id = row_number() - 1) |>
  ungroup()

# 5. One row per detection: each track repeated n_det times, on the images
#    start, start + 1, ...; image names added from section 3.
det_tracked <- tracks |>
  uncount(n_det, .id = "step") |>
  mutate(frame_id = start + step - 1) |>
  left_join(images, by = c("folder", "frame_id")) |>
  select(folder, frame_id, image_id, track_id, species)

# Safety checks: every detection of 4.1 has a place, every place is an image
# of its folder.
stopifnot(
  nrow(det_tracked) ==
    nrow(semi_join(det_species, species_folders, by = "folder")),
  !anyNA(det_tracked$image_id)
)

# 4.4 Boxes.
# Images of 1920 x 1080 pixels. Each track gets a box size, a start point, a
# direction (left or right) and a speed: the fish swims roughly straight, with
# a little noise from one image to the next. A track of 1 detection has a
# single box. Coordinates are not cut to the image: a fish that leaves it gives
# negative values, as in real DIVE exports (rule out_of_image).
image_width <- 1920
image_height <- 1080

# 1. All the detections of 4.2 and 4.3 together.
det_all <- bind_rows(det_flat, det_tracked)

# 2. One row per track: width between 80 and 400 pixels, height half the
#    width (a fish is longer than high), start point anywhere across the
#    image (some boxes then cross the left or right edge) but away from the
#    top and bottom, direction, speed in pixels per image (vy: a small up or
#    down drift).
track_moves <- det_all |>
  distinct(folder, track_id) |>
  mutate(
    w = runif(n(), 80, 400),
    h = w / 2,
    x0 = runif(n(), 0, image_width),
    y0 = runif(n(), 0.1 * image_height, 0.9 * image_height),
    vx = sample(c(-1, 1), n(), replace = TRUE) * runif(n(), 10, 40),
    vy = runif(n(), -5, 5)
  )

# 3. Centre of the box on each image: start point, plus the move times the
#    number of images since the first one of the track, plus a noise of a few
#    pixels. Coordinates rounded to the pixel, as in DIVE exports.
det_boxes <- det_all |>
  left_join(track_moves, by = c("folder", "track_id")) |>
  group_by(folder, track_id) |>
  mutate(step = frame_id - min(frame_id)) |>
  ungroup() |>
  mutate(
    cx = x0 + vx * step + rnorm(n(), 0, 3),
    cy = y0 + vy * step + rnorm(n(), 0, 3),
    tl_x = round(cx - w / 2),
    tl_y = round(cy - h / 2),
    br_x = round(cx + w / 2),
    br_y = round(cy + h / 2)
  ) |>
  select(folder, frame_id, image_id, track_id, tl_x, tl_y, br_x, br_y, species)

# ---- 5. Scores and attributes ------------------------------------------------
# Stations: fully manual, score 1, no attribute.
# Species and class folders: each track is drawn "model" (about 60 %) or
# "manual". A whole track has the same origin.
#   model:  score between 0.1 and 0.99 for each detection; 15 % of these
#           detections were corrected by hand, "(atr) userModified true", and
#           keep their score below 1;
#   manual: score 1, "(trk-atr) userCreated true" on every line of the track.
# attributes is NA when there is no attribute, as in read_viame_csv().

# 1. Origin of each track: station, model or manual.
track_origin <- det_boxes |>
  distinct(folder, track_id) |>
  left_join(select(folders, folder, kind), by = "folder") |>
  mutate(
    origin = case_when(
      kind == "station" ~ "station",
      runif(n()) < 0.6 ~ "model",
      .default = "manual"
    )
  ) |>
  select(folder, track_id, origin)

# 2. Score and attribute of each detection. Scores rounded to 4 decimals.
det_scored <- det_boxes |>
  left_join(track_origin, by = c("folder", "track_id")) |>
  mutate(
    score = if_else(origin == "model", round(runif(n(), 0.1, 0.99), 4), 1),
    corrected = origin == "model" & runif(n()) < 0.15,
    attributes = case_when(
      corrected ~ "(atr) userModified true",
      origin == "manual" ~ "(trk-atr) userCreated true",
      .default = NA_character_
    )
  ) |>
  select(-origin, -corrected)

# ---- 6. Images in two folders ------------------------------------------------
# A few images are in two folders. 2 full images of
# A_species_merlu (with at least 2 detections) are copied into
# A_species_chinchard, under the same file name. The copy keeps the same boxes
# but one: the original has 1 box more. In A_species_chinchard, the copies take
# the frame_id after the last image (30, 31) and their detections become
# tracks of 1 detection, numbered after the existing tracks. The set then has
# a few more than 694 detection lines: the copied fish appear twice.
dup_from <- "A_species_merlu"
dup_to <- "A_species_chinchard"

# 1. The 2 images to copy, and their frame_id in the folder they are copied to.
n_images_to <- folders$n_images[folders$folder == dup_to]
dup_images <- det_scored |>
  filter(folder == dup_from) |>
  count(frame_id, image_id) |>
  filter(n >= 2) |>
  slice_sample(n = 2) |>
  arrange(frame_id) |>
  mutate(new_frame_id = n_images_to + row_number() - 1) |>
  select(frame_id, image_id, new_frame_id)

# 2. Their detections, all but one per image (slice_sample() with a negative
#    n drops that many rows of each group), moved to the other folder.
max_track_to <- max(det_scored$track_id[det_scored$folder == dup_to])
dup_det <- det_scored |>
  filter(folder == dup_from) |>
  inner_join(dup_images, by = c("frame_id", "image_id")) |>
  group_by(frame_id) |>
  slice_sample(n = -1) |>
  ungroup() |>
  arrange(new_frame_id) |>
  mutate(
    folder = dup_to,
    frame_id = new_frame_id,
    track_id = max_track_to + row_number()
  ) |>
  select(-new_frame_id)

# 3. All the images and all the detections, copies included.
images_all <- bind_rows(
  images,
  dup_images |>
    transmute(folder = dup_to, frame_id = new_frame_id, image_id)
)
det_final <- bind_rows(det_scored, dup_det) |>
  arrange(folder, frame_id, track_id)

# ---- 7. Files ----------------------------------------------------------------
# Written in inst/extdata/dive_like/, one sub-folder per data set, read in
# the package with system.file(). Existing files of the same name are
# overwritten. In each sub-folder: the images (empty files) and one CSV named
# after the folder. The empty folder gets a CSV with the 2 comment lines only.
out_dir <- "inst/extdata/dive_like"
export_time <- "2026-05-20 10:00:00"

# The 2 comment lines: description of the columns, then the export metadata.
# In the second one, a " inside a quoted field is doubled ("").
header <- c(
  paste0(
    "# 1: Detection or Track-id,2: Video or Image Identifier,",
    "3: Unique Frame Identifier,4-7: Img-bbox(TL_x,TL_y,BR_x,BR_y),",
    "8: Detection or Length Confidence,9: Target Length (0 or -1 if invalid),",
    "10-11+: Repeated Species,Confidence Pairs or Attributes"
  ),
  paste0(
    '# metadata,"exported_by: ""dive:python""","exported_time: ""',
    export_time,
    '"""'
  )
)

# 1. One sub-folder per data set.
for (f in folders$folder) {
  dir.create(file.path(out_dir, f), recursive = TRUE, showWarnings = FALSE)
}

# 2. The images: empty files, copies of section 6 included.
invisible(file.create(file.path(
  out_dir,
  images_all$folder,
  images_all$image_id
)))

# 3. One text line per detection, in the column order of VIAME: the score is
#    both the confidence of the detection (8th field) and the confidence of
#    the species pair; length -1; the attribute, if any, after the pair.
csv_lines <- det_final |>
  mutate(
    line = paste(
      track_id,
      image_id,
      frame_id,
      tl_x,
      tl_y,
      br_x,
      br_y,
      score,
      -1,
      species,
      score,
      sep = ","
    ),
    line = if_else(is.na(attributes), line, paste(line, attributes, sep = ","))
  )

# 4. One CSV per folder, the empty folder included.
for (f in folders$folder) {
  readr::write_lines(
    c(header, csv_lines$line[csv_lines$folder == f]),
    file.path(out_dir, f, paste0(f, ".csv"))
  )
}

# ---- 8. Metadata table -------------------------------------------------------
# What it is for: the metadata table that check_metadata() checks (J1 bloc 2).
# A collection often has no metadata file: in the training, this table is
# built from the inventory, one row per folder, then filled by hand. Every value is
# made up.
#
# Written in inst/extdata/dive_like_metadata.csv, next to the folder
# dive_like/ and not inside it: otherwise inventory_files() would list it.
#
# Holes on purpose:
# - species and class folders: station, vessel and date empty. Their images
#   come from several stations, so one row per folder cannot give them (what
#   is lost when sorting by species, J1 bloc 1);
# - 2 stations with one empty cell: a date and a vessel forgotten;
# - B_empty has no row: a folder missing from the table;
# - A_station_cap_sardine is written A_station_cap_Sardine: its row exists
#   but does not match its folder (keys differ by case, J1 bloc 1). Its 31
#   files miss station and vessel, as if the row were not there.
metadata <- tribble(
  ~folder                        , ~station             , ~vessel , ~date        ,
  "A_station_baie_des_bulots"    , "baie_des_bulots"    , "V01"   , "2019-05-06" ,
  "A_station_cap_Sardine"        , "cap_sardine"        , "V01"   , "2019-05-07" ,
  "A_station_epuisettes"         , "epuisettes"         , "V02"   , "2019-05-09" ,
  "A_station_hippocampes"        , "hippocampes"        , "V02"   , NA           ,
  "A_station_ile_aux_bigorneaux" , "ile_aux_bigorneaux" , NA      , "2019-05-14" ,
  "A_station_merlu_perdu"        , "merlu_perdu"        , "V03"   , "2019-05-15" ,
  "A_station_roche_grincheuse"   , "roche_grincheuse"   , "V03"   , "2019-05-16" ,
  "A_species_chinchard"          , NA                   , NA      , NA           ,
  "A_species_maquereau"          , NA                   , NA      , NA           ,
  "A_species_merlu"              , NA                   , NA      , NA           ,
  "B_class_anchois"              , NA                   , NA      , NA           ,
  "B_class_baudroie"             , NA                   , NA      , NA           ,
  "B_class_grondin_rouge"        , NA                   , NA      , NA           ,
  "B_class_sardine"              , NA                   , NA      , NA
)

# An empty cell is written as nothing between two commas (na = ""), as a
# spreadsheet would save it.
readr::write_csv(metadata, "inst/extdata/dive_like_metadata.csv", na = "")
