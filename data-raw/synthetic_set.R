# =============================================================================
# data-raw/synthetic_set.R: build the synthetic VIAME data set of seal
# =============================================================================
# What it is for:
# 1. show in training the leakage of a naive split, then clean splits by
#    cluster, station and vessel;
# 2. plan B for the workshop if the client's data cannot be shown;
# 3. end-to-end tests of the package (reading, clusters, split, leakage).
# The set is clean: no injected defects. Nothing is real: species, vessels and
# dates are made up.
#
# Run it by hand from the root of the package. It writes the files in
# inst/extdata/synthetic/. The order of the random draws matters: the seed
# gives the same set only if the draws happen in the same order.
# =============================================================================

library(dplyr)
library(tidyr)
library(tibble)

set.seed(2026)

# ---- 1. Species --------------------------------------------------------------
# Made-up species, unbalanced on purpose, plus the two fixed objects (bait and
# plant), which are annotated like species.
# weight:     how often a track is of this species, among the species present
#             in the station (relative). NA: never drawn.
# len_mean:   mean length of a track, in frames
# prevalence: probability that the species is present in a station. NA for
#             the dolphin, placed by hand in 2 stations only: it is rare
#             because of its prevalence, not of its weight (once there, it is
#             seen often). NA also for the bait and the plant.
# box_w, box_h, speed: size of the box and speed of the object, in pixels.
species_set <- tribble(
  ~species           , ~weight , ~len_mean , ~prevalence , ~box_w , ~box_h , ~speed ,
  "merlu"            , 0.35    ,        25 , 0.9         ,     90 ,     45 ,  6     ,
  "maquereau"        , 0.30    ,        12 , 0.7         ,     60 ,     30 , 10     ,
  "sardine"          , 0.10    ,        60 , 0.4         ,     40 ,     25 ,  4     ,
  "congre"           , 0.05    ,        90 , 0.3         ,    150 ,     40 ,  1     ,
  "raie"             , 0.04    ,        20 , 0.2         ,    220 ,    120 ,  3     ,
  "dauphin"          , 0.30    ,        15 , NA          ,    300 ,    120 , 14     ,
  "unspecified_fish" , 0.14    ,        10 , 0.8         ,     70 ,     35 ,  7     ,
  "non_fish_bait"    , NA      , NA        , NA          ,     60 ,     35 ,  0.4   ,
  "non_fish_plant"   , NA      , NA        , NA          ,     60 ,     45 ,  0.4
)

# ---- 2. Vessels, stations, videos --------------------------------------------
# Two sources (visio of 05/11/2026): trawl cameras and fixed cameras.
# 6 trawl vessels, B01 to B06. B01 and B02 have a bait and a plant in sight on
# all their videos (fixed objects, annotated on every frame).
# 2 fixed cameras, F01 and F02. A fixed camera has no vessel: each one gets a
# fake vessel named after it, so that it behaves like a vessel in a nested split
# (it can go to test on its own). The column name `vessel` is kept because
# make_split() uses it.
vessels <- tibble(
  vessel = c(sprintf("B%02d", 1:6), sprintf("F%02d", 1:2)),
  source = rep(c("trawl", "fixed_camera"), c(6, 2)),
  bait = vessel %in% c("B01", "B02")
)

# A station is one deployment, on a trawl or at a fixed camera. 3 or 4
# stations per vessel or fixed camera. uncount() repeats each row n_stations
# times, and .id numbers the copies (1, 2, 3...). One station is filmed on one
# day, between March and October 2025.
stations <- vessels |>
  mutate(n_stations = sample(3:4, n(), replace = TRUE)) |>
  uncount(n_stations, .id = "s") |>
  mutate(
    station = sprintf("%s_S%02d", vessel, s),
    date = as.Date("2025-03-01") + sample(0:240, n(), replace = TRUE)
  ) |>
  select(-s)

# 2 or 3 videos per station, 60 to 150 frames each.
videos <- stations |>
  mutate(n_videos = sample(2:3, n(), replace = TRUE)) |>
  uncount(n_videos, .id = "v") |>
  mutate(
    video = sprintf("%s_V%02d", station, v),
    n_frames = sample(60:150, n(), replace = TRUE)
  ) |>
  select(video, station, vessel, source, date, bait, n_frames)

# ---- 3. Species of each station ----------------------------------------------
# Each species with a prevalence is present in a station with this
# probability. cross_join(): every station with every species, then runif()
# keeps each pair with its probability.
station_species <- stations |>
  select(station) |>
  cross_join(filter(species_set, !is.na(prevalence))) |>
  filter(runif(n()) < prevalence) |>
  select(station, species)

# The dolphin: one station of B03 and one of F01 (two vessels, two sources).
dolphin <- tibble(
  station = c(
    sample(stations$station[stations$vessel == "B03"], 1),
    sample(stations$station[stations$vessel == "F01"], 1)
  ),
  species = "dauphin"
)
station_species <- bind_rows(station_species, dolphin)

# ---- 4. Tracks ---------------------------------------------------------------
# draw_species(st, n): n species drawn among the species of station st, with
# their weight.
draw_species <- function(st, n) {
  sp <- station_species |>
    filter(station == st) |>
    left_join(species_set, by = "species")
  sample(sp$species, n, replace = TRUE, prob = sp$weight)
}

# The chained video: the first video of B05 gets 8 tracks of 15 frames, each
# one starting 10 frames after the previous one. Each track shares 5 frames
# with the next: the whole video is one single cluster. It needs 120 frames.
chained_video <- "B05_S01_V01"
videos <- videos |>
  mutate(n_frames = if_else(video == chained_video, 120L, n_frames))

chained_tracks <- videos |>
  filter(video == chained_video) |>
  uncount(8, .id = "k") |>
  mutate(
    species = draw_species(first(station), n()),
    start = (k - 1) * 10,
    end = start + 14
  )

# Fish tracks of the other videos: 1 + Poisson(3) tracks per video. Length
# drawn from an exponential law (many short tracks, a few long ones), between
# 1 frame and the whole video. The start is drawn so that the track ends
# before the end of the video. Frames are numbered from 0.
fish_tracks <- videos |>
  filter(video != chained_video) |>
  mutate(n_tracks = 1 + rpois(n(), 3)) |>
  uncount(n_tracks) |>
  group_by(video) |>
  mutate(species = draw_species(first(station), n())) |>
  ungroup() |>
  left_join(select(species_set, species, len_mean), by = "species") |>
  mutate(
    len = pmin(pmax(1, round(rexp(n(), 1 / len_mean))), n_frames),
    start = floor(runif(n(), 0, n_frames - len + 1)),
    end = start + len - 1
  )

# Bait and plant: on every frame of the videos of B01 and B02.
fixed_tracks <- videos |>
  filter(bait) |>
  cross_join(tibble(species = c("non_fish_bait", "non_fish_plant"))) |>
  mutate(start = 0, end = n_frames - 1)

# All tracks, numbered from 0 in each video (bait and plant first).
tracks <- bind_rows(fixed_tracks, chained_tracks, fish_tracks) |>
  arrange(video) |>
  group_by(video) |>
  mutate(track_id = row_number() - 1) |>
  ungroup() |>
  select(video, track_id, species, start, end)

# ---- 5. Boxes ----------------------------------------------------------------
# One row per track and frame. The centre of the box follows a random walk: a
# start point in the image, a direction (left or right), a speed that depends
# on the species, and some noise. Coordinates are not cut to the image: a fish
# that leaves the frame gives negative values, as in real exports.
image_width <- 1920
image_height <- 1080

# Step 1: start point and speed of each track.
tracks_moving <- tracks |>
  left_join(
    select(species_set, species, box_w, box_h, speed),
    by = "species"
  ) |>
  mutate(
    x0 = runif(n(), 0.1 * image_width, 0.9 * image_width),
    y0 = runif(n(), 0.1 * image_height, 0.9 * image_height),
    vx = sample(c(-1, 1), n(), replace = TRUE) * speed,
    vy = runif(n(), -0.3, 0.3) * speed
  )

# Step 2: one row per frame. uncount() repeats each track (end - start + 1)
# times; .id numbers the copies 1, 2, 3...
track_frames <- tracks_moving |>
  uncount(end - start + 1, .id = "step") |>
  mutate(frame_id = start + step - 1)

# Step 3: the box on each frame. cumsum() adds up the moves from one frame to
# the next (none on the first frame). Box size: the size of the species, give
# or take 3 %. Coordinates rounded to the pixel, as in DIVE exports.
detections <- track_frames |>
  group_by(video, track_id) |>
  mutate(
    noise = 0.2 * first(speed) + 0.05,
    cx = x0 + cumsum(c(0, rnorm(n() - 1, first(vx), first(noise)))),
    cy = y0 + cumsum(c(0, rnorm(n() - 1, first(vy), first(noise)))),
    w = box_w * (1 + rnorm(n(), 0, 0.03)),
    h = box_h * (1 + rnorm(n(), 0, 0.03))
  ) |>
  ungroup() |>
  mutate(
    bb_left = round(cx - w / 2),
    bb_top = round(cy - h / 2),
    bb_right = round(cx + w / 2),
    bb_bottom = round(cy + h / 2)
  ) |>
  select(video, track_id, frame_id, bb_left:bb_bottom, species)

# ---- 6. Files ----------------------------------------------------------------
# Written in inst/extdata/synthetic/, read in the package with system.file().
# Existing files of the same name are overwritten.
out_dir <- "inst/extdata/synthetic"
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

# One CSV per video, shaped like a DIVE export of a video: the header line
# that describes the columns, a metadata line with the frame rate, then one
# line per detection. The image_id is the time of the frame in the video
# (hh:mm:ss.ffffff), at 5 frames per second. Confidence and score 1.0 (manual
# annotations), length -1 (not measured).
fps <- 5
header <- c(
  paste0(
    "# 1: Detection or Track-id,2: Video or Image Identifier,",
    "3: Unique Frame Identifier,4-7: Img-bbox(TL_x,TL_y,BR_x,BR_y),",
    "8: Detection or Length Confidence,9: Target Length (0 or -1 if invalid),",
    "10-11+: Repeated Species,Confidence Pairs or Attributes"
  ),
  "# metadata,fps: 5.0"
)

# Step 1: one text line per detection, in the column order of VIAME.
# %/% is the integer division, %% the remainder: 61 frames = 12.2 s gives
# "00:00:12.200000".
csv_lines <- detections |>
  mutate(
    seconds = frame_id / fps,
    image_id = sprintf(
      "%02d:%02d:%09.6f",
      seconds %/% 3600,
      seconds %% 3600 %/% 60,
      seconds %% 60
    ),
    line = paste(
      track_id,
      image_id,
      frame_id,
      bb_left,
      bb_top,
      bb_right,
      bb_bottom,
      "1.0",
      "-1",
      species,
      "1.0",
      sep = ","
    )
  )

# Step 2: one file per video, named after the video.
csv_lines |>
  group_by(video) |>
  group_walk(\(d, key) {
    readr::write_lines(
      c(header, d$line),
      file.path(out_dir, paste0(key$video, ".csv"))
    )
  })

# Metadata: one row per video. The date is written as 2025-05-30 and read
# back as a Date by readr::read_csv().
videos |>
  select(video, station, vessel, source, date) |>
  readr::write_csv(file.path(out_dir, "metadata.csv"))

# labels.txt: one class per line, bait and plant included. Filtering them out
# is a choice of the script, not of the data.
readr::write_lines(species_set$species, file.path(out_dir, "labels.txt"))
