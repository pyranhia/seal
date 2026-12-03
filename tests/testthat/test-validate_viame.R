# =============================================================================
# validate_viame(): one test per rule, on small hand-written files
# =============================================================================
# The fields of a VIAME line are:
#   track_id, image_id, frame_id, bb_left, bb_top, bb_right, bb_bottom,
#   confidence, length_cm, then species,score pairs.
#
# Each rule gets its own small file, so that one rule does not disturb another.
# For each rule we test what must trigger it AND a close case that must not.
# The number on the right of each line is its line number in the file.

# ---- degenerate_box -----------------------------------------------------------
# A box is the rectangle around a fish. Image coordinates start at the top-left
# corner and the vertical axis goes DOWN, so a real box has:
#   bb_right  > bb_left  (some width)
#   bb_bottom > bb_top   (some height)
# Otherwise the box has no area: it is "degenerate".
test_that("degenerate_box: no width or no height, limits included", {
  v <- validate_lines(c(
    "0,V1.data@7,0,50,10,10,50,1,-1,merlu,1", # 1 right < left  -> flagged
    "0,V1.data@100,1,10,50,50,10,1,-1,merlu,1", # 2 bottom < top  -> flagged
    "0,V1.data@200,2,10,10,10,50,1,-1,merlu,1", # 3 right == left (zero width) -> flagged
    "0,V1.data@300,3,10,10,50,50,1,-1,merlu,1" # 4 normal box    -> nothing
  ))
  # Line 3 is the limit case: it catches a `<` written instead of `<=`.
  # Line 4 checks that the rule does not flag everything.
  expect_equal(sort(rule_lines(v, "degenerate_box")), c(1, 2, 3))
})

# ---- duplicate_row ------------------------------------------------------------
# A track follows one fish from frame to frame: on a given frame, a track has
# only ONE box. The key of a detection is (video, track_id, frame_id). Two rows
# with the same key: one is too many (exported twice, copy-paste...).
# Only the EXTRA rows are flagged: the first row of each key is legitimate.
# Here the video comes from image_id ("V1.data@7" -> video V1).
test_that("duplicate_row: extra rows with the same (video, track_id, frame_id)", {
  v <- validate_lines(c(
    "0,V1.data@7,0,10,10,50,50,1,-1,merlu,1", # 1 V1, track 0, frame 0: first -> nothing
    "0,V1.data@7,0,10,10,50,50,1,-1,merlu,1", # 2 same key as line 1        -> flagged
    "1,V1.data@7,0,60,60,90,90,1,-1,merlu,1", # 3 other track, same frame   -> nothing
    "0,V1.data@100,1,10,10,50,50,1,-1,merlu,1", # 4 same track, next frame    -> nothing
    "0,V2.data@7,0,10,10,50,50,1,-1,merlu,1", # 5 other video               -> nothing
    "0,V1.data@7,0,10,10,50,50,1,-1,merlu,1" # 6 same key a third time     -> flagged
  ))
  # Lines 3, 4 and 5 share two parts of the key out of three with line 1: they
  # check that the rule looks at the three together.
  # Line 6: we count extra ROWS (2), not duplicated keys (1).
  expect_equal(sort(rule_lines(v, "duplicate_row")), c(2, 6))
})

# ---- single_frame_track -------------------------------------------------------
# A track follows one fish over SEVERAL frames. A track seen on one frame only
# is suspicious (a reflection, a particle) but can be legitimate (a fish
# crossing fast): it is a warning, not an error.
# This rule is about TRACKS, not lines: one flagged row per track, located by
# its first line. The key of a track is (video, track_id).
# We count DISTINCT frames, not rows: two rows on the same frame are still one
# frame.
test_that("single_frame_track: tracks with one distinct frame, once per track", {
  v <- validate_lines(c(
    "0,V1.data@7,0,10,10,50,50,1,-1,merlu,1", # 1 V1 track 0: frame 0 only  -> flagged
    "1,V1.data@7,0,60,60,90,90,1,-1,merlu,1", # 2 V1 track 1: frame 0 ...
    "1,V1.data@100,1,60,60,90,90,1,-1,merlu,1", # 3 ... and frame 1        -> nothing
    "1,V2.data@7,0,60,60,90,90,1,-1,merlu,1", # 4 V2 track 1: other fish, frame 0 only -> flagged
    "2,V1.data@7,0,110,110,140,140,1,-1,merlu,1", # 5 V1 track 2: two rows ...
    "2,V1.data@7,0,110,110,140,140,1,-1,merlu,1" # 6 ... on the same frame  -> flagged once
  ))
  # Line 4: grouping on track_id alone would mix it with lines 2 and 3, and
  # track 1 would seem to have two frames.
  # Lines 5 and 6: n() would give 2 rows, n_distinct(frame_id) gives 1 frame.
  expect_equal(sort(rule_lines(v, "single_frame_track")), c(1, 4, 5))
})

# ---- Reading rules: field_count, non_numeric, bad_image_id -------------------
# These three rules are checked by read_viame_csv(): a line that breaks one of
# them cannot be read, so it is set aside in x$problems and never reaches
# x$detections. validate_viame() does not check them again: it copies
# x$problems into details, so that ALL the problems of a file are in one place.
# A rejected line has no video, track_id or frame_id: these columns are NA.
test_that("reading rules: lines rejected by read_viame_csv() are in details", {
  v <- validate_lines(c(
    "0,V1.data@7,0,10,10,50,50,1,-1,merlu,1", # 1 valid line      -> nothing
    "0,V1.data@100,1,10,10,50,50,1", # 2 8 fields                   -> field_count
    "0,V1.data@200,2,10,abc,50,50,1,-1,merlu,1", # 3 "abc" for bb_top -> non_numeric
    "0,image_without_timestamp,3,10,10,50,50,1,-1,merlu,1" # 4 no ".data@" -> bad_image_id
  ))
  expect_equal(rule_lines(v, "field_count"), 2)
  expect_equal(rule_lines(v, "non_numeric"), 3)
  expect_equal(rule_lines(v, "bad_image_id"), 4)
})

# ---- report -------------------------------------------------------------------
# details lists every flagged item. report sums it up: ONE row per rule, with
# n = the number of flagged items (lines or tracks, see the `unit` column).
# A rule that finds nothing is still in report, with n = 0: it means "checked,
# nothing found", which an absent row could not say.
# A rule that was not checked has n = NA. Here no list of expected species is
# given: unknown_species is not checked.
# Rules appear in a fixed order: reading rules first, then content rules.
test_that("report: one row per rule, n = flagged items, 0 when none, NA when not checked", {
  v <- validate_lines(c(
    "0,V1.data@7,0,10,10,50,50,1,-1,merlu,1", # 1 track 0, frame 0      -> nothing
    "0,V1.data@100,1,10,10,50,50,1,-1,merlu,1", # 2 track 0, frame 1    -> nothing
    "0,V1.data@100,1,10,10,50,50,1,-1,merlu,1", # 3 same key as line 2  -> duplicate_row
    "0,V1.data@200,2,10,10,50,50,1" # 4 8 fields                         -> field_count
  ))
  expect_equal(
    v$report$rule,
    c(
      "field_count",
      "non_numeric",
      "bad_image_id",
      "degenerate_box",
      "duplicate_row",
      "score_out_of_range",
      "frame_time_mismatch",
      "unknown_species",
      "single_frame_track",
      "mixed_species_track",
      "out_of_image"
    )
  )
  expect_equal(v$report$n, c(1, 0, 0, 0, 1, 0, 0, NA, 0, 0, 0))
})

# ---- level ----------------------------------------------------------------------
# The level of a rule ("error", "warning" or "info") is written in ONE place:
# the fixed table of rules behind report. details takes it from there. So for
# a given rule, details and report always give the same level.
# The file triggers a reading rule (field_count, an error, from x$problems) and
# a content rule (single_frame_track, the only warning so far): a wrong level
# would show on either.
test_that("level: details and report give the same level for each rule", {
  v <- validate_lines(c(
    "0,V1.data@7,0,10,10,50,50,1,-1,merlu,1", # 1 track 0, frame 0 only -> single_frame_track
    "0,V1.data@100,1,10,10,50,50,1" # 2 8 fields                         -> field_count
  ))
  levels_details <- v$details |> distinct(rule, level) |> arrange(rule)
  levels_report <- v$report |>
    filter(rule %in% levels_details$rule) |>
    select(rule, level) |>
    arrange(rule)
  expect_equal(levels_details, levels_report)
})

# ---- score_out_of_range -------------------------------------------------------
# confidence (trust in the box) and the score of EVERY species,score pair must
# be between 0 and 1, limits included.
# x$detections keeps only the main species of each line (highest score): the
# other pairs are only in x$pairs. A bad score on a secondary pair is invisible
# in detections, so the rule must also look at pairs.
# One flagged row per line, even if the line has several bad values.
test_that("score_out_of_range: confidence or any score outside [0, 1]", {
  v <- validate_lines(c(
    "0,V1.data@7,0,10,10,50,50,1,-1,merlu,1", # 1 limit 1               -> nothing
    "1,V1.data@7,0,10,10,50,50,0,-1,merlu,0", # 2 limit 0               -> nothing
    "2,V1.data@7,0,10,10,50,50,1.5,-1,merlu,1", # 3 confidence > 1      -> flagged
    "3,V1.data@7,0,10,10,50,50,-0.1,-1,merlu,1", # 4 confidence < 0     -> flagged
    "4,V1.data@7,0,10,10,50,50,1,-1,merlu,2", # 5 score > 1             -> flagged
    "5,V1.data@7,0,10,10,50,50,1,-1,merlu,0.9,raie,-0.2", # 6 2nd pair  -> flagged
    "6,V1.data@7,0,10,10,50,50,2,-1,merlu,2" # 7 both bad              -> flagged once
  ))
  # Lines 1 and 2: the limits are valid (catches `<=` written instead of `<`).
  # Line 6: the bad score is on the secondary pair, absent from detections.
  # Line 7: two bad values, one row (one row per line, not per value).
  expect_equal(sort(rule_lines(v, "score_out_of_range")), c(3, 4, 5, 6, 7))
})

# ---- frame_time_mismatch ------------------------------------------------------
# In a video, a frame has ONE timestamp, and the timestamp grows when the frame
# moves forward. Two anomalies:
#   - one frame with several timestamps;
#   - a frame whose timestamp does not grow (goes back or stays the same).
# Several tracks on the same frame with the same timestamp is normal.
# This rule is about FRAMES, not lines: one flagged row per frame, located by
# its first line. When the time does not grow, the LATER frame is flagged.
# Each video is checked on its own: timestamps of two videos are not compared.
# The timestamp is the number after "@" in image_id ("V1.data@100" -> 100).
test_that("frame_time_mismatch: several timestamps on a frame, or time not growing", {
  v <- validate_lines(c(
    "0,V1.data@100,0,10,10,50,50,1,-1,merlu,1", # 1 V1 frame 0, time 100      -> nothing
    "1,V1.data@100,0,60,60,90,90,1,-1,merlu,1", # 2 other track, same frame, same time -> nothing
    "0,V1.data@200,1,10,10,50,50,1,-1,merlu,1", # 3 V1 frame 1, time 200      -> flagged (first line of frame 1)
    "1,V1.data@999,1,60,60,90,90,1,-1,merlu,1", # 4 frame 1 again, other time -> same frame: not twice
    "0,V2.data@500,0,10,10,50,50,1,-1,merlu,1", # 5 V2 frame 0, time 500      -> nothing
    "0,V2.data@300,1,10,10,50,50,1,-1,merlu,1", # 6 V2 frame 1, time goes back -> flagged
    "0,V2.data@300,2,10,10,50,50,1,-1,merlu,1", # 7 V2 frame 2, same time as frame 1 -> flagged
    "0,V3.data@100,0,10,10,50,50,1,-1,merlu,1" # 8 V3: smaller time than V2, other video -> nothing
  ))
  # Line 2: a frame shared by two tracks is not an anomaly.
  # Line 4: we count frames, not lines.
  # Line 7: the limit case, catches `<` written instead of `<=`.
  # Line 8: comparing across videos would flag it.
  expect_equal(sort(rule_lines(v, "frame_time_mismatch")), c(3, 6, 7))
})

# A file in the "image" form has no timestamp (an image name holds no time):
# the rule has nothing to check. It must say nothing, and above all raise no
# warning. With no timestamp at all, summarise() on an empty grouped table
# still runs min() once on an empty vector, and min() warns ("no
# non-missing arguments to min"). Exports of image folders are in the image form:
# every user would see this warning.
test_that("frame_time_mismatch: no timestamp in the file, no flag and no warning", {
  expect_no_warning(
    v <- validate_lines("0,img_001.jpg,0,10,10,50,50,1,-1,merlu,1")
  )
  expect_equal(rule_lines(v, "frame_time_mismatch"), integer(0))
})

# ---- unknown_species ----------------------------------------------------------
# The species of a detection must be in the list of expected species (in
# practice the names of labels.txt, read by read_labels()). Otherwise it is
# often a typo ("merlus" for "merlu"). It is a warning: the species may be
# right and only missing from the list.
# Only the MAIN species of each line is checked: the pair with the highest
# score. A secondary species is not checked.
# This rule is about TRACKS: one flagged row per track, located by its first
# faulty line. The key of a track is (video, track_id).
test_that("unknown_species: main species outside the list, once per track", {
  v <- validate_lines(
    c(
      "0,V1.data@7,0,10,10,50,50,1,-1,merlu,1", # 1 in the list                 -> nothing
      "1,V1.data@7,0,10,10,50,50,1,-1,merlus,1", # 2 track 1: typo              -> flagged
      "1,V1.data@100,1,10,10,50,50,1,-1,merlus,1", # 3 same track, next frame   -> not twice
      "2,V1.data@7,0,10,10,50,50,1,-1,merlu,0.1,sole,0.9", # 4 main species = sole -> flagged
      "3,V1.data@7,0,10,10,50,50,1,-1,merlu,0.9,sole,0.1", # 5 sole only secondary -> nothing
      "1,V2.data@7,0,10,10,50,50,1,-1,merlus,1", # 6 same track_id, other video -> flagged
      "4,V1.data@7,0,10,10,50,50,1,-1" # 7 no pair (species NA)                 -> nothing
    ),
    expected_species = c("merlu", "raie")
  )
  # Lines 4 and 5: the main species is checked, and only it.
  # Line 3: we count tracks, not lines.
  # Line 6: grouping on track_id alone would merge it with track 1 of V1.
  # Line 7: a line without species is not flagged.
  expect_equal(sort(rule_lines(v, "unknown_species")), c(2, 4, 6))
  # With a list, report counts the flagged tracks (3), it does not give NA.
  n_unknown <- v$report |> filter(rule == "unknown_species") |> pull(n)
  expect_equal(n_unknown, 3)
})

# Without a list of expected species, the rule cannot be checked. In report,
# n is NA and not 0: NA means "not checked", 0 means "checked, nothing found".
# "merlus" would be flagged with a list: here it must not be.
test_that("unknown_species: not checked without a list, n is NA", {
  v <- validate_lines(c(
    "0,V1.data@7,0,10,10,50,50,1,-1,merlus,1" # 1 any species -> not checked
  ))
  expect_length(rule_lines(v, "unknown_species"), 0)
  n_unknown <- v$report |> filter(rule == "unknown_species") |> pull(n)
  expect_equal(n_unknown, NA_integer_)
})

# ---- mixed_species_track ------------------------------------------------------
# A track follows ONE fish, so ONE species. If the main species changes from
# one line to another of the same track, it is often an annotation mistake (a
# track_id used twice, a click on the wrong species). It is a warning.
# Only main species count (column `species`): a secondary species does not,
# and a line without any pair (species NA) does not either.
# This rule is about TRACKS: one flagged row per track, located by its first
# line. The key of a track is (video, track_id). `detail` lists the species of
# the track, in order of appearance.
test_that("mixed_species_track: several main species in a track, once per track", {
  v <- validate_lines(c(
    "0,V1.data@7,0,10,10,50,50,1,-1,merlu,1", # 1 V1 track 0: merlu ...
    "0,V1.data@100,1,10,10,50,50,1,-1,maquereau,1", # 2 ... then maquereau  -> track 0 flagged (line 1)
    "1,V1.data@7,0,60,60,90,90,1,-1,merlu,0.9,raie,0.1", # 3 V1 track 1: raie secondary ...
    "1,V1.data@100,1,60,60,90,90,1,-1,merlu,1", # 4 ... merlu everywhere       -> nothing
    "2,V1.data@7,0,110,110,140,140,1,-1,merlu,1", # 5 V1 track 2: merlu ...
    "2,V1.data@100,1,110,110,140,140,1,-1", # 6 ... then no pair (NA)           -> nothing
    "1,V2.data@7,0,60,60,90,90,1,-1,raie,1" # 7 V2 track 1: raie              -> nothing
  ))
  # Line 2: the whole track is at fault, its first line (1) locates it.
  # Lines 3 and 4: a secondary species does not count.
  # Line 6: NA is not a second species.
  # Line 7: grouping on track_id alone would merge it with track 1 of V1
  # (merlu and raie) and flag it.
  expect_equal(rule_lines(v, "mixed_species_track"), 1)
  detail_track_0 <- v$details |>
    filter(rule == "mixed_species_track") |>
    pull(detail)
  expect_equal(detail_track_0, "species: merlu, maquereau")
})

# ---- out_of_image ---------------------------------------------------------------
# Image coordinates start at 0, in the top-left corner. A negative coordinate
# means the box goes past the left or top edge of the image. It happens in real
# exports when a fish leaves the frame: it is legitimate, so the line is
# flagged as "info", never removed.
# The CSV does not hold the image size: past the right or bottom edge cannot
# be checked, only negative coordinates.
test_that("out_of_image: negative coordinates, 0 is inside", {
  v <- validate_lines(c(
    "0,V1.data@7,0,-5,10,50,50,1,-1,merlu,1", # 1 bb_left < 0  -> flagged
    "1,V1.data@7,0,10,-1,50,50,1,-1,merlu,1", # 2 bb_top < 0   -> flagged
    "2,V1.data@7,0,0,0,50,50,1,-1,merlu,1" # 3 0 is inside  -> nothing
  ))
  # Line 3 is the limit case: it catches a `<=` written instead of `<`.
  expect_equal(sort(rule_lines(v, "out_of_image")), c(1, 2))
})
