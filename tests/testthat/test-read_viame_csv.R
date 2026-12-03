# =============================================================================
# read_viame_csv(): faulty lines written by hand
# =============================================================================
# A small file of 11 lines. The fields of a VIAME line are:
#   track_id, image_id, frame_id, bb_left, bb_top, bb_right, bb_bottom,
#   confidence, length_cm, then species,score pairs.
# A valid line has 9 fields plus an EVEN number of extra fields (one pair =
# 2 fields): 9, 11, 13... are valid; 8, 10, 12 are not.
#
# read_viame_csv() does not stop on a faulty line: it sets it aside in
# `problems`, with its line number and the rule it breaks:
#   field_count  = wrong number of fields
#   non_numeric  = a numeric field is not a number
#   bad_image_id = image_id has an unknown form
# The number on the right of each line is the one the results must show.
xa <- read_viame_csv(write_tmp(c(
  "# comment", # 1  skipped (comment)
  "", # 2  skipped (blank line)
  "0,V1.data@7,0,10,10,50,50,1,-1,merlu,1.0", # 3  valid: 11 fields
  "0,V1.data@100,1,10,10,50,50,1,-1", # 4  valid: 9 fields, no species/score pair
  "0,V1.data@200,2,10,10,50,50,1", # 5  8 fields: field_count
  "0,V1.data@300,3,10,10,50,50,1,-1,merlu", # 6  10 fields: field_count (species without score)
  "0,V1.data@400,4,10,10,50,50,1,-1,merlu,1.0,raie", # 7  12 fields: field_count (2nd species without score)
  "0,V1.data@500,5,10,abc,50,50,1,-1,merlu,1.0", # 8  "abc" instead of bb_top: non_numeric
  "0,V1.data@600,6,10,10,50,50,1,-1,merlu,haut", # 9  score "haut": non_numeric
  "0,image_without_timestamp,7,10,10,50,50,1,-1,merlu,1.0", # 10 no ".data@" in image_id: bad_image_id
  "0,V1.data@800,8,10,10,50,50,1,-1,merlu,1.0,raie,0.2" # 11 valid: 13 fields (2 pairs)
)))

# Line numbers set aside when reading, for a given rule.
problem_lines <- function(r) xa$problems |> filter(rule == r) |> pull(line)

test_that("only the valid lines (3, 4 and 11) become detections", {
  expect_setequal(xa$detections$line, c(3, 4, 11))
})

# image_id is kept as written in the CSV: the same image copied in two folders
# has the same image_id in both files, which is how duplicates are found.
test_that("detections keep image_id as written in the file", {
  image_ids <- xa$detections |> arrange(line) |> pull(image_id)
  expect_equal(image_ids, c("V1.data@7", "V1.data@100", "V1.data@800"))
})

test_that("field_count: wrong number of fields on lines 5, 6 and 7", {
  expect_equal(sort(problem_lines("field_count")), c(5, 6, 7))
})

test_that("non_numeric: non-numeric field on lines 8 and 9", {
  expect_equal(sort(problem_lines("non_numeric")), c(8, 9))
})

test_that("bad_image_id: malformed image_id on line 10", {
  expect_equal(problem_lines("bad_image_id"), 10)
})

test_that("the number of species/score pairs is 1, 0 and 2", {
  # line 3: 1 pair; line 4: none; line 11: 2 pairs
  n_pairs <- xa$detections |> arrange(line) |> pull(n_pairs)
  expect_equal(n_pairs, c(1, 0, 2))
})

test_that("a line without a pair has a NA main species", {
  species_line_4 <- xa$detections |> filter(line == 4) |> pull(species)
  expect_true(is.na(species_line_4))
})

test_that("length_cm = -1 (missing in VIAME) becomes NA", {
  expect_true(all(is.na(xa$detections$length_cm)))
})

test_that("the comment and the blank line are skipped and counted in summary", {
  expect_equal(xa$summary$comments, 1)
  expect_equal(xa$summary$empty, 1)
})

# ---- A file without any species/score pair -----------------------------------
# With no pair at all, the pair table is empty: reading must not fail on it.
test_that("a file without any pair is read without error", {
  x <- read_viame_csv(write_tmp("0,V1.data@100,1,10,10,50,50,1,-1"))
  expect_equal(nrow(x$detections), 1)
  expect_equal(nrow(x$pairs), 0)
})

# ---- Attribute columns, after the pairs --------------------------------------
# After the species/score pairs, VIAME allows optional "attributes" (VIAME
# documentation, "Detection file formats"). Each one is a single field: a
# keyword in parentheses, then values separated by spaces. DIVE writes, for
# example:
#   "(atr) userModified true"    the box was corrected by hand
#   "(trk-atr) userCreated true" the track was created by hand
# An attribute is not a pair: it must not count in the number of fields.
# Line 2 has 12 fields, but only 11 before its attribute: it is valid. A line
# of 12 fields WITHOUT "(" stays a field_count problem (line 7 of the file at
# the top of this file).
# The image names have no video in them: `video` gives it.
xatr <- read_viame_csv(
  write_tmp(c(
    "0,img_001.jpg,0,10,10,50,50,0.8,-1,merlu,0.8", # 1 no attribute
    "1,img_001.jpg,0,60,10,90,50,0.6,-1,merlu,0.6,(atr) userModified true", # 2 box attribute
    "2,img_002.jpg,1,10,10,50,50,1,-1,raie,1,(trk-atr) userCreated true" # 3 track attribute
  )),
  video = "set_A"
)

test_that("a line with an attribute is a detection, and the attribute is not a pair", {
  # The 3 lines are read, none is set aside.
  expect_setequal(xatr$detections$line, c(1, 2, 3))
  expect_equal(nrow(xatr$problems), 0)
  # One pair per line: the attribute did not become a species.
  n_pairs <- xatr$detections |> arrange(line) |> pull(n_pairs)
  expect_equal(n_pairs, c(1, 1, 1))
})

# The attributes are kept, as written in the file, in the `attributes` column:
# a script can then filter the boxes corrected by hand with dplyr. NA when the
# line has no attribute.
test_that("the attributes are kept as text in the attributes column", {
  attributes <- xatr$detections |> arrange(line) |> pull(attributes)
  expect_equal(
    attributes,
    c(NA, "(atr) userModified true", "(trk-atr) userCreated true")
  )
})

# =============================================================================
# read_viame_csv(): `video` with several files
# =============================================================================
# In the "image" form, the CSV does not hold the video name: by default, each
# file gets its own name (its file name without the extension). A single
# `video` value given for several files would give them all the same name, and
# their videos would merge into one. So the function stops before reading.
test_that("`video` with several files stops", {
  line <- "0,img_001.jpg,0,10,10,50,50,1,-1,merlu,1"
  paths <- c(write_tmp(line), write_tmp(line))
  expect_error(
    read_viame_csv(paths, video = "set_A"),
    regexp = "only be used with a single file"
  )
})
