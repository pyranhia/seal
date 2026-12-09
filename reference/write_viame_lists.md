# Write the image lists of a split for viame train

For each side of the split, writes the list of its images (one absolute
path per line) and the truth list matched line by line. The script
passes them to `viame train`: `--input-list` and `--input-truth` for
train, `--validation-list` and `--validation-truth`, `--test-list` and
`--test-truth`. `labels.txt` is copied next to them, for `--labels`.

## Usage

``` r
write_viame_lists(
  det,
  csv_paths,
  labels,
  dir,
  path_from = NULL,
  path_to = NULL
)
```

## Arguments

- det:

  Detections with a `side` column (the result of
  [`make_split()`](https://pyranhia.github.io/seal/reference/make_split.md),
  after truncation of the train if any). Needs `file` and `image_id`, as
  given by
  [`read_viame_csv()`](https://pyranhia.github.io/seal/reference/read_viame_csv.md).
  A row with `image_id` set to `NA` stands for a folder without
  detection: it needs `file` and `side` only.

- csv_paths:

  Paths of the original VIAME CSV files, the ones read by
  [`read_viame_csv()`](https://pyranhia.github.io/seal/reference/read_viame_csv.md).
  Matched to `det` by file name.

- labels:

  Path of the `labels.txt` file.

- dir:

  Output folder, created if needed.

- path_from, path_to:

  Prefixes to swap in the paths written, as two vectors of the same
  length, matched one to one: `path_from` as seen on this machine,
  `path_to` as seen by the machine that runs VIAME. For instance
  `path_from = "/Volumes/nas"`, `path_to = "Z:\\nas"`. `NULL` (the
  default): the paths of this machine are written.

## Value

The paths of the lists and of `labels.txt`, invisibly (not the CSVs per
image).

## Details

The truth of a train image is its original CSV: during training, VIAME
matches truth by image name. The truth of a validation or test image is
a CSV of its own, written in `truth_validation/<CSV name>/` or
`truth_test/<CSV name>/` of `dir`: the comment lines of the original
CSV, then the lines of this image only, with the 3rd column (frame
number) set to 0. VIAME's final evaluation matches truth by position in
the list line, and an image alone is frame 0. An empty image gets the
comment lines only. These folders are emptied at each call.

Empty images (image files of a folder absent from its CSV) take the side
of their folder. A folder cut between sides (split by cluster) puts its
empty images in train, with a message. A folder without any detection
gets its side from its row in `det` with `image_id` set to `NA` (see
[`make_split()`](https://pyranhia.github.io/seal/reference/make_split.md)).

Each image path is the folder of its CSV followed by its `image_id`: the
images are expected next to their CSV. Folders come in the order of
`csv_paths`, images sorted by name in each folder.

The lists may be read by VIAME on another machine (a Windows tower, a
Linux cluster), where the images are mounted under another path. With
`path_from` and `path_to`, the start of each path written in the lists
(images and truth) is swapped: each path takes the first `path_from` it
starts with, as a whole folder name. The rest of the path takes the
separator of its `path_to`: `\` if `path_to` holds one, `/` otherwise.
The work on this machine (images found, CSVs read and written) keeps the
real paths. The function stops if a path is under no `path_from`, before
any list is written.
