# Check that no unit sits on several sides of a split

For each level named in `units`, counts the units present on more than
one side (train, validation, test). 0 is expected for the unit of the
split and every finer level. Also gives the composition of each side:
the number and share of the detections of each species.

## Usage

``` r
check_leakage(det, units)
```

## Arguments

- det:

  The detections with their column `side`, from
  [`make_split()`](https://pyranhia.github.io/seal/reference/make_split.md).
  Columns used: `side`, `video`, `track_id`, `species` and the columns
  named in `units`. A video without detection (row with `species` set to
  `NA`, see
  [`make_split()`](https://pyranhia.github.io/seal/reference/make_split.md))
  counts as a unit of its station, never as a track or a cluster, nor in
  the composition of its side.

- units:

  The levels to check, as a character vector. Each is a column name of
  `det` (for example `"cluster_id"` or `"station"`), or `"track"`, built
  by the function from `video` and `track_id` (the same `track_id` in
  two videos is two tracks). The function stops if a level is not a
  column of `det`, naming it.

## Value

A list with `shared`: a tibble with one row per level and the columns
`unit`, `n_units` (number of units) and `n_shared` (number of units on
more than one side); and `species`: a tibble with one row per side and
species, the columns `side`, `species`, `n` (number of detections, 0
when the species is absent from the side) and `pct` (share of the
detections of the side, in %), sorted by side then species.
