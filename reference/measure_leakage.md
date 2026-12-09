# Measure leakage between train and test, unit by unit

For each unit, draws one random split of the units into train and test,
then measures how many test detections share their image, their track or
their video with train.

## Usage

``` r
measure_leakage(
  det,
  units = c("detection", "track", "cluster_id"),
  prop_test = 0.2,
  seed = 1
)
```

## Arguments

- det:

  The detections, `x$detections` from
  [`read_viame_csv()`](https://pyranhia.github.io/seal/reference/read_viame_csv.md),
  with the unit columns already joined (for example `cluster_id` from
  [`build_clusters()`](https://pyranhia.github.io/seal/reference/build_clusters.md),
  or a station column from the metadata). Columns used: `video`,
  `track_id`, `frame_id` and the columns named in `units`.

- units:

  The units to compare: names of columns of `det`, plus `"detection"`
  (one unit per row) and `"track"` (`video` and `track_id` together),
  added by the function.

- prop_test:

  Share of the units drawn for test, at least one unit.

- seed:

  Seed of the random draw, set again before each unit: a unit gives the
  same result alone or with other units. It only applies inside the
  function: the random state of the session is restored on exit.

## Value

A tibble with one row per unit and the columns `unit`, `n_units`,
`pct_test` (share of the detections in test, in %), `pct_shared_images`,
`pct_shared_tracks` and `pct_shared_videos` (shares of the test
detections, in %).
