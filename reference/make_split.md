# Split the detections into train, validation and test, by unit

Draws the units at random, stratum by stratum: in each stratum, a share
`prop_test` of the units goes to test, a share `prop_val` to validation,
the rest to train. The stratum of a unit is its dominant species (the
species with the most detections in it; on a tie, the first in
alphabetical order). Units can also be imposed in test or validation:
they count in the share, and the draw completes. Every detection follows
its unit. Stops when train or test is empty, or validation when
`prop_val > 0`. Warns when a stratum sits whole on one side (a rare
species with no place in test, for example), and names it.

## Usage

``` r
make_split(
  det,
  split_unit,
  prop_test = 0.2,
  prop_val = 0,
  test_units = NULL,
  val_units = NULL,
  cutoff = NULL,
  seed
)
```

## Arguments

- det:

  The detections, one row per detection, with the column named in
  `split_unit` and the columns `species`, `video` and `cluster_id` (from
  [`build_clusters()`](https://pyranhia.github.io/seal/reference/build_clusters.md)).
  Plus one row per video without detection, with `species` set to `NA`.

- split_unit:

  The unit to draw: the name of a column of `det` (`"cluster_id"`,
  `"station"`, `"vessel"`...), or two names for a nested split
  (`c("vessel", "station")`): whole vessels in test, drawn without
  strata, then stations of the other vessels in validation, stratified.

- prop_test:

  Share of the units of each stratum drawn for test, rounded to a number
  of units with [`round()`](https://rdrr.io/r/base/Round.html). With few
  units per stratum, the real share can be far from `prop_test`. Nested:
  share of the vessels. Refused with `cutoff`.

- prop_val:

  Share of the units drawn for validation, rounded the same way. `0`
  (the default) gives two sides only: train and test. Nested: share of
  all the stations. Refused with `cutoff`.

- test_units, val_units:

  Units imposed in test or in validation: values of the `split_unit`
  column. They count in the share of their stratum, and the draw
  completes the places left. They always go to their side, even beyond
  the share (a rare species with no place in test, for example). With
  `prop_test = 0` and `test_units`, only the imposed units go to test: a
  test fully chosen by hand (same for validation). Nested: `test_units`
  are vessels, `val_units` stations; the vessel of a station in
  `val_units` is not drawn for test. Not for extending an existing
  split: the old train units are not imposed, so one of them can be
  drawn for test. To extend a split by video, station or vessel, call
  `make_split()` on the new units only
  ([`dplyr::anti_join()`](https://dplyr.tidyverse.org/reference/filter-joins.html)
  with the old sides), then
  [`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
  with the old split. A split by cluster is not extended:
  [`build_clusters()`](https://pyranhia.github.io/seal/reference/build_clusters.md)
  renumbers the clusters, so the split is made again.

- cutoff:

  One or two dates (class `Date`) for a time split: nothing is drawn,
  each unit goes to the side of its date, from column `date` of `det`.
  One cutoff: before it, train; from it on (`>=`), test. Two cutoffs, in
  any order: before the first, train; from the first on, validation;
  from the second on, test. Text is refused, for `cutoff` and for column
  `date`: convert it with
  [`as.Date()`](https://rdrr.io/r/base/as.Date.html), with `format` for
  a date written another way. Stops when a date is missing (`NA`), and
  names its units. Nothing is drawn, so `prop_test`, `prop_val` and
  `seed` stop the function when they are written in the call, even
  `prop_test` and `prop_val` with their default value. `test_units`,
  `val_units` and a nested `split_unit` cannot be used with it either.

- seed:

  Seed of the random draw: the same call on the same data gives the same
  split. No default, like `split_unit`: the seed of the draw is written
  in the script, and forgetting it stops the function. It only applies
  inside the function: the random state of the session is restored on
  exit. Refused with `cutoff`.

## Value

`det` unchanged (same rows, same order), with a column `side`:
`"train"`, `"validation"` or `"test"`.

## Details

The cluster is the floor of the split: `make_split()` stops when a
cluster sits in several units, and names it. A video belongs to a single
station, so a station or a vessel never cuts a cluster: the stop catches
a failed join of the metadata, or a free column finer than the video.

A video without any detection is not in the VIAME CSV: add it to `det`
from the metadata table, as one row with `species` and `cluster_id` set
to `NA`
([`dplyr::anti_join()`](https://dplyr.tidyverse.org/reference/filter-joins.html),
then
[`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)).
Split by station, vessel, free column or date: a unit without detection
is drawn like the others, in the stratum `"none"`, and its empty videos
follow it. Split by cluster: the empty videos are not drawn, they go to
train (a cluster split spreads a video over the sides).
