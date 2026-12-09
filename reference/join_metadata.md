# Add the metadata of each video to its detections

Joins `meta` to `det` by the column `video`. The other columns of `meta`
(vessel, station, date...) are added as they are. Stops when a video of
`det` has no row in `meta`, or several, and names it. A message names
the videos of `meta` missing from `det`: often the other half of a typo.

## Usage

``` r
join_metadata(det, meta)
```

## Arguments

- det:

  The detections, with a column `video`.

- meta:

  The metadata, one row per video, with a column `video` written as in
  `det`.

## Value

`det` with the columns of `meta` added: same rows, same order.
