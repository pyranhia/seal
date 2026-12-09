# Group tracks that share a frame into clusters

Two tracks of the same video seen on the same frame are linked, and the
link spreads from track to track. Linked tracks form a cluster.

## Usage

``` r
build_clusters(det)
```

## Arguments

- det:

  The detections, `x$detections` from
  [`read_viame_csv()`](https://pyranhia.github.io/seal/reference/read_viame_csv.md).
  Columns used: `video`, `track_id`, `frame_id`.

## Value

A tibble with one row per track, sorted by `video` and `track_id`, and
the columns `video`, `track_id` and `cluster_id` (for example
`"V1_C02"`: clusters are numbered within each video, in the order of
`track_id`).
