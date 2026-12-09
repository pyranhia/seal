# Cap the train images of the too common species

Removes images of the train of a split, so that no species keeps much
more than `cap` images. Works by image, never by detection nor by track:
an image keeps all its detections or loses them all.

## Usage

``` r
truncate_train(det, cap)
```

## Arguments

- det:

  A split: the output of
  [`make_split()`](https://pyranhia.github.io/seal/reference/make_split.md)
  (columns `video`, `frame_id`, `species`, `side`). An image is a
  (`video`, `frame_id`) couple.

- cap:

  Target number of train images per species, chosen by looking at the
  counts.

## Value

`det` without the removed train images (same order for the rows that
stay).

## Details

A species with more than `cap` images in train has a step
`k = ceiling(n_images / cap)`. An image can be removed only if all its
species are above the cap: an image with a species under the cap is
always kept, and does not count in the one in `k`. An image with several
species takes the largest step of its species. One image in `k` is kept
in each video, in the order of the frames, the first one included,
counted apart for each combination of species (A alone, B alone, A and B
together). The cap is a target, not a guarantee: count the images after
the call.

Validation and test are not touched, nor the rows with `species` `NA`
(videos without detection). The images without annotation are not in
`det`: the function does not cap them.
