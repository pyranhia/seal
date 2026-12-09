# Validate a VIAME export

Checks the content of a VIAME export read by
[`read_viame_csv()`](https://pyranhia.github.io/seal/reference/read_viame_csv.md).
Faulty items are flagged, never removed.

## Usage

``` r
validate_viame(x, expected_species = NULL)
```

## Arguments

- x:

  The result of
  [`read_viame_csv()`](https://pyranhia.github.io/seal/reference/read_viame_csv.md).

- expected_species:

  A character vector of the expected species, in practice
  `read_labels(path)$name`. `NULL` (the default): rule `unknown_species`
  is not checked.

## Value

A list with:

- `report`: a tibble with one row per rule and the columns `rule`,
  `level`, `description`, `unit` and `n` (number of flagged items, 0
  when none, `NA` when the rule was not checked);

- `details`: a tibble with one row per flagged item and the columns
  `rule`, `level`, `file`, `line`, `video`, `track_id`, `frame_id` and
  `detail`.
