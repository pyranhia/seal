# List the folders that miss a required metadata

Gives each file the metadata of its folder, then lists, for each folder,
the required metadata that are empty. A folder with no row in `meta`
misses all of them. Only the folders that hold files are checked.

## Usage

``` r
check_metadata(files, meta, required)
```

## Arguments

- files:

  The inventory of the files, from
  [`inventory_files()`](https://pyranhia.github.io/seal/reference/inventory_files.md),
  with a column `path` relative to the inventoried folder.

- meta:

  The metadata table, one row per folder, with a column `folder` written
  as in the paths of `files`.

- required:

  Names of the columns of `meta` that every file must have, e.g.
  `c("station", "vessel")`.

## Value

A tibble with one row per folder and per missing metadata:

- `folder`: the folder, as in the paths of `files`;

- `metadata`: name of the missing metadata, one of `required`.

Folders in the order of `files`, then metadata in the order of
`required`. No row when nothing is missing.
