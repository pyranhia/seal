# Find the images present more than once

Computes the MD5 fingerprint of each file of an inventory and returns
the files whose content is also in another file, whatever their name or
folder. Two copies of one image can otherwise end up on two sides of the
split.

## Usage

``` r
find_duplicate_images(files, dir)
```

## Arguments

- files:

  The files to compare: the output of
  [`inventory_files()`](https://pyranhia.github.io/seal/reference/inventory_files.md),
  usually filtered on the extension of the images (column `path`,
  relative to `dir`).

- dir:

  The folder given to
  [`inventory_files()`](https://pyranhia.github.io/seal/reference/inventory_files.md).

## Value

`files` restricted to the files that have at least one copy, with a
column `md5` (their fingerprint). The copies of one image are side by
side: rows sorted by `md5`, then `path`. No row when there is no copy.
