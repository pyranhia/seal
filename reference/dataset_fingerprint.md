# Fingerprint a folder of training files

Computes one MD5 fingerprint for all the files of a folder (and its
subfolders): the image lists, truth files and `labels.txt` given to
VIAME. Two runs with the same fingerprint were trained on the same
files.

## Usage

``` r
dataset_fingerprint(dir)
```

## Arguments

- dir:

  Path of the folder.

## Value

A string of 32 hexadecimal characters.

## Details

The lists written by
[`write_viame_lists()`](https://pyranhia.github.io/seal/reference/write_viame_lists.md)
(`*_list.txt`, `*_truth.txt`) hold absolute paths, which depend on the
machine that runs VIAME. In these lists, each path counts only by its
folder and file name (`A/a1.jpg`), whatever its separator: the same
split written for two machines gives the same fingerprint. An image that
changes side, folder or name still changes it. Two folders with the same
name under different parents cannot be told apart.
