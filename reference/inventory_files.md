# List the files of a folder

Lists all the files of a folder and its subfolders, one row per file.
The files are never opened: only their name and size are read.

## Usage

``` r
inventory_files(dir)
```

## Arguments

- dir:

  Path of the folder.

## Value

A tibble with one row per file:

- `path`: path relative to `dir`, e.g.
  `"A_station_cap_sardine/A_station_cap_sardine.csv"`;

- `name`: file name, e.g. `"A_station_cap_sardine.csv"`;

- `extension`: extension without the dot, e.g. `"csv"` (`""` when the
  file has none);

- `size`: size in bytes.
