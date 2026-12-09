# Read a VIAME CSV export

Reads one or several VIAME CSV files. Faulty lines do not stop the
reading: they are set aside in `problems`, with their line number in the
file and the rule they break (`field_count`, `non_numeric`,
`bad_image_id`).

## Usage

``` r
read_viame_csv(path, video = NULL)
```

## Arguments

- path:

  Path to a VIAME CSV file, or a vector of paths (the results are then
  stacked).

- video:

  Name of the video or image sequence, for the "image" and "time" forms
  of `image_id` (the CSV does not contain it). By default, the file name
  without its extension. Ignored for the "data@" form, which contains
  the name. Only with a single file.

## Value

A list of four tibbles:

- `detections`: one row per valid line, with `image_id` as written in
  the CSV, the main species and the attributes written after the pairs
  (`attributes`, as text, `NA` when the line has none), e.g.
  `"(atr) userModified true"`;

- `pairs`: one row per species/score pair of the valid lines;

- `problems`: one row per rejected line (file, line, rule, level,
  detail);

- `summary`: one row per file, counting lines, comments, blank lines,
  data lines, discarded lines and detections.
