# Read a VIAME labels.txt

Reads a VIAME `labels.txt`: one category per line, synonyms on the same
line, the first name being the output label. Names with spaces are
written between quotes; `#` starts a comment outside quotes.

## Usage

``` r
read_labels(path)
```

## Arguments

- path:

  Path to the `labels.txt` file.

## Value

A tibble with one row per name:

- `name`: the name as written in the file;

- `label`: the output label of its line (the first name of the line);

- `line`: the line number in the file.

Comments and blank lines give no row. An unclosed quote is an error.
