# Stop when a VIAME export has errors

Reads the report of
[`validate_viame()`](https://pyranhia.github.io/seal/reference/validate_viame.md)
and stops when a rule of level `error` found something. The stop names
each of these rules, with its count and unit.

## Usage

``` r
stop_on_errors(v)
```

## Arguments

- v:

  The result of
  [`validate_viame()`](https://pyranhia.github.io/seal/reference/validate_viame.md).

## Value

`v` unchanged, invisibly, when no error rule found anything: the
function fits in a pipe after
[`validate_viame()`](https://pyranhia.github.io/seal/reference/validate_viame.md).
