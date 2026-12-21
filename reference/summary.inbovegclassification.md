# Summary for a Single Vegetation Classification

Summarizes classification results for a single recording, sorted
ascending by a chosen distance index.

## Usage

``` r
# S3 method for class 'inbovegclassification'
summary(
  object,
  sort_by = "cod",
  indices = c("cod", "nrm_cod", "med", "nrm_llk", "nrm_wrd", "nrm_inc"),
  top_n = 20,
  digits = 3,
  ...
)
```

## Arguments

- object:

  An object of class `inbovegclassification`.

- sort_by:

  Character. Column name to sort by (ascending). Defaults to `"cod"`.

- indices:

  Character vector. Columns to display in the summary output. Defaults
  to `c("cod", "nrm_cod", "med", "nrm_llk", "nrm_wrd", "nrm_inc")`.

- top_n:

  Numeric. Number of best-matching syntaxa to return (`20` by default;
  `Inf` for all).

- digits:

  Integer. Number of decimal digits for rounding numeric columns when
  printing (defaults to `3`).

- ...:

  Additional arguments (unused).

## Value

A `data.frame` of class `summary.inbovegclassification`.
