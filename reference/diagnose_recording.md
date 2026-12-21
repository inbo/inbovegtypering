# Species-Level Extended Diagnostics for a Classified Recording

Reproduces ASSOCIA's Extended Diagnostics (`diagn.out`) for a single
`inbovegclassification` object, ranking species from strongest
Incompleteness penalty (negative `score`: expected species missing from
the recording) to strongest Weirdness penalty (positive `score`:
unexpected species present in the recording), alongside transformed
cover deviations (`dcov`).

## Usage

``` r
diagnose_recording(
  object,
  synoptics,
  top_types = 5L,
  min_abs_score = 1,
  species_names = NULL
)
```

## Arguments

- object:

  An object of class `inbovegclassification`.

- synoptics:

  The synoptic `data.frame` (or CSV path / `"default"`) used in
  [`classify_vegetation()`](https://inbo.github.io/inbovegtypering/reference/classify_vegetation.md).

- top_types:

  Integer or character vector. Number of best-matching syntaxa by `cod`
  (default `5`), or explicit syntaxon codes to compare.

- min_abs_score:

  Numeric. Minimum maximum-absolute contribution
  (`indmx >= min_abs_score`) across the selected syntaxa required to
  retain a species. Defaults to `1.0` (matching ASSOCIA's `diagn.out`
  threshold).

- species_names:

  Optional `data.frame` mapping `species_number` to a label column
  `species_name`.

## Value

A `data.frame` with columns `species_number` (and `species_name` if
supplied), `syntaxon`, `present`, `obs_pct`, `freq_pct`,
`char_cover_pct`, `score` (negative = Incompleteness, positive =
Weirdness), `dcov`, and `indmx`.

## Examples

``` r
data("dummy_recordings")
data("dummy_synoptics")
res <- classify_vegetation(dummy_recordings, dummy_synoptics, layer = "K")
diag_df <- diagnose_recording(
  res[["REC-01"]], dummy_synoptics, top_types = 3
)
head(diag_df)
#>   species_number syntaxon present obs_pct freq_pct char_cover_pct       score
#> 1              4   SYN-02   FALSE       0     97.7           66.1 -7.54452213
#> 2             16   SYN-09   FALSE       0     91.7           74.7 -4.97782934
#> 3             16   SYN-01   FALSE       0     18.0            5.3 -0.39690188
#> 4              4   SYN-01   FALSE       0     17.7            9.9 -0.38959816
#> 5              4   SYN-09   FALSE       0     11.5            3.9 -0.24433527
#> 6             16   SYN-02   FALSE       0      1.9            7.0 -0.03836564
#>   dcov    indmx
#> 1    0 7.544522
#> 2    0 4.977829
#> 3    0 4.977829
#> 4    0 7.544522
#> 5    0 7.544522
#> 6    0 4.977829
```
