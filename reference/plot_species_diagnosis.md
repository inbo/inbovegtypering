# Plot Diverging Species-Level Weirdness and Incompleteness Contributions

Visualizes the output of
[`diagnose_recording()`](https://inbo.github.io/inbovegtypering/reference/diagnose_recording.md)
as a faceted diverging bar chart showing which missing species
contribute to Incompleteness (negative bars) and which present species
contribute to Weirdness (positive bars) across candidate syntaxa.

## Usage

``` r
plot_species_diagnosis(diagnosis_df, max_species = 20L)
```

## Arguments

- diagnosis_df:

  A `data.frame` returned by
  [`diagnose_recording()`](https://inbo.github.io/inbovegtypering/reference/diagnose_recording.md).

- max_species:

  Integer. Maximum number of top-scoring species (`indmx`) to display
  (default `20`).

## Value

A `ggplot` object.

## Examples

``` r
data("dummy_recordings")
data("dummy_synoptics")
res <- classify_vegetation(dummy_recordings, dummy_synoptics, layer = "K")
diag_df <- diagnose_recording(
  res[["REC-01"]], dummy_synoptics, top_types = 2
)
plot_species_diagnosis(diag_df)

```
