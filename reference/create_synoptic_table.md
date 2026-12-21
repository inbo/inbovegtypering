# Build a Custom Synoptic Table from Pre-Classified Training Relevés

Computes species percentage frequencies (`0`–`100`) and characteristic
cover (`mean_if_present`, `0`–`100`) from pre-classified training
recordings so custom habitat typologies can be used directly in
[`classify_vegetation()`](https://inbo.github.io/inbovegtypering/reference/classify_vegetation.md).

## Usage

``` r
create_synoptic_table(
  recordings,
  classifications,
  combine_layers = c("overlap", "max", "sum")
)
```

## Arguments

- recordings:

  A `data.frame` containing `recording`, `species_number`, `pct_value`,
  and optionally `layer_code`.

- classifications:

  A `data.frame` mapping `recording` to `syntaxon_code`.

- combine_layers:

  Character. How to aggregate multi-layer occurrences per plot before
  computing frequencies: `"overlap"` (default), `"max"`, or `"sum"`.

## Value

A synoptic `data.frame` with columns `syntaxon_code`, `species_number`,
`frequency`, and `mean_if_present`.

## Examples

``` r
data("dummy_recordings")
labels <- data.frame(
  recording = c("REC-01", "REC-02", "REC-03", "REC-04", "REC-05"),
  syntaxon_code = c("TYPE-A", "TYPE-A", "TYPE-B", "TYPE-B", "TYPE-B")
)
syn <- create_synoptic_table(dummy_recordings, labels)
head(syn)
#> # A tibble: 6 × 4
#>   syntaxon_code species_number frequency mean_if_present
#>   <chr>                  <int>     <dbl>           <dbl>
#> 1 TYPE-A                     1       100            65  
#> 2 TYPE-A                     2       100            62.5
#> 3 TYPE-A                     3       100            52.5
#> 4 TYPE-A                     4        50            10  
#> 5 TYPE-A                    15       100             5  
#> 6 TYPE-A                    18        50             2  
```
