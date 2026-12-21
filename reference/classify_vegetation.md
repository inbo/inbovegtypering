# Classify Vegetation Recordings Using the ASSOCIA Algorithm

Assigns vegetation recordings (relevés) to pre-defined vegetation types
(syntaxa) by computing Weirdness, Incompleteness, `-2ln(likelihood)`,
Modified Euclidean Distance (`MED`), and Composite Distance (`CoD`)
following van Tongeren (2007) and van Tongeren et al. (2008).

## Usage

``` r
classify_vegetation(
  data,
  synoptics,
  layer = "ALL",
  r = 0.5,
  s = 0.6,
  t = 0.5,
  syntaxon_level = c("all", "lowest", "association"),
  cover_transform = c("log", "log1p", "fraction", "none"),
  combine_layers = c("max", "overlap", "sum"),
  unmatched_species = c("penalize", "ignore")
)
```

## Arguments

- data:

  A `data.frame` containing vegetation recordings with columns:
  `recording` (plot ID), `species_number`, `pct_value` (cover percentage
  `0`–`100`), and `layer_code`.

- synoptics:

  A `data.frame`, readable CSV path, or `"default"`. If a `data.frame`,
  must contain `syntaxon_code`, `species_number`, `frequency`
  (`0`–`100`), and `mean_if_present` (`0`–`100`).

- layer:

  Character. Layer code to filter from `data` (e.g., `"K"` for herb
  layer), or `"ALL"` (default) to include all layers.

- r:

  Numeric (`0`–`1`). Extra weight for Weirdness in `CoD` (`(1 + r)` in
  ASSOCIA manual Eq. 9). Default `0.50` (equivalent to `r=1.5` in van
  Tongeren et al. 2008).

- s:

  Numeric (`0`–`1`). Exponent balancing qualitative composition (`s`)
  vs. quantitative abundance (`1 - s`) in `CoD`. Default `0.60`.

- t:

  Numeric (`0`–`1`). Weight for present species in `MED` (ASSOCIA manual
  Eq. 8; absent species receive `1 - t`). Default `0.50`.

- syntaxon_level:

  Character. Filter hierarchical syntaxon codes: `"all"` (default),
  `"lowest"` (recommended for Dutch VVN tables mixing classes,
  alliances, associations, and subassociations), or `"association"`
  (6-character codes).

- cover_transform:

  Character. Transformation applied to percentage cover before `MED`:
  `"log"` (default, ASSOCIA log-transformation), `"log1p"`, `"fraction"`
  (`cover / 100`), or `"none"`.

- combine_layers:

  Character. How to aggregate duplicate species within the same
  recording across layers: `"max"` (default), `"overlap"`, or `"sum"`.

- unmatched_species:

  Character. How to handle species in `data` that do not occur anywhere
  in `synoptics`: `"penalize"` (default) or `"ignore"`.

## Value

An object of class `inbovegclassification_list`, containing one
`inbovegclassification` object per recording.

## References

van Tongeren, O., Gremmen, N., & Hennekens, S. (2008). Assignment of
relevés to pre-defined classes by supervised clustering of plant
communities using a new composite index. *Journal of Vegetation
Science*, 19(4), 525–536.

## Examples

``` r
data("dummy_recordings")
data("dummy_synoptics")
res <- classify_vegetation(dummy_recordings, dummy_synoptics, layer = "K")
summary(res[["REC-01"]], top_n = 5)
#> Classification Summary for Recording: REC-01 
#> Sorted by: cod (ascending/best fit first)
#> Top 5 matches:
#> 
#>   syntaxon    cod nrm_cod   med nrm_llk nrm_wrd nrm_inc
#> 1   SYN-01  7.879   2.329 1.814   0.658   1.189  -0.205
#> 2   SYN-09 11.387   3.514 4.837   0.910   0.972   0.799
#> 3   SYN-02 12.302   4.632 4.889   1.698   1.423   2.285
#> 4   SYN-06 13.899   4.088 5.767   1.156   1.196   1.089
#> 5   SYN-05 16.766   5.361 7.326   1.788   1.681   1.976
```
