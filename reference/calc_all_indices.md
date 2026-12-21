# Core Calculation of ASSOCIA Indices for a Single Recording-Syntaxon Pair

Computes Weirdness, Incompleteness, `-2ln(likelihood)`, Modified
Euclidean Distance (`MED`), Composite Distance (`CoD`), and
richness-normalized indices based on van Tongeren (2007) and van
Tongeren et al. (2008).

## Usage

``` r
calc_all_indices(data, r = 0.5, s = 0.6, t = 0.5, eps = 1e-04)
```

## Arguments

- data:

  A `data.frame` spanning the union of species in the recording and
  syntaxon, with columns:

  - `presence`: Logical, `TRUE` if species is present in the relevé.

  - `pct_presence`: Numeric frequency of the species in the syntaxon on
    a `0`–`1` proportion scale (`0` if absent from the syntaxon).

  - `pct_value`: Numeric (transformed) abundance in the relevé.

  - `cover_if_present`: Numeric (transformed) characteristic abundance
    (`CA`) of the species in the syntaxon.

- r:

  Numeric (`0`–`1`). Extra weight for Weirdness in `CoD` (`(1 + r)` in
  ASSOCIA manual Eq. 9; default `0.5`).

- s:

  Numeric (`0`–`1`). Power exponent balancing qualitative (`s`) vs.
  quantitative (`1 - s`) components (default `0.6`).

- t:

  Numeric (`0`–`1`). Weight for present species in `MED` (ASSOCIA manual
  Eq. 8; absent species receive `1 - t`; default `0.5`).

- eps:

  Numeric. Floor for zero or unit probabilities inside `-2ln(p)`.
  Defaults to `1e-4`.

## Value

A one-row `data.frame` containing raw indices (`weirdness`,
`incompleteness`, `llk_raw`, `med`, `cod`), normalized indices
(`nrm_wrd`, `nrm_inc`, `nrm_llk`, `oddity`, `nrm_cod`), and legacy
aliases (`wrd`, `inc`, `llk`).

## Examples

``` r
df <- data.frame(
  presence = c(TRUE, FALSE, TRUE),
  pct_presence = c(0.85, 0.70, 0.05),
  pct_value = log(c(25, 0, 2) + 1),
  cover_if_present = log(c(20, 15, 2) + 1)
)
calc_all_indices(df, r = 0.5, s = 0.6, t = 0.5)
#>   weirdness incompleteness  llk_raw      med      cod      wrd       inc
#> 1  6.316502       2.407946 8.724448 1.952528 4.524111 4.874721 0.7336109
#>        llk  nrm_wrd   nrm_inc  nrm_llk   oddity  nrm_cod
#> 1 2.540512 4.874721 0.7336109 2.540512 5.608332 4.680663
```
