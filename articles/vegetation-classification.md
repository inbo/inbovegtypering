# Supervised Vegetation Classification with inbovegtypering

## 1. Ecological Motivation & Mathematical Framework

`inbovegtypering` assigns vegetation plot recordings (relevés) to
pre-defined vegetation types (syntaxa or custom habitat units) using the
supervised **ASSOCIA** composite distance index introduced by van
Tongeren (2007) and van Tongeren et al. (2008). Rather than requiring
the original training relevés, the method operates directly on a
**synoptic reference table** containing each species’ percentage
frequency ($`f_{ik}`$) and characteristic cover when present
($`CA_{ik}`$) per vegetation type $`k`$.

Every recording $`m`$ is compared against every candidate vegetation
type $`k`$ across the **union of species** occurring in the recording
and the synoptic table:

1.  **Weirdness ($`W_{mk}`$):** Qualitative surprise penalty for
    unexpected species *present* in the recording:
    ``` math
    W_{mk} = -2 \sum_{i \in \text{present}} \ln(\max(f_{ik}, 10^{-4}))
    ```
2.  **Incompleteness ($`Inc_{mk}`$):** Qualitative penalty for
    characteristic species of type $`k`$*absent* from the recording:
    ``` math
    Inc_{mk} = -2 \sum_{j \in \text{absent}} \ln(\max(1 - f_{jk}, 10^{-4}))
    ```
3.  **Total Qualitative Dissimilarity ($`-2LL_{mk}`$):**
    ``` math
    -2LL_{mk} = W_{mk} + Inc_{mk}
    ```
4.  **Modified Euclidean Distance ($`MED_{mk}`$):** Quantitative
    abundance distance comparing transformed observed cover ($`A_{im}`$)
    against characteristic cover ($`CA_{ik}`$) for present species and
    mean cover ($`\overline{A}_{jk} = f_{jk}
    CA_{jk}`$) for absent species:
    ``` math
    MED_{mk} = \sqrt{2 \left( t \sum_{i \in \text{present}} (A_{im} - CA_{ik})^2 + (1 - t) \sum_{j \in \text{absent}} (-\overline{A}_{jk})^2 \right)}
    ```
5.  **Composite Distance ($`CoD_{mk}`$):** Weighted power product
    combining floristic composition and cover dominance:
    ``` math
    CoD_{mk} = \left( \frac{(1 + r) W_{mk} + Inc_{mk}}{1 + r} \right)^s \cdot MED_{mk}^{1 - s}
    ```

For all raw distance metrics (`cod`, `llk_raw`, `weirdness`,
`incompleteness`, `med`), **lower scores indicate a closer match**.

### Correcting for Species-Poor vs. Species-Rich Vegetation Types

Species-rich or floristically heterogeneous types naturally accumulate
larger raw `-2LL`, `weirdness`, and `incompleteness` values than
species-poor types (such as *Lemnetea* or *Ruppietea* aquatic
communities). Two mechanisms prevent species-poor types from dominating
terrestrial classifications:

- **Full-universe evaluation:** Any species present in a plot that does
  not occur in a species-poor candidate type ($`f_{ik} = 0`$) receives
  the maximum Weirdness penalty ($`-2\ln(10^{-4}) \approx 18.42`$) plus
  an abundance penalty in `MED`.
- **Expected-value normalization:** `inbovegtypering` divides raw
  qualitative indices by the expected average value of a relevé
  belonging to type $`k`$ ($`E[W_k] = -2\sum f_{ik}\ln f_{ik}`$ and
  $`E[Inc_k] = -2\sum (1 - f_{ik})
  \ln(1 - f_{ik})`$), followed by subtracting $`1`$ (`nrm_llk`,
  `nrm_wrd`, `nrm_inc`):
  - **`-1` to `0`:** Recording fits the type *better* than an average
    reference relevé of that type.
  - **`0` to `1`:** Recording lies within normal variation of the type.
  - **`> 1`:** Atypical recording (more than twice the expected
    distance).
  - **`> 2` for the best match:** Recording likely belongs to a
    community **absent** from the synoptic table.

------------------------------------------------------------------------

## 2. Basic Classification Workflow

``` r

library(inbovegtypering)
library(dplyr)

data("dummy_recordings")
data("dummy_synoptics")

results <- classify_vegetation(
  data = dummy_recordings,
  synoptics = dummy_synoptics,
  layer = "K",
  cover_transform = "log"
)

print(results[["REC-01"]])
#> INBO vegetation classification object
#> Recording ID: REC-01 
#> Best matching syntaxa:
#>    syntaxon       wrd        inc       llk      med       cod
#> 1    SYN-01 1.1886884 -0.2048025 0.6584955 1.814418  7.879039
#> 41   SYN-09 0.9723336  0.7994583 0.9096194 4.837172 11.386804
#> 6    SYN-02 1.4234778  2.2847208 1.6978655 4.889197 12.302206
#> 26   SYN-06 1.1955679  1.0885513 1.1563578 5.766653 13.898823
#> 21   SYN-05 1.6806671  1.9759551 1.7880119 7.326200 16.765911
#> 16   SYN-04 2.5944227  2.7673965 2.6572559 7.819537 19.625824
summary(results[["REC-01"]], top_n = 5)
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

Visualizing top candidate types using a radial classification rose
(longer spoke = closer fit) or horizontal distance bars (shorter bar =
closer fit):

``` r

plot(results[["REC-01"]], indextype = "cod", types = 8, plot_type = "rose")
```

![](vegetation-classification_files/figure-html/visualizations-1.png)

``` r

barplot(results[["REC-01"]], indextype = "cod", types = 8, show_values = TRUE)
```

![](vegetation-classification_files/figure-html/visualizations-2.png)

------------------------------------------------------------------------

## 3. Emulating the Dutch National Classification (*De Vegetatie van Nederland*)

Hierarchical phytosociological tables such as *De Vegetatie van
Nederland* often combine 2-character Classes (`30`), 3-character Orders
(`14B`), 4-character Alliances (`16AB`), 6-character Associations /
basal communities (`12AA02`, `31RG04`), and 7-character Subassociations
(`12AA02C`) in a single file.

Because pooled Class and Order summaries dilute species frequencies
(reducing Incompleteness penalties for species-poor plots), set
`syntaxon_level` and `cover_transform` explicitly when emulating ASSOCIA
or SynBioSys:

- `syntaxon_level = "lowest"`: Retains only finest-scale units
  (subassociations, `RG`/`DG` communities, and associations without
  subassociations), matching van Tongeren et al. (2008).
- `syntaxon_level = "association"`: Retains 6-character Association /
  `RG` codes, matching association-level SynBioSys outputs.
- `cover_transform = "log"`: Applies ASSOCIA’s natural-logarithm
  transformation to positive percentage covers so high-cover dominants
  do not overwhelm low-cover diagnostic herbs.
- `combine_layers = "overlap"`: Combines duplicate species across
  vertical layers (`kl`, `s1`, `b1`) via probabilistic layer overlap
  $`100 \times (1 - \prod (1 - C_l / 100))`$.

``` r

# Example call for Dutch Turboveg exports against De Vegetatie van Nederland:
nl_fit <- classify_vegetation(
  data = turboveg_recordings,
  synoptics = vvn_synoptics,
  layer = "ALL",
  syntaxon_level = "lowest",
  cover_transform = "log",
  combine_layers = "overlap",
  unmatched_species = "penalize"
)
```

------------------------------------------------------------------------

## 4. Ecological Interpretation & Species-Level Diagnostics

When two candidate types achieve similar `cod` scores, use `nrm_inc` and
`nrm_wrd` to diagnose mosaics versus fragmentary stands:

| Diagnostic Pattern (Top 2 Types) | Ecological Interpretation |
|:---|:---|
| Steep rise in `cod` to Rank 2; `nrm_llk <= 1` | **Clear assignment** to Rank 1 |
| Similar `cod`; both `nrm_inc < 1` and `nrm_wrd > 1` | **Spatial mixture / mosaic** (plot spans two micro-habitats) |
| Similar `cod`; both `nrm_inc > 1` and `nrm_wrd < 1` | **Fragmentary / transitional stand** (assign at Alliance level) |
| Lowest `nrm_llk > 2` across all candidates | **Novel / unrepresented community** |

To inspect **which exact species** drive `Weirdness` (`+score`) versus
`Incompleteness` (`-score`) across the top candidate syntaxa—reproducing
ASSOCIA’s `diagn.out` table—use
[`diagnose_recording()`](https://inbo.github.io/inbovegtypering/reference/diagnose_recording.md)
and
[`plot_species_diagnosis()`](https://inbo.github.io/inbovegtypering/reference/plot_species_diagnosis.md):

``` r

diag_rec1 <- diagnose_recording(
  results[["REC-01"]],
  synoptics = dummy_synoptics,
  top_types = 3,
  min_abs_score = 1.5
)

head(diag_rec1, 10)
#>    species_number syntaxon present obs_pct freq_pct char_cover_pct       score
#> 1               4   SYN-02   FALSE       0     97.7           66.1 -7.54452213
#> 2              16   SYN-09   FALSE       0     91.7           74.7 -4.97782934
#> 3              16   SYN-01   FALSE       0     18.0            5.3 -0.39690188
#> 4               4   SYN-01   FALSE       0     17.7            9.9 -0.38959816
#> 5               4   SYN-09   FALSE       0     11.5            3.9 -0.24433527
#> 6              16   SYN-02   FALSE       0      1.9            7.0 -0.03836564
#> 7               1   SYN-01    TRUE      70     82.9           54.8  0.37507025
#> 8               1   SYN-09    TRUE      70     19.7            5.9  3.24910310
#> 9              15   SYN-02    TRUE       5     13.3            3.2  4.03481230
#> 10             18   SYN-09    TRUE       2      6.4            5.4  5.49774439
#>          dcov    indmx
#> 1   0.0000000 7.544522
#> 2   0.0000000 4.977829
#> 3   0.0000000 4.977829
#> 4   0.0000000 7.544522
#> 5   0.0000000 7.544522
#> 6   0.0000000 4.977829
#> 7   0.2448050 6.115215
#> 8   2.4735429 6.115215
#> 9   0.4462871 7.726466
#> 10 -0.9932518 9.656627
plot_species_diagnosis(diag_rec1, max_species = 12)
```

![](vegetation-classification_files/figure-html/species-diagnostics-1.png)

------------------------------------------------------------------------

## 5. Building Custom Classification Systems (Flemish / INBO Typologies)

To use `inbovegtypering` with custom habitat classifications (e.g., BWK
units or Flemish Natura 2000 subtypes), generate a custom synoptic
reference table from verified training recordings with
[`create_synoptic_table()`](https://inbo.github.io/inbovegtypering/reference/create_synoptic_table.md):

``` r

training_labels <- data.frame(
  recording = c("REC-01", "REC-02", "REC-03", "REC-04", "REC-05"),
  syntaxon_code = c("HAB-1", "HAB-1", "HAB-2", "HAB-2", "HAB-2")
)

custom_synoptics <- create_synoptic_table(
  recordings = dummy_recordings,
  classifications = training_labels
)

custom_results <- classify_vegetation(dummy_recordings, custom_synoptics)
summary(custom_results[["REC-01"]], top_n = 2)
#> Classification Summary for Recording: REC-01 
#> Sorted by: cod (ascending/best fit first)
#> Top 2 matches:
#> 
#>   syntaxon    cod nrm_cod   med nrm_llk nrm_wrd nrm_inc
#> 1    HAB-1  1.751   1.360 1.155   0.000   0.000   0.000
#> 2    HAB-2 24.752   6.297 8.427   2.093   3.432   0.569
```

## References

- van Tongeren, O. (2007). *ASSOCIA Short Guide: Assignment of relevés
  or samples to community types*. Data-Analyse Ecologie, Arnhem/Diever.
- van Tongeren, O., Gremmen, N., & Hennekens, S. (2008). Assignment of
  relevés to pre-defined classes by supervised clustering of plant
  communities using a new composite index. *Journal of Vegetation
  Science*, 19(4), 525–536.
