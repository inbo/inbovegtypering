# Changelog

## inbovegtypering 0.3.1

- resolving issues to make the package INBO checklist compatible

## inbovegtypering 0.3.0 (gemini carbon review)

- Evaluate recordings across the full union of species in the recording
  and synoptic table so unexpected species receive proper Weirdness and
  MED penalties against species-poor syntaxa.
- Replace Cartesian join +
  [`dplyr::do()`](https://dplyr.tidyverse.org/reference/do.html) loop
  with fast [Matrix](https://codeberg.org/jaganmn/Matrix) sparse algebra
  (`calculate_indices_matrix()`).
- Add `cover_transform` (`"log"`, `"log1p"`, `"fraction"`, `"none"`),
  `syntaxon_level` (`"all"`, `"lowest"`, `"association"`),
  `combine_layers` (`"max"`, `"overlap"`, `"sum"`), and
  `unmatched_species` (`"penalize"`, `"ignore"`) options to
  [`classify_vegetation()`](https://inbo.github.io/inbovegtypering/reference/classify_vegetation.md).
- Fix zero-frequency clamping in expected Weirdness and Incompleteness
  baselines
  ([`calc_all_indices()`](https://inbo.github.io/inbovegtypering/reference/calc_all_indices.md)).
- Add
  [`diagnose_recording()`](https://inbo.github.io/inbovegtypering/reference/diagnose_recording.md)
  and
  [`plot_species_diagnosis()`](https://inbo.github.io/inbovegtypering/reference/plot_species_diagnosis.md)
  for species-level Weirdness and Incompleteness diagnostics
  (`diagn.out` equivalent).
- Add
  [`create_synoptic_table()`](https://inbo.github.io/inbovegtypering/reference/create_synoptic_table.md)
  to build custom synoptic reference tables from classified training
  relevés.
- Add package vignette (`vignettes/vegetation-classification.Rmd`) and
  updated `testthat` unit test suite.

## inbovegtypering 0.2.1

- Some internal styling

## inbovegtypering 0.2.0

- Complete overhaul
- Proof of concept

## inbovegtypering 0.1.1

- Restyle code

## inbovegtypering 0.1.0

- Create framework for different classifications

## inbovegtypering 0.0.4

- Added a `NEWS.md` file to track changes to the package.
- Add [`checklist`](https://inbo.github.io/checklist/) infrastructure.
