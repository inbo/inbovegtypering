#' Classify Vegetation Recordings Using the ASSOCIA Algorithm
#'
#' Assigns vegetation recordings (relevés) to pre-defined vegetation types
#' (syntaxa) by computing Weirdness, Incompleteness, `-2ln(likelihood)`,
#' Modified Euclidean Distance (`MED`), and Composite Distance (`CoD`)
#' following van Tongeren (2007) and van Tongeren et al. (2008).
#'
#' @param data A `data.frame` containing vegetation recordings with columns:
#'   `recording` (plot ID), `species_number`, `pct_value` (cover percentage
#'   `0`--`100`), and `layer_code`.
#' @param synoptics A `data.frame`, readable CSV path, or `"default"`. If a
#'   `data.frame`, must contain `syntaxon_code`, `species_number`, `frequency`
#'   (`0`--`100`), and `mean_if_present` (`0`--`100`).
#' @param layer Character. Layer code to filter from `data` (e.g., `"K"` for
#'   herb layer), or `"ALL"` (default) to include all layers.
#' @param r Numeric (`0`--`1`). Extra weight for Weirdness in `CoD`
#'   (`(1 + r)` in ASSOCIA manual Eq. 9). Default `0.50` (equivalent to
#'   `r=1.5` in van Tongeren et al. 2008).
#' @param s Numeric (`0`--`1`). Exponent balancing qualitative composition (`s`)
#'   vs. quantitative abundance (`1 - s`) in `CoD`. Default `0.60`.
#' @param t Numeric (`0`--`1`). Weight for present species in `MED` (ASSOCIA
#'   manual Eq. 8; absent species receive `1 - t`). Default `0.50`.
#' @param syntaxon_level Character. Filter hierarchical syntaxon codes:
#'   `"all"` (default), `"lowest"` (recommended for Dutch VVN tables mixing
#'   classes, alliances, associations, and subassociations), or
#'   `"association"` (6-character codes).
#' @param cover_transform Character. Transformation applied to percentage cover
#'   before `MED`: `"log"` (default, ASSOCIA log-transformation), `"log1p"`,
#'   `"fraction"` (`cover / 100`), or `"none"`.
#' @param combine_layers Character. How to aggregate duplicate species within
#'   the same recording across layers: `"max"` (default), `"overlap"`, or
#'   `"sum"`.
#' @param unmatched_species Character. How to handle species in `data` that do
#'   not occur anywhere in `synoptics`: `"penalize"` (default) or `"ignore"`.
#'
#' @return An object of class `inbovegclassification_list`, containing one
#'   `inbovegclassification` object per recording.
#'
#' @references
#' van Tongeren, O., Gremmen, N., & Hennekens, S. (2008). Assignment of
#' relevés to pre-defined classes by supervised clustering of plant communities
#' using a new composite index. *Journal of Vegetation Science*, 19(4),
#' 525--536.
#'
#' @examples
#' data("dummy_recordings")
#' data("dummy_synoptics")
#' res <- classify_vegetation(dummy_recordings, dummy_synoptics, layer = "K")
#' summary(res[["REC-01"]], top_n = 5)
#'
#' @importFrom dplyr filter mutate group_by summarise transmute
#' @importFrom dplyr left_join ungroup distinct
#' @importFrom tidyr replace_na
#' @importFrom purrr map_int
#' @importFrom assertthat assert_that has_name is.readable
#' @importFrom utils read.csv
#' @export
classify_vegetation <- function(
    data,
    synoptics,
    layer = "ALL",
    r = 0.50,
    s = 0.60,
    t = 0.50,
    syntaxon_level = c("all", "lowest", "association"),
    cover_transform = c("log", "log1p", "fraction", "none"),
    combine_layers = c("max", "overlap", "sum"),
    unmatched_species = c("penalize", "ignore")) {
  syntaxon_level <- match.arg(syntaxon_level)
  cover_transform <- match.arg(cover_transform)
  combine_layers <- match.arg(combine_layers)
  unmatched_species <- match.arg(unmatched_species)

  assertthat::assert_that(
    is.data.frame(data),
    assertthat::has_name(
      data,
      c("recording", "species_number", "pct_value", "layer_code")
    ),
    is.numeric(r),
    is.numeric(s),
    is.numeric(t)
  )

  synoptics_clean <- prepare_synoptic_table(
    synoptics,
    syntaxon_level = syntaxon_level
  )
  recordings_clean <- prepare_recordings(
    data,
    layer = layer,
    combine_layers = combine_layers
  )

  results_df <- calculate_indices_matrix(
    recordings = recordings_clean,
    synoptics = synoptics_clean,
    r = r,
    s = s,
    t = t,
    cover_transform = cover_transform,
    unmatched_species = unmatched_species
  )

  rec_order <- unique(recordings_clean$recording)
  rec_fac_res <- factor(results_df$recording, levels = rec_order)
  rec_fac_dat <- factor(recordings_clean$recording, levels = rec_order)
  results_list <- split(results_df, rec_fac_res)
  rec_split <- split(recordings_clean, rec_fac_dat)

  params <- list(
    layer = layer,
    r = r,
    s = s,
    t = t,
    syntaxon_level = syntaxon_level,
    cover_transform = cover_transform,
    combine_layers = combine_layers,
    unmatched_species = unmatched_species
  )

  classification_objects <- lapply(rec_order, function(rec_id) {
    structure(
      list(
        recording_id = rec_id,
        results = results_list[[rec_id]],
        recording_data = rec_split[[rec_id]],
        parameters = params
      ),
      class = "inbovegclassification"
    )
  })
  names(classification_objects) <- rec_order

  structure(classification_objects, class = "inbovegclassification_list")
}
