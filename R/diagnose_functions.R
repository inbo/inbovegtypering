#' Species-Level Extended Diagnostics for a Classified Recording
#'
#' Reproduces ASSOCIA's Extended Diagnostics (`diagn.out`) for a single
#' `inbovegclassification` object, ranking species from strongest
#' Incompleteness penalty (negative `score`: expected species missing from the
#' recording) to strongest Weirdness penalty (positive `score`: unexpected
#' species present in the recording), alongside transformed cover deviations
#' (`dcov`).
#'
#' @param object An object of class `inbovegclassification`.
#' @param synoptics The synoptic `data.frame` (or CSV path / `"default"`) used
#'   in [classify_vegetation()].
#' @param top_types Integer or character vector. Number of best-matching
#'   syntaxa by `cod` (default `5`), or explicit syntaxon codes to compare.
#' @param min_abs_score Numeric. Minimum maximum-absolute contribution
#'   (`indmx >= min_abs_score`) across the selected syntaxa required to retain
#'   a species. Defaults to `1.0` (matching ASSOCIA's `diagn.out` threshold).
#' @param species_names Optional `data.frame` mapping `species_number` to a
#'   label column `species_name`.
#'
#' @return A `data.frame` with columns `species_number` (and `species_name` if
#'   supplied), `syntaxon`, `present`, `obs_pct`, `freq_pct`,
#'   `char_cover_pct`, `score` (negative = Incompleteness, positive =
#'   Weirdness), `dcov`, and `indmx`.
#'
#' @examples
#' data("dummy_recordings")
#' data("dummy_synoptics")
#' res <- classify_vegetation(dummy_recordings, dummy_synoptics, layer = "K")
#' diag_df <- diagnose_recording(
#'   res[["REC-01"]], dummy_synoptics, top_types = 3
#' )
#' head(diag_df)
#'
#' @importFrom rlang %||%
#' @export
diagnose_recording <- function(
    object,
    synoptics,
    top_types = 5L,
    min_abs_score = 1.0,
    species_names = NULL) {
  assertthat::assert_that(inherits(object, "inbovegclassification"))

  if (is.null(object$recording_data)) {
    stop("`object` does not contain `recording_data`; re-run classification.")
  }

  syn_level <- object$parameters$syntaxon_level %||% "all"
  cov_method <- object$parameters$cover_transform %||% "log"
  syn_clean <- prepare_synoptic_table(synoptics, syntaxon_level = syn_level)

  target_types <- if (is.numeric(top_types)) {
    ord <- order(object$results$cod)
    utils::head(object$results$syntaxon[ord], top_types)
  } else {
    as.character(top_types)
  }

  syn_sub <- dplyr::filter(syn_clean, .data$syntaxon_code %in% target_types)
  if (nrow(syn_sub) == 0L) {
    stop("None of the requested `top_types` were found in `synoptics`.")
  }

  rec_df <- object$recording_data
  sp_universe <- sort(union(rec_df$species_number, syn_sub$species_number))
  eps <- 1e-4

  grid <- expand.grid(
    species_number = sp_universe,
    syntaxon = target_types,
    stringsAsFactors = FALSE
  ) |>
    dplyr::left_join(
      dplyr::select(rec_df, "species_number", obs_pct = "pct_value"),
      by = "species_number"
    ) |>
    dplyr::left_join(
      syn_sub,
      by = c("species_number", "syntaxon" = "syntaxon_code")
    ) |>
    dplyr::mutate(
      obs_pct = tidyr::replace_na(.data$obs_pct, 0),
      freq_pct = tidyr::replace_na(.data$pct_presence, 0),
      char_cover_pct = tidyr::replace_na(.data$cover_if_present, 0),
      f_prop = pmin(pmax(.data$freq_pct / 100, 0), 1),
      present = .data$obs_pct > 0,
      obs_cov = transform_cover(.data$obs_pct, method = cov_method),
      exp_cov = transform_cover(.data$char_cover_pct, method = cov_method),
      score = ifelse(
        .data$present,
        -2 * log(pmax(.data$f_prop, eps)),
        ifelse(
          .data$f_prop > 0,
          2 * log(pmax(1 - .data$f_prop, eps)),
          0
        )
      ),
      dcov = ifelse(.data$present, .data$obs_cov - .data$exp_cov, 0)
    )

  keep_sp <- grid |>
    dplyr::group_by(.data$species_number) |>
    dplyr::summarise(indmx = max(abs(.data$score)), .groups = "drop") |>
    dplyr::filter(.data$indmx >= min_abs_score)

  out <- grid |>
    dplyr::inner_join(keep_sp, by = "species_number") |>
    dplyr::select(
      "species_number",
      "syntaxon",
      "present",
      "obs_pct",
      "freq_pct",
      "char_cover_pct",
      "score",
      "dcov",
      "indmx"
    ) |>
    dplyr::arrange(.data$score)

  if (!is.null(species_names) &&
        all(c("species_number", "species_name") %in% names(species_names))) {
    sp_map <- dplyr::distinct(
      species_names[, c("species_number", "species_name")]
    )
    out <- dplyr::left_join(out, sp_map, by = "species_number")
  }

  out
}


#' Plot Diverging Species-Level Weirdness and Incompleteness Contributions
#'
#' Visualizes the output of [diagnose_recording()] as a faceted diverging bar
#' chart showing which missing species contribute to Incompleteness (negative
#' bars) and which present species contribute to Weirdness (positive bars)
#' across candidate syntaxa.
#'
#' @param diagnosis_df A `data.frame` returned by [diagnose_recording()].
#' @param max_species Integer. Maximum number of top-scoring species (`indmx`)
#'   to display (default `20`).
#'
#' @return A `ggplot` object.
#'
#' @examples
#' data("dummy_recordings")
#' data("dummy_synoptics")
#' res <- classify_vegetation(dummy_recordings, dummy_synoptics, layer = "K")
#' diag_df <- diagnose_recording(
#'   res[["REC-01"]], dummy_synoptics, top_types = 2
#' )
#' plot_species_diagnosis(diag_df)
#'
#' @importFrom ggplot2 facet_wrap geom_hline scale_fill_manual
#' @export
plot_species_diagnosis <- function(diagnosis_df, max_species = 20L) {
  assertthat::assert_that(
    is.data.frame(diagnosis_df),
    assertthat::has_name(
      diagnosis_df,
      c("species_number", "syntaxon", "score", "indmx")
    )
  )

  top_sp <- diagnosis_df |>
    dplyr::distinct(.data$species_number, .data$indmx) |>
    dplyr::slice_min(
      order_by = -.data$indmx,
      n = max_species,
      with_ties = FALSE
    )

  df_plot <- diagnosis_df |>
    dplyr::filter(.data$species_number %in% top_sp$species_number) |>
    dplyr::mutate(
      sp_label = if ("species_name" %in% names(diagnosis_df)) {
        ifelse(
          is.na(.data$species_name),
          as.character(.data$species_number),
          as.character(.data$species_name)
        )
      } else {
        paste("Sp", .data$species_number)
      },
      component = ifelse(
        .data$score >= 0,
        "Weirdness (unexpected present)",
        "Incompleteness (expected absent)"
      )
    )

  sp_ord <- df_plot |>
    dplyr::group_by(.data$sp_label) |>
    dplyr::summarise(mean_score = mean(.data$score), .groups = "drop") |>
    dplyr::arrange(.data$mean_score)

  df_plot$sp_label <- factor(df_plot$sp_label, levels = sp_ord$sp_label)
  df_plot$syntaxon <- factor(
    df_plot$syntaxon,
    levels = unique(diagnosis_df$syntaxon)
  )

  ggplot2::ggplot(
    df_plot,
    ggplot2::aes(
      x = .data$sp_label,
      y = .data$score,
      fill = .data$component
    )
  ) +
    ggplot2::geom_col(width = 0.75) +
    ggplot2::geom_hline(yintercept = 0, color = "grey30", linewidth = 0.4) +
    ggplot2::coord_flip() +
    ggplot2::facet_wrap(~syntaxon) +
    ggplot2::scale_fill_manual(
      values = c(
        "Incompleteness (expected absent)" = "#356196",
        "Weirdness (unexpected present)" = "#c04384"
      )
    ) +
    ggplot2::theme_minimal() +
    ggplot2::labs(
      x = NULL,
      y = "Contribution (-Incompleteness / +Weirdness)",
      fill = NULL
    ) +
    ggplot2::theme(legend.position = "bottom")
}
