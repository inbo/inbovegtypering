#' Prepare and Validate a Synoptic Reference Table
#'
#' Loads a synoptic table from a `data.frame`, CSV path, or package default,
#' validates required columns and numeric types, and optionally filters
#' hierarchical syntaxon codes to a target level.
#'
#' @param synoptics A `data.frame`, readable CSV file path, or `"default"` /
#'   `"package"` (loads `inst/extdata/synoptic_table.csv`). Must contain
#'   `syntaxon_code`, `species_number`, `frequency` (0--100), and
#'   `mean_if_present` (0--100).
#' @param syntaxon_level Character. Hierarchical filtering of `syntaxon_code`:
#'   * `"all"` (default): Retain all syntaxa in `synoptics`.
#'   * `"lowest"`: Retain finest-scale units (7-character subassociations,
#'     basal/derivative communities, and 6-character associations without
#'     7-character children), matching van Tongeren et al. (2008).
#'   * `"association"`: Retain 6-character association/`RG`/`DG` codes.
#'
#' @return A validated `data.frame` with columns `syntaxon_code`,
#'   `species_number`, `pct_presence`, and `cover_if_present`.
#' @noRd
prepare_synoptic_table <- function(
    synoptics,
    syntaxon_level = c("all", "lowest", "association")) {
  syntaxon_level <- match.arg(syntaxon_level)

  if (is.character(synoptics)) {
    if (length(synoptics) != 1L) {
      stop("`synoptics` must be a single file path string or a data.frame.")
    }
    if (synoptics %in% c("default", "package")) {
      file_path <- system.file(
        "extdata",
        "synoptic_table.csv",
        package = "inbovegtypering"
      )
      if (file_path == "") {
        stop("Default `synoptic_table.csv` not found in package `extdata`.")
      }
      synoptics <- utils::read.csv(file_path, stringsAsFactors = FALSE)
    } else {
      assertthat::assert_that(assertthat::is.readable(synoptics))
      synoptics <- utils::read.csv(synoptics, stringsAsFactors = FALSE)
    }
  }

  if (!is.data.frame(synoptics)) {
    stop("`synoptics` must be a data.frame or a valid file path.")
  }

  required_cols <- c(
    "syntaxon_code",
    "species_number",
    "frequency",
    "mean_if_present"
  )
  missing_cols <- setdiff(required_cols, colnames(synoptics))
  if (length(missing_cols) > 0L) {
    stop(
      "Synoptic table is missing required columns: ",
      paste(missing_cols, collapse = ", ")
    )
  }

  if (!is.numeric(synoptics$frequency) ||
        !is.numeric(synoptics$mean_if_present)) {
    stop("`frequency` and `mean_if_present` must be numeric (0-100 scale).")
  }

  out <- synoptics |>
    dplyr::transmute(
      syntaxon_code = trimws(as.character(.data$syntaxon_code)),
      species_number = as.integer(.data$species_number),
      pct_presence = as.numeric(.data$frequency),
      cover_if_present = as.numeric(.data$mean_if_present)
    ) |>
    dplyr::filter(
      !is.na(.data$syntaxon_code),
      .data$syntaxon_code != "",
      !is.na(.data$species_number)
    )

  if (syntaxon_level != "all") {
    codes <- unique(out$syntaxon_code)
    if (syntaxon_level == "association") {
      keep <- codes[nchar(codes) == 6L]
    } else if (syntaxon_level == "lowest") {
      parents_of_7 <- unique(substr(codes[nchar(codes) == 7L], 1L, 6L))
      keep <- codes[
        nchar(codes) == 7L |
          (nchar(codes) == 6L & !(codes %in% parents_of_7))
      ]
    }
    if (length(keep) > 0L) {
      out <- dplyr::filter(out, .data$syntaxon_code %in% keep)
    }
  }

  out
}


#' Clean and Aggregate Vegetation Recordings
#'
#' Filters recordings by vegetation layer, resolves list-columns for
#' `species_number`, drops zero or missing cover observations, and aggregates
#' multi-layer duplicate species occurrences within each recording.
#'
#' @param data Data frame with `recording`, `species_number`, `pct_value`, and
#'   `layer_code`.
#' @param layer Character. Layer code to filter, or `"ALL"` to combine layers.
#' @param combine_layers Character. Aggregation rule for duplicate species in
#'   the same recording: `"max"` (default), `"overlap"` (probabilistic
#'   independent overlap `100 * (1 - prod(1 - c / 100))`), or `"sum"`
#'   (capped at 100).
#'
#' @return A summarized data frame with one row per recording-species pair
#'   and strictly positive `pct_value`.
#' @noRd
prepare_recordings <- function(
    data,
    layer = "ALL",
    combine_layers = c("max", "overlap", "sum")) {
  combine_layers <- match.arg(combine_layers)

  if (layer != "ALL") {
    data <- dplyr::filter(data, .data$layer_code == layer)
  }

  sp_col <- if (is.list(data$species_number)) {
    purrr::map_int(data$species_number, ~ as.integer(.x[[1L]]))
  } else {
    as.integer(data$species_number)
  }

  agg_fn <- switch(
    combine_layers,
    max = function(x) max(x, na.rm = TRUE),
    overlap = function(x) {
      (1 - prod(1 - pmin(x, 100) / 100, na.rm = TRUE)) * 100
    },
    sum = function(x) min(sum(x, na.rm = TRUE), 100)
  )

  data |>
    dplyr::mutate(
      recording = as.character(.data$recording),
      species_number = sp_col,
      pct_value = as.numeric(.data$pct_value)
    ) |>
    dplyr::filter(
      !is.na(.data$species_number),
      !is.na(.data$pct_value),
      .data$pct_value > 0
    ) |>
    dplyr::group_by(.data$recording, .data$species_number) |>
    dplyr::summarise(
      pct_value = agg_fn(.data$pct_value),
      .groups = "drop"
    )
}


#' Build a Custom Synoptic Table from Pre-Classified Training Relevés
#'
#' Computes species percentage frequencies (`0`--`100`) and characteristic cover
#' (`mean_if_present`, `0`--`100`) from pre-classified training recordings so
#' custom habitat typologies can be used directly in [classify_vegetation()].
#'
#' @param recordings A `data.frame` containing `recording`, `species_number`,
#'   `pct_value`, and optionally `layer_code`.
#' @param classifications A `data.frame` mapping `recording` to `syntaxon_code`.
#' @param combine_layers Character. How to aggregate multi-layer occurrences
#'   per plot before computing frequencies: `"overlap"` (default), `"max"`, or
#'   `"sum"`.
#'
#' @return A synoptic `data.frame` with columns `syntaxon_code`,
#'   `species_number`, `frequency`, and `mean_if_present`.
#'
#' @examples
#' data("dummy_recordings")
#' labels <- data.frame(
#'   recording = c("REC-01", "REC-02", "REC-03", "REC-04", "REC-05"),
#'   syntaxon_code = c("TYPE-A", "TYPE-A", "TYPE-B", "TYPE-B", "TYPE-B")
#' )
#' syn <- create_synoptic_table(dummy_recordings, labels)
#' head(syn)
#'
#' @importFrom dplyr count inner_join n
#' @export
create_synoptic_table <- function(
    recordings,
    classifications,
    combine_layers = c("overlap", "max", "sum")) {
  combine_layers <- match.arg(combine_layers)
  assertthat::assert_that(
    is.data.frame(recordings),
    is.data.frame(classifications),
    assertthat::has_name(
      recordings,
      c("recording", "species_number", "pct_value")
    ),
    assertthat::has_name(
      classifications,
      c("recording", "syntaxon_code")
    )
  )

  if (!"layer_code" %in% names(recordings)) {
    recordings$layer_code <- "ALL"
  }

  rec_clean <- prepare_recordings(
    recordings,
    layer = "ALL",
    combine_layers = combine_layers
  )
  cls_clean <- classifications |>
    dplyr::transmute(
      recording = as.character(.data$recording),
      syntaxon_code = trimws(as.character(.data$syntaxon_code))
    ) |>
    dplyr::filter(!is.na(.data$syntaxon_code), .data$syntaxon_code != "") |>
    dplyr::distinct()

  n_plots <- cls_clean |>
    dplyr::filter(.data$recording %in% unique(rec_clean$recording)) |>
    dplyr::count(.data$syntaxon_code, name = "n_releves")

  rec_clean |>
    dplyr::inner_join(cls_clean, by = "recording") |>
    dplyr::group_by(.data$syntaxon_code, .data$species_number) |>
    dplyr::summarise(
      n_pres = dplyr::n(),
      mean_if_present = mean(.data$pct_value, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::inner_join(n_plots, by = "syntaxon_code") |>
    dplyr::transmute(
      syntaxon_code = .data$syntaxon_code,
      species_number = .data$species_number,
      frequency = round(100 * .data$n_pres / .data$n_releves, 2),
      mean_if_present = round(.data$mean_if_present, 2)
    )
}
