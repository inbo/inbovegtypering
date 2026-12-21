#' Print Method for inbovegclassification
#'
#' @param x An `inbovegclassification` object.
#' @param ... Additional arguments (unused).
#' @return `x` invisibly.
#' @export
print.inbovegclassification <- function(x, ...) {
  cat("INBO vegetation classification object\n")
  cat("Recording ID:", x$recording_id, "\n")
  cat("Best matching syntaxa:\n")
  ord <- order(x$results$cod)
  cols <- c("syntaxon", "wrd", "inc", "llk", "med", "cod")
  print(utils::head(x$results[ord, cols]))
  invisible(x)
}

#' Print Method for inbovegclassification_list
#'
#' @param x An `inbovegclassification_list` object.
#' @param ... Additional arguments (unused).
#' @return `x` invisibly.
#' @export
print.inbovegclassification_list <- function(x, ...) {
  cat("List of INBO vegetation classifications\n")
  cat("Number of recordings classified:", length(x), "\n")
  invisible(x)
}

#' Summary for a Single Vegetation Classification
#'
#' Summarizes classification results for a single recording, sorted ascending
#' by a chosen distance index.
#'
#' @param object An object of class `inbovegclassification`.
#' @param sort_by Character. Column name to sort by (ascending). Defaults to
#'   `"cod"`.
#' @param indices Character vector. Columns to display in the summary output.
#'   Defaults to `c("cod", "nrm_cod", "med", "nrm_llk", "nrm_wrd", "nrm_inc")`.
#' @param top_n Numeric. Number of best-matching syntaxa to return (`20` by
#'   default; `Inf` for all).
#' @param digits Integer. Number of decimal digits for rounding numeric columns
#'   when printing (defaults to `3`).
#' @param ... Additional arguments (unused).
#'
#' @return A `data.frame` of class `summary.inbovegclassification`.
#'
#' @importFrom dplyr arrange select all_of
#' @importFrom utils head
#' @importFrom assertthat assert_that has_name is.number is.count
#' @export
summary.inbovegclassification <- function(
    object,
    sort_by = "cod",
    indices = c(
      "cod", "nrm_cod", "med",
      "nrm_llk", "nrm_wrd", "nrm_inc"
    ),
    top_n = 20,
    digits = 3,
    ...) {
  assertthat::assert_that(
    assertthat::has_name(object$results, sort_by),
    msg = paste("Column", sort_by, "not found in results.")
  )

  missing_indices <- setdiff(indices, colnames(object$results))
  if (length(missing_indices) > 0L) {
    stop(
      "Indices not found in results: ",
      paste(missing_indices, collapse = ", ")
    )
  }

  assertthat::assert_that(
    assertthat::is.number(top_n) || is.infinite(top_n)
  )

  cols_to_select <- unique(c("syntaxon", indices))

  summary_df <- object$results |>
    dplyr::arrange(.data[[sort_by]]) |>
    dplyr::select(dplyr::all_of(cols_to_select)) |>
    utils::head(top_n)

  attr(summary_df, "recording_id") <- object$recording_id
  attr(summary_df, "sorted_by") <- sort_by
  attr(summary_df, "digits") <- digits

  class(summary_df) <- c("summary.inbovegclassification", class(summary_df))
  summary_df
}

#' Print Method for summary.inbovegclassification
#'
#' @param x A `summary.inbovegclassification` object.
#' @param ... Additional arguments (unused).
#' @return `x` invisibly.
#' @export
print.summary.inbovegclassification <- function(x, ...) {
  rec_id <- attr(x, "recording_id")
  sort_col <- attr(x, "sorted_by")
  digits <- attr(x, "digits")

  cat("Classification Summary for Recording:", rec_id, "\n")
  cat("Sorted by:", sort_col, "(ascending/best fit first)\n")
  cat("Top", nrow(x), "matches:\n\n")

  df_fmt <- as.data.frame(x)
  if (!is.null(digits) && is.numeric(digits)) {
    num_cols <- vapply(df_fmt, is.numeric, logical(1L))
    df_fmt[num_cols] <- lapply(df_fmt[num_cols], round, digits = digits)
  }
  print.data.frame(df_fmt)
  invisible(x)
}

#' Summary for a List of Vegetation Classifications
#'
#' Summarizes results across multiple classified recordings.
#'
#' @param object An object of class `inbovegclassification_list`.
#' @param recording_ids Character vector of specific recording IDs to summarize,
#'   or `NULL` (default) for all recordings.
#' @param ... Arguments passed to [summary.inbovegclassification()].
#'
#' @return A list of class `summary.inbovegclassification_list`.
#' @export
summary.inbovegclassification_list <- function(
    object,
    recording_ids = NULL,
    ...) {
  if (!is.null(recording_ids)) {
    available_ids <- names(object)
    missing_ids <- setdiff(recording_ids, available_ids)

    if (length(missing_ids) > 0L) {
      warning(
        "The following recording IDs were not found: ",
        paste(missing_ids, collapse = ", ")
      )
    }

    keys_to_use <- intersect(recording_ids, available_ids)
    if (length(keys_to_use) == 0L) {
      stop("No valid recording IDs found in the object.")
    }
    subset_obj <- object[keys_to_use]
  } else {
    subset_obj <- object
  }

  res_list <- lapply(subset_obj, function(x) {
    summary(x, ...)
  })

  class(res_list) <- "summary.inbovegclassification_list"
  res_list
}

#' Print Method for summary.inbovegclassification_list
#'
#' @param x A `summary.inbovegclassification_list` object.
#' @param ... Additional arguments (unused).
#' @return `x` invisibly.
#' @export
print.summary.inbovegclassification_list <- function(x, ...) { #nolint
  if (length(x) == 0L) {
    cat("Empty classification summary list.\n")
    return(invisible(x))
  }

  for (i in seq_along(x)) {
    print(x[[i]])
    cat("\n--------------------------------------------------------\n\n")
  }
  invisible(x)
}
