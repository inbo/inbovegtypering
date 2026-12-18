#' Transform Percentage Cover Values for Abundance Distance Calculation
#'
#' @param x Numeric vector of percentage covers (`0`--`100`).
#' @param method Character: `"log"` (`ln(x)` for `x > 0`, matching ASSOCIA
#'   log-transformation), `"log1p"` (`ln(x + 1)`), `"fraction"` (`x / 100`), or
#'   `"none"`.
#'
#' @return Numeric vector of transformed abundances (`0` where `x <= 0`).
#' @noRd
transform_cover <- function(
    x,
    method = c("log", "log1p", "fraction", "none")) {
  method <- match.arg(method)
  out <- numeric(length(x))
  pos <- !is.na(x) & x > 0
  if (!any(pos)) {
    return(out)
  }

  out[pos] <- switch(
    method,
    log = log(pmax(x[pos], 1e-6)),
    log1p = log1p(x[pos]),
    fraction = x[pos] / 100,
    none = x[pos]
  )
  out
}


#' Core Calculation of ASSOCIA Indices for a Single Recording-Syntaxon Pair
#'
#' Computes Weirdness, Incompleteness, `-2ln(likelihood)`, Modified Euclidean
#' Distance (`MED`), Composite Distance (`CoD`), and richness-normalized indices
#' based on van Tongeren (2007) and van Tongeren et al. (2008).
#'
#' @param data A `data.frame` spanning the union of species in the recording
#'   and syntaxon, with columns:
#'   * `presence`: Logical, `TRUE` if species is present in the relevé.
#'   * `pct_presence`: Numeric frequency of the species in the syntaxon on a
#'     `0`--`1` proportion scale (`0` if absent from the syntaxon).
#'   * `pct_value`: Numeric (transformed) abundance in the relevé.
#'   * `cover_if_present`: Numeric (transformed) characteristic abundance (`CA`)
#'     of the species in the syntaxon.
#' @param r Numeric (`0`--`1`). Extra weight for Weirdness in `CoD`
#'   (`(1 + r)` in ASSOCIA manual Eq. 9; default `0.5`).
#' @param s Numeric (`0`--`1`). Power exponent balancing qualitative (`s`) vs.
#'   quantitative (`1 - s`) components (default `0.6`).
#' @param t Numeric (`0`--`1`). Weight for present species in `MED` (ASSOCIA
#'   manual Eq. 8; absent species receive `1 - t`; default `0.5`).
#' @param eps Numeric. Floor for zero or unit probabilities inside `-2ln(p)`.
#'   Defaults to `1e-4`.
#'
#' @return A one-row `data.frame` containing raw indices (`weirdness`,
#'   `incompleteness`, `llk_raw`, `med`, `cod`), normalized indices (`nrm_wrd`,
#'   `nrm_inc`, `nrm_llk`, `oddity`, `nrm_cod`), and legacy aliases (`wrd`,
#'   `inc`, `llk`).
#'
#' @examples
#' df <- data.frame(
#'   presence = c(TRUE, FALSE, TRUE),
#'   pct_presence = c(0.85, 0.70, 0.05),
#'   pct_value = log(c(25, 0, 2) + 1),
#'   cover_if_present = log(c(20, 15, 2) + 1)
#' )
#' calc_all_indices(df, r = 0.5, s = 0.6, t = 0.5)
#'
#' @export
calc_all_indices <- function(data, r = 0.5, s = 0.6, t = 0.5, eps = 1e-4) {
  f_raw <- pmin(pmax(data$pct_presence, 0), 1)
  pres <- as.logical(data$presence)

  # 1. Raw qualitative components (clamp strictly where evaluated)
  f_pres <- pmax(f_raw[pres], eps)
  weirdness_raw <- -2 * sum(log(f_pres))

  abs_in_type <- (!pres) & (f_raw > 0)
  f_abs <- pmin(f_raw[abs_in_type], 1 - eps)
  incompleteness_raw <- -2 * sum(log(1 - f_abs))

  llk_raw <- weirdness_raw + incompleteness_raw

  # 2. Expected baselines for richness normalization (0 * log(0) = 0)
  mid <- f_raw > 0 & f_raw < 1
  exp_weirdness <- sum(-2 * f_raw[mid] * log(f_raw[mid]))
  exp_incompleteness <- sum(-2 * (1 - f_raw[mid]) * log(1 - f_raw[mid]))
  exp_llk <- exp_weirdness + exp_incompleteness

  nrm_wrd <- if (exp_weirdness > 0) {
    (weirdness_raw / exp_weirdness) - 1
  } else {
    NA_real_
  }
  nrm_inc <- if (exp_incompleteness > 0) {
    (incompleteness_raw / exp_incompleteness) - 1
  } else {
    NA_real_
  }
  nrm_llk <- if (exp_llk > 0) {
    (llk_raw / exp_llk) - 1
  } else {
    NA_real_
  }
  oddity <- nrm_wrd + nrm_inc

  # 3. Modified Euclidean Distance (ASSOCIA manual Eq. 8)
  diff_present <- (data$pct_value[pres] - data$cover_if_present[pres])^2
  avg_abund_absent <- data$cover_if_present[abs_in_type] * f_raw[abs_in_type]
  diff_absent <- avg_abund_absent^2

  med <- sqrt(2 * (t * sum(diff_present) + (1 - t) * sum(diff_absent)))

  # 4. Composite Distance (ASSOCIA manual Eq. 9)
  qual_part_raw <- ((1 + r) * weirdness_raw + incompleteness_raw) / (1 + r)
  cod <- (qual_part_raw^s) * (med^(1 - s))

  qual_part_nrm <- ((1 + r) * nrm_wrd + nrm_inc) / (1 + r)
  nrm_cod <- (pmax(0, qual_part_nrm + 1)^s) * ((med + 1)^(1 - s))

  data.frame(
    weirdness = weirdness_raw,
    incompleteness = incompleteness_raw,
    llk_raw = llk_raw,
    med = med,
    cod = cod,
    wrd = nrm_wrd,
    inc = nrm_inc,
    llk = nrm_llk,
    nrm_wrd = nrm_wrd,
    nrm_inc = nrm_inc,
    nrm_llk = nrm_llk,
    oddity = oddity,
    nrm_cod = nrm_cod
  )
}


#' Vectorized Sparse-Matrix Calculation of ASSOCIA Indices
#'
#' Evaluates all recordings against all syntaxa simultaneously across the union
#' of species without constructing a dense Cartesian join table.
#'
#' @param recordings Cleaned recordings from `prepare_recordings()`.
#' @param synoptics Cleaned synoptics from `prepare_synoptic_table()`.
#' @param r,s,t,eps Numeric ASSOCIA parameters.
#' @param cover_transform Character cover transformation mode.
#' @param unmatched_species `"penalize"` (default) or `"ignore"`.
#'
#' @return A `data.frame` with one row per `(recording, syntaxon)`.
#' @importFrom Matrix sparseMatrix crossprod colSums
#' @importFrom utils head
#' @noRd
calculate_indices_matrix <- function(
    recordings,
    synoptics,
    r = 0.5,
    s = 0.6,
    t = 0.5,
    eps = 1e-4,
    cover_transform = c("log", "log1p", "fraction", "none"),
    unmatched_species = c("penalize", "ignore")) {
  cover_transform <- match.arg(cover_transform)
  unmatched_species <- match.arg(unmatched_species)

  syn_sp <- sort(unique(synoptics$species_number))
  rec_sp <- sort(unique(recordings$species_number))
  missing_sp <- setdiff(rec_sp, syn_sp)

  if (length(missing_sp) > 0L) {
    msg_sp <- paste(utils::head(missing_sp, 5L), collapse = ", ")
    warning(
      sprintf(
        paste0(
          "%d species in `data` are missing from `synoptics` ",
          "(e.g., %s); unmatched_species = '%s'."
        ),
        length(missing_sp),
        msg_sp,
        unmatched_species
      ),
      call. = FALSE
    )
  }

  if (unmatched_species == "ignore") {
    recordings <- dplyr::filter(recordings, .data$species_number %in% syn_sp)
    all_sp <- syn_sp
  } else {
    all_sp <- sort(union(syn_sp, rec_sp))
  }

  if (nrow(recordings) == 0L) {
    stop("No valid recording observations remain after species filtering.")
  }

  types <- sort(unique(synoptics$syntaxon_code))
  plots <- unique(recordings$recording)

  f_mat <- Matrix::sparseMatrix(
    i = match(synoptics$species_number, all_sp),
    j = match(synoptics$syntaxon_code, types),
    x = pmin(pmax(synoptics$pct_presence / 100, 0), 1),
    dims = c(length(all_sp), length(types)),
    dimnames = list(all_sp, types)
  )
  c_mat <- Matrix::sparseMatrix(
    i = match(synoptics$species_number, all_sp),
    j = match(synoptics$syntaxon_code, types),
    x = transform_cover(synoptics$cover_if_present, method = cover_transform),
    dims = c(length(all_sp), length(types)),
    dimnames = list(all_sp, types)
  )

  p_mat <- Matrix::sparseMatrix(
    i = match(recordings$species_number, all_sp),
    j = match(recordings$recording, plots),
    x = 1,
    dims = c(length(all_sp), length(plots)),
    dimnames = list(all_sp, plots)
  )
  a_mat <- Matrix::sparseMatrix(
    i = match(recordings$species_number, all_sp),
    j = match(recordings$recording, plots),
    x = transform_cover(recordings$pct_value, method = cover_transform),
    dims = c(length(all_sp), length(plots)),
    dimnames = list(all_sp, plots)
  )

  f_dense <- as.matrix(f_mat)
  c_dense <- as.matrix(c_mat)

  # Expected baselines per syntaxon (1 x K)
  mid <- f_dense > 0 & f_dense < 1
  ew_mat <- matrix(0, nrow = nrow(f_dense), ncol = ncol(f_dense))
  einc_mat <- matrix(0, nrow = nrow(f_dense), ncol = ncol(f_dense))
  ew_mat[mid] <- -2 * f_dense[mid] * log(f_dense[mid])
  einc_mat[mid] <- -2 * (1 - f_dense[mid]) * log(1 - f_dense[mid])

  exp_w <- colSums(ew_mat)
  exp_inc <- colSums(einc_mat)
  exp_llk <- exp_w + exp_inc

  exp_w_safe <- ifelse(exp_w > 0, exp_w, NA_real_)
  exp_inc_safe <- ifelse(exp_inc > 0, exp_inc, NA_real_)
  exp_llk_safe <- ifelse(exp_llk > 0, exp_llk, NA_real_)

  # Weirdness & Incompleteness (M x K)
  w_pen <- -2 * log(pmax(f_dense, eps))
  inc_pen <- ifelse(f_dense > 0, -2 * log(pmax(1 - f_dense, eps)), 0)

  w_mat <- as.matrix(Matrix::crossprod(p_mat, w_pen))
  inc_mat <- outer(rep(1, length(plots)), colSums(inc_pen)) -
    as.matrix(Matrix::crossprod(p_mat, inc_pen))
  ll_mat <- w_mat + inc_mat

  # Modified Euclidean Distance (M x K)
  a2_pres <- Matrix::colSums(a_mat^2)
  pres_sq <- outer(a2_pres, rep(1, length(types))) -
    2 * as.matrix(Matrix::crossprod(a_mat, c_dense)) +
    as.matrix(Matrix::crossprod(p_mat, c_dense^2))

  abar_sq <- (f_dense * c_dense)^2
  abs_sq <- outer(rep(1, length(plots)), colSums(abar_sq)) -
    as.matrix(Matrix::crossprod(p_mat, abar_sq))

  med_mat <- sqrt(pmax(0, 2 * (t * pres_sq + (1 - t) * abs_sq)))

  # Composite Distance & Normalized Indices (M x K)
  qual_raw <- ((1 + r) * w_mat + inc_mat) / (1 + r)
  cod_mat <- (qual_raw^s) * (med_mat^(1 - s))

  nrm_w <- sweep(w_mat, 2L, exp_w_safe, "/") - 1
  nrm_inc <- sweep(inc_mat, 2L, exp_inc_safe, "/") - 1
  nrm_ll <- sweep(ll_mat, 2L, exp_llk_safe, "/") - 1
  oddity_mat <- nrm_w + nrm_inc

  qual_nrm <- ((1 + r) * nrm_w + nrm_inc) / (1 + r)
  nrm_cod <- (pmax(0, qual_nrm + 1)^s) * ((med_mat + 1)^(1 - s))

  grid_rec <- rep(plots, times = length(types))
  grid_syn <- rep(types, each = length(plots))

  data.frame(
    recording = grid_rec,
    syntaxon = grid_syn,
    weirdness = as.vector(w_mat),
    incompleteness = as.vector(inc_mat),
    llk_raw = as.vector(ll_mat),
    med = as.vector(med_mat),
    cod = as.vector(cod_mat),
    wrd = as.vector(nrm_w),
    inc = as.vector(nrm_inc),
    llk = as.vector(nrm_ll),
    nrm_wrd = as.vector(nrm_w),
    nrm_inc = as.vector(nrm_inc),
    nrm_llk = as.vector(nrm_ll),
    oddity = as.vector(oddity_mat),
    nrm_cod = as.vector(nrm_cod),
    stringsAsFactors = FALSE
  )
}
