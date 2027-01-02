#' Load consistent sensory profiles
#'
#' Filter sensory profile ratings to retain only taste descriptors used by at
#' least `min_jury` distinct panelists, optionally applying root-mean-square
#' (RMS) panelist scale normalization, and compute per-fraction and per-taste
#' summed intensities.
#'
#' @concept EDAM:topic_3370 Analytical chemistry
#' @concept EDAM:operation_2428 Validation
#' @concept EDAM:data_2048 Report
#' @param input Input `data.frame` or file path to a sensory profiles table.
#' @param min_jury Integer minimum number of distinct jurors required to retain
#'   a harmonized taste descriptor (default `2L`).
#' @param normalize_panelists Logical; if `TRUE`, apply multiplicative RMS
#'   scaling per juror (default `FALSE`).
#'
#' @details
#' A descriptor used by a single panelist cannot be told apart from an
#' idiosyncratic term, hence the default `min_jury = 2L`. When
#' `normalize_panelists = TRUE`, each juror's ratings \eqn{y_{ij}} are scaled by
#' \eqn{s_{\text{global}} / s_j}, where
#' \eqn{s_j = \sqrt{\frac{1}{N_j}\sum_i y_{ij}^2}}
#' is the root-mean-square of the juror's \eqn{N_j} positive ratings and
#' \eqn{s_{\text{global}}} the same quantity over all positive ratings.
#' Zero ratings stay zero.
#'
#' @return A `data.frame` with consistent sensory profiles and summary columns
#'   `sum`, `sum_taste`, and `group`.
#' @export
#' @examples
#' data(profiles)
#' consistent <- load_consistent_profiles(profiles, min_jury = 2L)
#' head(consistent)
load_consistent_profiles <- function(
  input,
  min_jury = 2L,
  normalize_panelists = FALSE
) {
  if (!is_scalar_finite(min_jury) || min_jury < 1) {
    stop("'min_jury' must be a single numeric value >= 1.", call. = FALSE)
  }

  profiles_df <- if (is.character(input)) {
    unique(data.table::fread(input, data.table = FALSE))
  } else {
    unique(as.data.frame(input, stringsAsFactors = FALSE))
  }

  keep_cols <- c(
    "fraction",
    "session",
    "jury",
    "taste_original",
    "taste_harmonized",
    "value"
  )
  check_required_cols(profiles_df, keep_cols, "load_consistent_profiles()")
  profiles_df <- profiles_df[, keep_cols, drop = FALSE]
  names(profiles_df)[names(profiles_df) == "taste_harmonized"] <- "taste"

  valid_taste <- !is.na(profiles_df$taste) & nzchar(profiles_df$taste)
  jury_taste <- unique(profiles_df[
    valid_taste,
    c("jury", "taste"),
    drop = FALSE
  ])
  taste_counts <- table(jury_taste$taste)
  consistent_tastes <- names(taste_counts)[taste_counts >= min_jury]

  out <- profiles_df[profiles_df$taste %in% consistent_tastes, , drop = FALSE]
  if (nrow(out) == 0L) {
    out$sum <- numeric(0)
    out$sum_taste <- numeric(0)
    out$group <- integer(0)
    return(out)
  }

  out$value <- as_num(out$value)
  if (normalize_panelists) {
    pos_vals <- out$value[is.finite(out$value) & out$value > 0]
    global_rms <- if (length(pos_vals) > 0L) sqrt(mean(pos_vals^2)) else 1
    jury_rms <- stats::ave(
      out$value,
      out$jury,
      FUN = function(v) {
        vp <- v[is.finite(v) & v > 0]
        if (length(vp) == 0L) global_rms else sqrt(mean(vp^2))
      }
    )
    out$value <- out$value * (global_rms / jury_rms)
  }

  frac_taste_key <- paste(out$fraction, out$taste, sep = "\r")
  u_ft_key <- unique(frac_taste_key)
  ft_id <- match(frac_taste_key, u_ft_key)
  ft_sum <- as.numeric(
    rowsum(out$value, ft_id, reorder = TRUE, na.rm = TRUE)[, 1L]
  )
  out$sum <- ft_sum[ft_id]

  u_t_key <- unique(out$taste)
  t_id <- match(out$taste, u_t_key)
  t_sum <- as.numeric(
    rowsum(out$value, t_id, reorder = TRUE, na.rm = TRUE)[, 1L]
  )
  out$sum_taste <- t_sum[t_id]

  out <- out[order(-out$sum_taste, out$taste), , drop = FALSE]
  out$group <- match(out$taste, unique(out$taste))
  rownames(out) <- NULL
  out
}
