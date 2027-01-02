#' Reshape and filter LC-MS feature peak areas by contiguous fraction runs
#'
#' Sorts `:area` columns by parsed fraction number, skips row deduplication
#' when feature IDs are already unique, and computes bidirectional contiguous
#' run lengths in integer arithmetic so only observations belonging to runs of
#' length at least `min_width` with finite area `>= min_area_ion` are retained.
#'
#' @param input_ions Path or `data.frame` of MZmine feature areas.
#' @param min_width Minimum contiguous fraction run length.
#' @param min_area_ion Minimum positive finite peak area threshold.
#'
#' @return Long `data.frame` with columns `fraction`, `id_ion`, and
#'   `intensity_ion`.
#' @noRd
prepare_ion_intensities_df <- function(
  input_ions,
  min_width,
  min_area_ion
) {
  raw_ions <- if (is.data.frame(input_ions)) {
    as.data.frame(input_ions, stringsAsFactors = FALSE)
  } else {
    data.table::fread(input_ions, data.table = FALSE)
  }

  empty_ions <- function() {
    data.frame(
      fraction = integer(0),
      id_ion = integer(0),
      intensity_ion = numeric(0),
      stringsAsFactors = FALSE
    )
  }

  area_cols <- grepv(":area", names(raw_ions), fixed = TRUE)
  if (length(area_cols) == 0L || nrow(raw_ions) == 0L) {
    return(empty_ions())
  }
  if (!"id" %in% names(raw_ions)) {
    stop("Column 'id' not found in ion table.", call. = FALSE)
  }

  keep_cols <- unique(c(
    intersect(c("id", "rt", "mz"), names(raw_ions)),
    area_cols
  ))
  sub_raw <- raw_ions[, keep_cols, drop = FALSE]
  sub_ions <- if (anyDuplicated(sub_raw$id) > 0L) {
    unique(sub_raw)
  } else {
    sub_raw
  }

  frac_nums <- extract_fraction_number(area_cols)
  bad_m <- is.na(frac_nums)
  if (any(bad_m)) {
    stop(
      "Cannot read a fraction number from area column(s): ",
      paste(area_cols[bad_m], collapse = ", "),
      ". Expected '_M_<n>' in the sample file name.",
      call. = FALSE
    )
  }
  dup_fracs <- unique(frac_nums[duplicated(frac_nums)])
  if (length(dup_fracs) > 0L) {
    stop(
      "Duplicate fraction number(s) found in area columns: ",
      paste(sort(dup_fracs), collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  # MZmine does not write area columns in fraction order; `min_width` runs
  # must be counted over adjacent fractions.
  frac_ord <- order(frac_nums)
  area_cols <- area_cols[frac_ord]
  frac_nums <- frac_nums[frac_ord]

  n_ions <- nrow(sub_ions)
  n_fracs <- length(area_cols)
  val_mat <- as.matrix(sub_ions[, area_cols, drop = FALSE])
  storage.mode(val_mat) <- "double"

  valid_mat <- is.finite(val_mat) & (val_mat > 0) & (val_mat >= min_area_ion)
  fwd <- matrix(0L, nrow = n_ions, ncol = n_fracs)
  bwd <- matrix(0L, nrow = n_ions, ncol = n_fracs)
  if (n_ions > 0L && n_fracs > 0L) {
    fwd[, 1L] <- as.integer(valid_mat[, 1L])
    bwd[, n_fracs] <- as.integer(valid_mat[, n_fracs])
    if (n_fracs > 1L) {
      for (j in 2L:n_fracs) {
        adj <- frac_nums[j] == frac_nums[j - 1L] + 1L
        fwd[, j] <- as.integer(valid_mat[, j]) *
          (if (adj) fwd[, j - 1L] + 1L else 1L)
      }
      for (j in seq.int(n_fracs - 1L, 1L, by = -1L)) {
        adj <- frac_nums[j + 1L] == frac_nums[j] + 1L
        bwd[, j] <- as.integer(valid_mat[, j]) *
          (if (adj) bwd[, j + 1L] + 1L else 1L)
      }
    }
  }
  run_counts <- fwd + bwd - 1L
  keep_mask <- valid_mat & (run_counts >= min_width)

  which_idx <- which(keep_mask, arr.ind = TRUE)
  if (nrow(which_idx) == 0L) {
    return(empty_ions())
  }

  out <- data.frame(
    fraction = frac_nums[which_idx[, 2L]],
    id_ion = sub_ions$id[which_idx[, 1L]],
    intensity_ion = val_mat[keep_mask],
    stringsAsFactors = FALSE
  )
  out <- unique(out)
  out[order(out$fraction), , drop = FALSE]
}

#' Aggregate panel-consistent sensory taste ratings as juror means
#'
#' Imputes zero or non-finite ratings to `imputation_factor` times the smallest
#' positive rating, then sums ratings and counts distinct jurors per
#' `(fraction, taste)` using `rowsum()` and `tabulate()`. Because panel size
#' varies across fractions, intensities are always averaged over jurors rather
#' than summed:
#' \deqn{\bar{y}_{ft} = \frac{1}{N_f} \sum_{j=1}^{N_f} y_{fjt}}{
#'       y_bar[f,t] = (1 / N_f) * sum_j y[f,j,t]}
#' when `complete_grid = TRUE`, or over the jurors who named descriptor `t`
#' when `complete_grid = FALSE`.
#'
#' @param input_tastes Optional path or `data.frame` of sensory profiles.
#' @param min_jury Minimum number of distinct jurors required for a descriptor.
#' @param imputation_factor Multiplier applied to the smallest positive rating.
#' @param complete_grid Logical; impute unnamed descriptors for all tasters of
#'   a fraction when `TRUE`.
#' @param normalize_panelists Logical; apply RMS juror scaling before averaging.
#'
#' @return Long `data.frame` with columns `fraction`, `id_taste`, and
#'   `intensity_taste`.
#' @noRd
prepare_taste_intensities_df <- function(
  input_tastes,
  min_jury,
  imputation_factor,
  complete_grid = FALSE,
  normalize_panelists = FALSE
) {
  raw_tastes <- load_dataset_or_file(input_tastes, "profiles")
  prof <- load_consistent_profiles(
    raw_tastes,
    min_jury = min_jury,
    normalize_panelists = normalize_panelists
  )
  if (nrow(prof) == 0L) {
    return(data.frame(
      fraction = integer(0),
      id_taste = character(0),
      intensity_taste = numeric(0),
      stringsAsFactors = FALSE
    ))
  }

  val <- as_num(prof$value)
  val[!is.finite(val) | val <= 0] <- NA_real_
  pos_vals <- val[!is.na(val)]
  if (length(pos_vals) == 0L) {
    warning(
      "All taste ratings are zero or non-finite; imputation baseline set to 0.",
      call. = FALSE
    )
    baseline_v <- 0
  } else {
    baseline_v <- imputation_factor * min(pos_vals)
  }
  val[is.na(val)] <- baseline_v
  prof$value <- val

  frac_lbl <- strip_fraction_prefix(prof$fraction)
  if (!all(is_numeric_string(frac_lbl))) {
    stop(
      "prepare_taste_intensities_df(): non-numeric fraction label(s) found.",
      call. = FALSE
    )
  }
  frac_taste_key <- paste(prof$fraction, prof$taste, sep = "\r")
  u_ft_idx <- which(!duplicated(frac_taste_key))
  u_ft_key <- frac_taste_key[u_ft_idx]
  ft_id <- match(frac_taste_key, u_ft_key)
  sum_vals <- as.numeric(rowsum(prof$value, ft_id, reorder = TRUE)[, 1L])
  # Count distinct jurors per (fraction, taste) in a single vectorized pass.
  ft_jury_dedup <- !duplicated(paste(ft_id, prof$jury, sep = "\r"))
  n_raters_vals <- as.numeric(tabulate(
    ft_id[ft_jury_dedup],
    nbins = length(u_ft_key)
  ))
  out <- unique(data.frame(
    fraction = as.integer(frac_lbl[u_ft_idx]),
    id_taste = as.character(prof$taste[u_ft_idx]),
    intensity_taste = sum_vals,
    n_raters = n_raters_vals,
    stringsAsFactors = FALSE
  ))

  # Panels differ in size between fractions, so ratings are averaged, not
  # summed, over jurors.
  if (complete_grid) {
    # A juror who tasted a fraction but did not name a descriptor rated it 0,
    # imputed to baseline_v like any other zero rating.
    n_tasters <- count_tasters(raw_tastes)
    jf_lbl <- strip_fraction_prefix(names(n_tasters))
    if (!all(is_numeric_string(jf_lbl))) {
      stop(
        "prepare_taste_intensities_df(): non-numeric fraction label(s) found.",
        call. = FALSE
      )
    }
    names(n_tasters) <- as.integer(jf_lbl)
    grid_df <- expand.grid(
      fraction = sort(as.integer(names(n_tasters))),
      id_taste = unique(out$id_taste),
      KEEP.OUT.ATTRS = FALSE,
      stringsAsFactors = FALSE
    )
    out <- merge(
      grid_df,
      out,
      by = c("fraction", "id_taste"),
      all.x = TRUE,
      sort = FALSE
    )
    out$intensity_taste[is.na(out$intensity_taste)] <- 0
    out$n_raters[is.na(out$n_raters)] <- 0
    n_f <- as.numeric(n_tasters[as.character(out$fraction)])
    out$intensity_taste <- (out$intensity_taste +
      pmax(0, n_f - out$n_raters) * baseline_v) /
      n_f
  } else {
    out$intensity_taste <- out$intensity_taste / out$n_raters
  }
  out$n_raters <- NULL

  out <- out[order(out$fraction), , drop = FALSE]
  rownames(out) <- NULL
  out
}
