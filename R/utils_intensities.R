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
  sub_ions <- unique(raw_ions[, keep_cols, drop = FALSE])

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
        fwd[, j] <- ifelse(
          valid_mat[, j],
          if (adj) fwd[, j - 1L] + 1L else 1L,
          0L
        )
      }
      for (j in seq.int(n_fracs - 1L, 1L, by = -1L)) {
        adj <- frac_nums[j + 1L] == frac_nums[j] + 1L
        bwd[, j] <- ifelse(
          valid_mat[, j],
          if (adj) bwd[, j + 1L] + 1L else 1L,
          0L
        )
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

  val <- as.numeric(prof$value)
  val[!is.finite(val) | val <= 0] <- NA_real_
  pos_vals <- val[!is.na(val) & val > 0]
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
  sum_val <- stats::ave(prof$value, frac_taste_key, FUN = sum)
  out <- unique(data.frame(
    fraction = as.integer(frac_lbl),
    id_taste = as.character(prof$taste),
    intensity_taste = as.numeric(sum_val),
    n_raters = as.numeric(stats::ave(
      seq_along(prof$jury),
      frac_taste_key,
      FUN = function(i) length(unique(prof$jury[i]))
    )),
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
      fraction = sort(unique(out$fraction)),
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
