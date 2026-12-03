empty_correlations_df <- function() {
  data.frame(
    id_ion = integer(0),
    id_taste = character(0),
    fractions = character(0),
    correlation = numeric(0),
    p_value = numeric(0),
    p_adjusted = numeric(0),
    method = character(0),
    stringsAsFactors = FALSE
  )
}

validate_correlate_args <- function(
  widths,
  min_jury,
  imputation_factor,
  min_area_ion
) {
  if (
    !is.numeric(widths) ||
      length(widths) == 0L ||
      !all(is.finite(widths)) ||
      any(widths < 2) ||
      any(widths != floor(widths))
  ) {
    stop(
      "'widths' must be a non-empty integer vector with values >= 2.",
      call. = FALSE
    )
  }
  if (
    !is.numeric(min_jury) ||
      length(min_jury) != 1L ||
      !is.finite(min_jury) ||
      min_jury < 1
  ) {
    stop("'min_jury' must be a single numeric value >= 1.", call. = FALSE)
  }
  if (
    !is.numeric(imputation_factor) ||
      length(imputation_factor) != 1L ||
      !is.finite(imputation_factor) ||
      imputation_factor < 0
  ) {
    stop(
      "'imputation_factor' must be a single non-negative finite number.",
      call. = FALSE
    )
  }
  if (
    !is.numeric(min_area_ion) ||
      length(min_area_ion) != 1L ||
      !is.finite(min_area_ion)
  ) {
    stop("'min_area_ion' must be a single finite numeric value.", call. = FALSE)
  }
}

build_ion_matrix <- function(df_ion_intensities, fractions, u_ions) {
  ion_mat <- matrix(
    NA_real_,
    nrow = length(fractions),
    ncol = length(u_ions),
    dimnames = list(as.character(fractions), as.character(u_ions))
  )
  if (nrow(df_ion_intensities) > 0L) {
    r_idx <- match(df_ion_intensities$fraction, fractions)
    c_idx <- match(df_ion_intensities$id_ion, u_ions)
    ion_mat[cbind(r_idx, c_idx)] <- df_ion_intensities$intensity_ion
  }
  ion_mat
}

build_fraction_windows <- function(fractions, widths) {
  unlist(
    lapply(widths, function(w) {
      n_win <- length(fractions) - w + 1L
      if (n_win < 1L) {
        list()
      } else {
        lapply(seq_len(n_win), function(i) fractions[i:(i + w - 1L)])
      }
    }),
    recursive = FALSE
  )
}

pkendall_lut <- function(n) {
  max_q <- as.integer(n * (n - 1L) / 2L)
  dp <- 1
  for (k in 2L:n) {
    new_len <- length(dp) + k - 1L
    cs <- c(0, cumsum(dp))
    idx_hi <- pmin(seq_len(new_len), length(dp))
    idx_lo <- pmax(0L, seq_len(new_len) - k)
    dp <- cs[idx_hi + 1L] - cs[idx_lo + 1L]
  }
  cdf <- cumsum(dp) / sum(dp)
  q_vals <- 0L:max_q
  half <- n * (n - 1L) / 4
  p <- ifelse(q_vals > half, 1 - c(0, cdf)[q_vals + 1L], cdf[q_vals + 1L])
  pmin(2 * p, 1)
}

make_kendall_lut_cache <- function() {
  kendall_luts <- new.env(parent = emptyenv())
  function(n) {
    key <- as.character(n)
    if (!exists(key, envir = kendall_luts, inherits = FALSE)) {
      assign(key, pkendall_lut(n), envir = kendall_luts)
    }
    get(key, envir = kendall_luts, inherits = FALSE)
  }
}

tie_stats_vec <- function(v) {
  dup_v <- v[duplicated(v)]
  if (anyNA(dup_v)) {
    dup_v <- dup_v[!is.na(dup_v)]
  }
  nd <- length(dup_v)
  if (nd == 0L) {
    return(c(0, 0, 0, 0))
  }
  if (nd == 1L) {
    return(c(1, 2, 18, 0))
  }
  xt <- tabulate(match(dup_v, dup_v)) + 1
  xt <- xt[xt > 1]
  xt1 <- xt * (xt - 1)
  c(1, sum(xt1), sum(xt1 * (2 * xt + 5)), sum(xt1 * (xt - 2)))
}

kendall_pair_indices <- function(n) {
  if (n < 2L) {
    return(list(i = integer(0), j = integer(0)))
  }
  k <- seq.int(n - 1L, 1L, by = -1L)
  list(
    i = rep.int(seq_len(n - 1L), k),
    j = sequence(k, from = seq.int(2L, n))
  )
}

compute_window_info <- function(
  ion_mat,
  u_ions,
  f_rows,
  need_shapiro,
  win_cache
) {
  r_d <- rle(diff(f_rows))
  key <- paste(
    f_rows[1L],
    paste0(r_d$values, "x", r_d$lengths, collapse = "_"),
    sep = ":"
  )
  if (!exists(key, envir = win_cache, inherits = FALSE)) {
    sub_mat <- ion_mat[f_rows, , drop = FALSE]
    complete_mask <- colSums(!is.finite(sub_mat)) == 0L
    if (!any(complete_mask)) {
      info <- list(empty = TRUE)
    } else {
      comp_ions <- as.integer(u_ions[complete_mask])
      comp_mat <- sub_mat[, complete_mask, drop = FALSE]
      n <- nrow(comp_mat)
      n_c <- ncol(comp_mat)
      x_const <- colSums(comp_mat != rep(comp_mat[1L, ], each = n)) == 0L
      t_mat <- matrix(0, nrow = 4L, ncol = n_c)
      if (n >= 2L && n <= 25L) {
        pairs <- kendall_pair_indices(n)
        t1_v <- colSums(
          comp_mat[pairs$i, , drop = FALSE] == comp_mat[pairs$j, , drop = FALSE]
        )
        eq1 <- which(t1_v == 1)
        if (length(eq1) > 0L) {
          t_mat[, eq1] <- c(1, 2, 18, 0)
        }
        gt1 <- which(t1_v > 1)
        for (j in gt1) {
          t_mat[, j] <- tie_stats_vec(comp_mat[, j])
        }
      } else {
        for (j in seq_len(n_c)) {
          col_v <- comp_mat[, j]
          if (anyDuplicated(col_v) > 0L) {
            t_mat[, j] <- tie_stats_vec(col_v)
          }
        }
      }
      info <- list(
        empty = FALSE,
        n = n,
        comp_ions = comp_ions,
        comp_mat = comp_mat,
        x_const = x_const,
        x_ties = t_mat[1L, ] > 0,
        x_s1 = t_mat[2L, ],
        x_s2 = t_mat[3L, ],
        x_s3 = t_mat[4L, ],
        x_norm = NULL
      )
    }
    assign(key, info, envir = win_cache)
  } else {
    info <- get(key, envir = win_cache, inherits = FALSE)
  }

  if (!info$empty && need_shapiro && is.null(info$x_norm)) {
    n <- info$n
    n_c <- ncol(info$comp_mat)
    xn <- rep(FALSE, n_c)
    if (n >= 3L && n <= 5000L) {
      non_c <- which(!info$x_const)
      xn[non_c] <- vapply(
        non_c,
        function(j) stats::shapiro.test(info$comp_mat[, j])$p.value > 0.05,
        logical(1L)
      )
    }
    info$x_norm <- xn
    assign(key, info, envir = win_cache)
  }
  info
}

compute_pearson_block <- function(comp_mat, taste_vec, is_p, n) {
  r_p <- as.numeric(stats::cor(
    comp_mat[, is_p, drop = FALSE],
    taste_vec,
    method = "pearson"
  ))
  df_p <- n - 2L
  t_p <- sqrt(df_p) * r_p / sqrt(pmax(0, 1 - r_p^2))
  p_p <- 2 *
    pmin(stats::pt(t_p, df_p), stats::pt(t_p, df_p, lower.tail = FALSE))
  list(cor = r_p, pval = p_p)
}

compute_kendall_block <- function(
  comp_mat,
  taste_vec,
  info,
  is_k,
  n,
  greiner_kendall,
  get_kendall_lut
) {
  k_idx <- which(is_k)
  y_ts <- tie_stats_vec(taste_vec)
  y_ties <- y_ts[1L] > 0
  has_ties <- info$x_ties[k_idx] | y_ties | (n >= 50L)

  s_all <- NULL
  if (n >= 2L && n <= 25L) {
    k_mat <- comp_mat[, is_k, drop = FALSE]
    pairs <- kendall_pair_indices(n)
    dy <- sign(taste_vec[pairs$i] - taste_vec[pairs$j])
    dx <- sign(
      k_mat[pairs$i, , drop = FALSE] - k_mat[pairs$j, , drop = FALSE]
    )
    s_all <- as.numeric(crossprod(dy, dx))
    t0 <- n * (n - 1) / 2
    t1_all <- info$x_s1[k_idx] / 2
    t2_val <- y_ts[2L] / 2
    denom <- sqrt((t0 - t1_all) * (t0 - t2_val))
    r_k <- ifelse(denom > 0, s_all / denom, NA_real_)
  } else {
    r_k <- as.numeric(stats::cor(
      comp_mat[, is_k, drop = FALSE],
      taste_vec,
      method = "kendall"
    ))
  }
  cor_out <- if (greiner_kendall) sin(pi / 2 * r_k) else r_k
  pval_out <- rep(NA_real_, length(r_k))

  if (!all(has_ties)) {
    ut_sub <- !has_ties
    r_ut <- r_k[ut_sub]
    q_ut <- round((r_ut + 1) * n * (n - 1L) / 4)
    lut <- get_kendall_lut(n)
    pval_out[ut_sub] <- lut[q_ut + 1L]
  }
  if (any(has_ties)) {
    if (n < 50L) {
      warning("cannot compute exact p-value with ties")
    }
    kt_idx <- k_idx[has_ties]
    r_t <- r_k[has_ties]
    t0 <- n * (n - 1) / 2
    t1 <- info$x_s1[kt_idx] / 2
    t2 <- y_ts[2L] / 2
    s_stat <- if (!is.null(s_all)) {
      s_all[has_ties]
    } else {
      r_t * sqrt((t0 - t1) * (t0 - t2))
    }
    v0 <- n * (n - 1) * (2 * n + 5)
    vt <- info$x_s2[kt_idx]
    vu <- y_ts[3L]
    v1 <- info$x_s1[kt_idx] * y_ts[2L]
    v2 <- info$x_s3[kt_idx] * y_ts[4L]
    v2_term <- if (n > 2L) v2 / (9 * n * (n - 1) * (n - 2)) else 0
    var_s <- (v0 - vt - vu) / 18 + v1 / (2 * n * (n - 1)) + v2_term
    p_t <- rep(1, length(var_s))
    pos_var <- is.finite(var_s) & (var_s > 0)
    if (any(pos_var)) {
      z <- s_stat[pos_var] / sqrt(var_s[pos_var])
      p_t[pos_var] <- 2 *
        pmin(stats::pnorm(z), stats::pnorm(z, lower.tail = FALSE))
    }
    pval_out[has_ties] <- p_t
  }
  list(cor = cor_out, pval = pval_out)
}

correlate_window_for_taste <- function(
  fractions_list,
  taste,
  taste_fracs,
  taste_vals,
  fractions,
  ion_mat,
  row_has_any_ion,
  u_ions,
  correlation_method,
  greiner_kendall,
  fdr_scope,
  win_cache,
  get_kendall_lut
) {
  in_win <- taste_fracs %in% fractions_list
  f_rows <- match(taste_fracs[in_win], fractions)
  valid_f <- !is.na(f_rows) &
    is.finite(taste_vals[in_win]) &
    row_has_any_ion[f_rows]
  if (!any(valid_f)) {
    warning(
      "No data found for fractions_list: ",
      paste(fractions_list, collapse = ", ")
    )
    return(NULL)
  }
  f_rows <- f_rows[valid_f]
  taste_vec <- taste_vals[in_win][valid_f]
  n <- length(taste_vec)
  if (n < 2L) {
    sub_mat <- ion_mat[f_rows, , drop = FALSE]
    if (any(colSums(!is.finite(sub_mat)) == 0L)) {
      warning("Not enough finite observations for correlation. Returning NA.")
    }
    return(NULL)
  }

  y_const <- length(unique(taste_vec)) <= 1L
  y_norm <- correlation_method == "auto" &&
    !y_const &&
    n >= 3L &&
    n <= 5000L &&
    stats::shapiro.test(taste_vec)$p.value > 0.05

  info <- compute_window_info(ion_mat, u_ions, f_rows, y_norm, win_cache)
  if (info$empty) {
    return(NULL)
  }

  n_c <- length(info$comp_ions)
  cor_v <- rep(NA_real_, n_c)
  pval_v <- rep(NA_real_, n_c)
  meth_v <- rep("kendall", n_c)

  any_const <- info$x_const | y_const
  if (any(any_const)) {
    warning(
      "All values in x or y are identical. ",
      "Defaulting to Kendall correlation."
    )
  } else if (correlation_method == "auto" && n < 3L) {
    warning(
      "Sample size too small for Shapiro-Wilk test. ",
      "Defaulting to Kendall correlation."
    )
  } else if (correlation_method == "auto" && n > 5000L) {
    warning(
      "Sample size too large for Shapiro-Wilk test. ",
      "Defaulting to Kendall correlation."
    )
  }

  if (y_norm) {
    is_p <- info$x_norm & !any_const
    if (any(is_p)) {
      p_res <- compute_pearson_block(info$comp_mat, taste_vec, is_p, n)
      meth_v[is_p] <- "pearson"
      cor_v[is_p] <- p_res$cor
      pval_v[is_p] <- p_res$pval
    }
  }

  is_k <- (meth_v == "kendall") & !any_const
  if (any(is_k)) {
    k_res <- compute_kendall_block(
      info$comp_mat,
      taste_vec,
      info,
      is_k,
      n,
      greiner_kendall,
      get_kendall_lut
    )
    cor_v[is_k] <- k_res$cor
    pval_v[is_k] <- k_res$pval
    if (greiner_kendall) {
      meth_v[is_k] <- "kendall_greiner"
    }
  }

  data.frame(
    id_ion = info$comp_ions,
    id_taste = taste,
    fractions = paste(fractions_list, collapse = " "),
    correlation = cor_v,
    p_value = pval_v,
    p_adjusted = if (fdr_scope == "window") {
      stats::p.adjust(pval_v, method = "BH")
    } else {
      pval_v
    },
    method = meth_v,
    stringsAsFactors = FALSE
  )
}

correlate_one_taste <- function(
  taste,
  df_taste_intensities,
  fractions_lists,
  fractions,
  ion_mat,
  row_has_any_ion,
  u_ions,
  correlation_method,
  greiner_kendall,
  fdr_scope,
  win_cache,
  get_kendall_lut
) {
  taste_sub <- df_taste_intensities[
    df_taste_intensities$id_taste == taste,
    c("fraction", "intensity_taste"),
    drop = FALSE
  ]
  results_list <- lapply(
    fractions_lists,
    correlate_window_for_taste,
    taste = taste,
    taste_fracs = taste_sub$fraction,
    taste_vals = taste_sub$intensity_taste,
    fractions = fractions,
    ion_mat = ion_mat,
    row_has_any_ion = row_has_any_ion,
    u_ions = u_ions,
    correlation_method = correlation_method,
    greiner_kendall = greiner_kendall,
    fdr_scope = fdr_scope,
    win_cache = win_cache,
    get_kendall_lut = get_kendall_lut
  )
  non_null <- Filter(Negate(is.null), results_list)
  if (length(non_null) == 0L) {
    return(NULL)
  }
  taste_df <- as.data.frame(
    data.table::rbindlist(non_null),
    stringsAsFactors = FALSE
  )
  if (fdr_scope == "taste") {
    taste_df$p_adjusted <- stats::p.adjust(taste_df$p_value, method = "BH")
  }
  taste_df
}
