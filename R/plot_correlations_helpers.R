validate_plot_correlations_args <- function(
  widths,
  min_jury,
  imputation_factor,
  min_area_ion,
  mode,
  max_pval,
  min_confidence,
  min_consistency,
  min_corr,
  min_intense_ions_ratio,
  rt_window,
  ylim_vals,
  taste_scales,
  target_class,
  target_taste
) {
  validate_correlate_args(widths, min_jury, imputation_factor, min_area_ion)
  mode <- match.arg(mode, c("pos", "neg"))
  if (!is_scalar_finite(max_pval) || max_pval <= 0 || max_pval > 1) {
    stop("'max_pval' must be a single numeric value in (0, 1].", call. = FALSE)
  }
  if (!is_scalar_finite(min_confidence)) {
    stop(
      "'min_confidence' must be a single finite numeric value.",
      call. = FALSE
    )
  }
  if (!is_scalar_finite(min_consistency)) {
    stop(
      "'min_consistency' must be a single finite numeric value.",
      call. = FALSE
    )
  }
  if (!is_scalar_finite(min_corr) || min_corr < -1 || min_corr > 1) {
    stop(
      "'min_corr' must be a single numeric value in [-1, 1].",
      call. = FALSE
    )
  }
  if (
    !is_scalar_finite(min_intense_ions_ratio) ||
      min_intense_ions_ratio < 0 ||
      min_intense_ions_ratio > 1
  ) {
    stop(
      "'min_intense_ions_ratio' must be a single numeric value in [0, 1].",
      call. = FALSE
    )
  }
  if (!is_scalar_finite(rt_window) || rt_window < 0) {
    stop(
      "'rt_window' must be a single non-negative finite number.",
      call. = FALSE
    )
  }
  if (!is.null(ylim_vals) && !is_finite_range2(ylim_vals)) {
    stop(
      "'ylim_vals' must be NULL or a finite length-2 vector with min <= max.",
      call. = FALSE
    )
  }
  if (
    !is.null(taste_scales) &&
      length(taste_scales) > 0L &&
      (!is.numeric(taste_scales) ||
        is.null(names(taste_scales)) ||
        !all(nzchar(names(taste_scales))) ||
        !all(is.finite(taste_scales)) ||
        any(taste_scales <= 0))
  ) {
    stop(
      "'taste_scales' must be NULL or a named numeric vector of positive finite values.",
      call. = FALSE
    )
  }
  if (!is_scalar_string(target_class)) {
    stop("'target_class' must be a single non-empty string.", call. = FALSE)
  }
  if (!is_scalar_string(target_taste)) {
    stop("'target_taste' must be a single non-empty string.", call. = FALSE)
  }
  mode
}

prepare_correlations_plot_data <- function(
  input_correlations,
  input_ions,
  input_tastes,
  annotation_path_fractions,
  imputation_factor,
  max_pval,
  min_area_ion,
  min_confidence,
  min_corr,
  min_intense_ions_ratio,
  min_jury,
  mode,
  widths,
  rt_window,
  greiner_kendall,
  complete_grid,
  normalize_panelists = FALSE
) {
  min_width <- min(widths)
  correlations <- apply_greiner_idempotent(
    data.table::fread(input_correlations, data.table = FALSE),
    greiner_kendall = greiner_kendall
  )
  if (nrow(correlations) == 0L) {
    stop("Input correlation table is empty.", call. = FALSE)
  }

  df_ion_intensities <- prepare_ion_intensities_df(
    input_ions = input_ions,
    min_width = min_width,
    min_area_ion = min_area_ion
  )
  if (nrow(df_ion_intensities) == 0L) {
    stop(
      "No ion features passed the min_width and min_area_ion filters.",
      call. = FALSE
    )
  }

  conf_cand <- load_confident_candidates(
    annotation_path_fractions,
    mode = mode,
    min_confidence = min_confidence,
    as_df = TRUE
  )
  candidates_confident_fractions <- deduplicate_confident_candidates(
    conf_cand,
    df_ion_intensities,
    rt_window = rt_window
  )

  df_taste_intensities <- prepare_taste_intensities_df(
    input_tastes = input_tastes,
    min_jury = min_jury,
    imputation_factor = imputation_factor,
    complete_grid = complete_grid,
    normalize_panelists = normalize_panelists
  )
  if (nrow(df_taste_intensities) == 0L) {
    stop(
      "No consistent sensory taste profiles remain after filtering.",
      call. = FALSE
    )
  }

  overlap <- build_window_overlap_filter(
    df_ion_intensities,
    u_wins = unique(as.character(correlations$fractions)),
    min_width = min_width,
    min_intense_ions_ratio = min_intense_ions_ratio
  )

  corr_sig <- correlations[
    !is.na(correlations$p_adjusted) &
      !is.na(correlations$correlation) &
      correlations$p_adjusted < max_pval &
      correlations$id_ion %in% overlap$ion_ids_int,
    ,
    drop = FALSE
  ]
  correlations_significant <- overlap$filter(corr_sig)
  indices_significant_pos <- select_top_positive_correlations(
    correlations_significant,
    candidates_confident_fractions,
    min_corr = min_corr,
    min_confidence = min_confidence
  )

  df_merged_pos <- merge(
    indices_significant_pos,
    df_taste_intensities,
    by = c("fraction", "id_taste")
  )
  df_merged_pos <- merge(
    df_merged_pos,
    df_ion_intensities,
    by = c("fraction", "id_ion")
  )

  list(
    correlations = correlations,
    df_ion_intensities = df_ion_intensities,
    df_taste_intensities = df_taste_intensities,
    candidates_confident_fractions = candidates_confident_fractions,
    overlap = overlap,
    df_merged_pos = df_merged_pos
  )
}

apply_greiner_idempotent <- function(correlations, greiner_kendall) {
  if (greiner_kendall && "method" %in% names(correlations)) {
    is_k <- !is.na(correlations$method) & correlations$method == "kendall"
    correlations$correlation[is_k] <- sin(
      pi / 2 * correlations$correlation[is_k]
    )
    correlations$method[is_k] <- "kendall_greiner"
  }
  correlations
}

keep_max_by_inchikey <- function(df, value_col, group_extra) {
  ik_chr <- as.character(df$inchikey_2D)
  has_ik <- !is.na(ik_chr) & nzchar(ik_chr)
  ik_key <- ifelse(
    has_ik,
    paste(ik_chr, group_extra, sep = "\r"),
    paste0("__NO_IK__\r", seq_len(nrow(df)))
  )
  vals <- df[[value_col]]
  max_vals <- stats::ave(
    vals,
    ik_key,
    FUN = function(x) if (all(is.na(x))) NA_real_ else max(x, na.rm = TRUE)
  )
  df[!is.na(vals) & vals == max_vals, , drop = FALSE]
}

assign_rt_clusters <- function(ik, rt, rt_window) {
  n <- length(ik)
  if (n == 0L || !is.finite(rt_window) || rt_window <= 0) {
    return(rep(0L, n))
  }
  clusters <- integer(n)
  has_ik <- !is.na(ik) & nzchar(ik)
  if (!any(has_ik)) {
    return(clusters)
  }
  idx_by_ik <- split(which(has_ik), ik[has_ik])
  for (idxs in idx_by_ik) {
    rts <- rt[idxs]
    na_rt <- !is.finite(rts)
    fin_idxs <- idxs[!na_rt]
    if (length(fin_idxs) > 0L) {
      ord <- fin_idxs[order(rt[fin_idxs])]
      cur <- 1L
      start_rt <- rt[ord[[1L]]]
      clusters[ord[[1L]]] <- cur
      if (length(ord) > 1L) {
        for (k in 2L:length(ord)) {
          r_k <- rt[ord[[k]]]
          if (r_k - start_rt > rt_window) {
            cur <- cur + 1L
            start_rt <- r_k
          }
          clusters[ord[[k]]] <- cur
        }
      }
    }
    if (any(na_rt)) {
      clusters[idxs[na_rt]] <- 0L
    }
  }
  clusters
}

#' Deduplicate confident candidate annotations within InChIKey 2D RT clusters
#'
#' Aggregates total ion intensity per feature using `rowsum()`, assigns
#' retention-time cluster bins per 2D InChIKey, and retains the most intense
#' representative feature within each cluster.
#'
#' @param conf_cand Confident candidate annotation table.
#' @param df_ion_intensities Long ion intensity table from
#'   `prepare_ion_intensities_df()`.
#' @param rt_window Retention time clustering width (minutes).
#'
#' @return Filtered candidate `data.frame`.
#' @noRd
deduplicate_confident_candidates <- function(
  conf_cand,
  df_ion_intensities,
  rt_window
) {
  ok <- !is.na(df_ion_intensities$id_ion) &
    !is.na(df_ion_intensities$intensity_ion)
  if (any(ok)) {
    ion_ids_ok <- df_ion_intensities$id_ion[ok]
    u_ion <- ion_ids_ok[!duplicated(ion_ids_ok)]
    ion_rs <- rowsum(
      df_ion_intensities$intensity_ion[ok],
      match(ion_ids_ok, u_ion),
      reorder = FALSE
    )
    ion_sums <- data.frame(
      feature_id = u_ion,
      intensity_ion = as.numeric(ion_rs[, 1L]),
      stringsAsFactors = FALSE
    )
  } else {
    ion_sums <- data.frame(
      feature_id = df_ion_intensities$id_ion[0L],
      intensity_ion = numeric(0),
      stringsAsFactors = FALSE
    )
  }

  candidates <- merge(conf_cand, ion_sums, by = "feature_id", all.x = TRUE)
  rt_col <- if ("rt" %in% names(candidates)) {
    as_num(candidates$rt)
  } else if ("feature_rt" %in% names(candidates)) {
    as_num(candidates$feature_rt)
  } else {
    warning(
      "No 'rt' or 'feature_rt' column; isomers sharing an InChIKey 2D ",
      "are collapsed regardless of retention time.",
      call. = FALSE
    )
    rep(0, nrow(candidates))
  }
  candidates$rt_bin <- assign_rt_clusters(
    as.character(candidates$inchikey_2D),
    rt_col,
    rt_window
  )
  keep_max_by_inchikey(
    candidates,
    "intensity_ion",
    group_extra = candidates$rt_bin
  )
}

#' Build a sparse binary overlap filter between ions and fraction windows
#'
#' Uses a single global `order(id_ion, -intensity_ion)` and run-length group
#' ranking to extract each ion's top `min_width` most intense fractions, then
#' computes ion-by-window overlap counts via matrix multiplication.
#'
#' @param df_ion_intensities Long ion intensity table.
#' @param u_wins Character vector of unique space-delimited window keys.
#' @param min_width Minimum window width used for top-fraction selection.
#' @param min_intense_ions_ratio Minimum overlap ratio in `[0, 1]`.
#'
#' @return List with `ion_ids_int` and closure `filter(df)`.
#' @noRd
build_window_overlap_filter <- function(
  df_ion_intensities,
  u_wins,
  min_width,
  min_intense_ions_ratio
) {
  min_min_width <- min_width * min_intense_ions_ratio
  ord_all <- order(
    df_ion_intensities$id_ion,
    -df_ion_intensities$intensity_ion
  )
  id_ord <- df_ion_intensities$id_ion[ord_all]
  frac_ord <- as.character(df_ion_intensities$fraction[ord_all])
  r_id <- rle(id_ord)
  keep_top <- sequence(r_id$lengths) <= min_width

  ion_ids_int <- as.integer(r_id$values)
  ion_group_idx <- rep.int(seq_along(r_id$values), r_id$lengths)[keep_top]
  ion_tokens <- frac_ord[keep_top]

  win_splits <- strsplit(u_wins, " ", fixed = TRUE)
  win_tokens <- unlist(win_splits, use.names = FALSE)
  all_frac_tokens <- unique(c(ion_tokens, win_tokens))

  m_ion <- matrix(
    0,
    nrow = length(ion_ids_int),
    ncol = length(all_frac_tokens)
  )
  if (length(ion_tokens) > 0L) {
    m_ion[cbind(ion_group_idx, match(ion_tokens, all_frac_tokens))] <- 1
  }
  m_win <- matrix(0, nrow = length(all_frac_tokens), ncol = length(u_wins))
  if (length(win_tokens) > 0L) {
    m_win[
      cbind(
        match(win_tokens, all_frac_tokens),
        rep.int(seq_along(win_splits), lengths(win_splits))
      )
    ] <- 1
  }
  overlap_mat <- (m_ion %*% m_win) >= min_min_width

  filter_fn <- function(df) {
    frac_str <- as.character(df$fractions)
    ion_idx <- match(df$id_ion, ion_ids_int)
    win_idx <- match(frac_str, u_wins)
    keep <- !is.na(ion_idx) &
      !is.na(win_idx) &
      overlap_mat[cbind(ion_idx, win_idx)]
    df[keep, , drop = FALSE]
  }
  list(ion_ids_int = ion_ids_int, filter = filter_fn)
}

#' Select the top positive ion-taste correlation window per descriptor
#'
#' Ranks candidate pairs by the composite Fisher-transformed correlation and
#' TIMA confidence score
#' \deqn{S = \operatorname{sign}(r) \tanh\!\left(\frac{z_F}{3}\right)
#'       s_{\mathrm{TIMA}}}{
#'       S = sign(r) * tanh(z_F / 3) * s_TIMA}
#' where \eqn{z_F = \operatorname{atanh}(|r|)\sqrt{\max(1, n_{\mathrm{win}}-3)}}{
#' z_F = atanh(|r|) * sqrt(max(1, n_win - 3))}. Computes window lengths once
#' on unique window keys.
#'
#' @param corr_sig Filtered significant correlation rows.
#' @param candidates Deduplicated confident candidate annotations.
#' @param min_corr Minimum correlation threshold.
#' @param min_confidence Minimum TIMA score threshold for full weight.
#'
#' @return Long `data.frame` of `(id_ion, id_taste, fraction)` pairs.
#' @noRd
select_top_positive_correlations <- function(
  corr_sig,
  candidates,
  min_corr,
  min_confidence
) {
  pos_sub <- corr_sig[
    !is.na(corr_sig$correlation) & corr_sig$correlation > min_corr,
    ,
    drop = FALSE
  ]
  if (nrow(pos_sub) == 0L) {
    stop(
      "No screened positive correlations passed the filtering thresholds.",
      call. = FALSE
    )
  }
  pos_sub <- merge(
    pos_sub,
    candidates,
    by.x = "id_ion",
    by.y = "feature_id",
    all.x = TRUE
  )
  fr_chr <- as.character(pos_sub$fractions)
  u_fr <- unique(fr_chr)
  u_n_win <- lengths(strsplit(u_fr, " ", fixed = TRUE))
  n_win <- u_n_win[match(fr_chr, u_fr)]
  pos_sub$.n_win <- n_win
  r_clamped <- pmin(pmax(pos_sub$correlation, -0.9999), 0.9999)
  fisher_z <- atanh(abs(r_clamped)) * sqrt(pmax(1, n_win - 3))
  s_tima <- as_num(pos_sub$score_final)
  s_tima_conf <- ifelse(
    !is.na(s_tima) & s_tima >= min_confidence,
    s_tima,
    0.1 * s_tima
  )
  pos_sub$score_mixed <- sign(pos_sub$correlation) *
    tanh(fisher_z / 3) *
    s_tima_conf
  pos_sub <- unique(
    pos_sub[order(pos_sub$score_mixed, decreasing = TRUE), , drop = FALSE]
  )

  has_any_score <- !all(is.na(pos_sub$score_mixed))
  pos_splits <- split(pos_sub, pos_sub$id_taste)
  pos_filtered_list <- lapply(pos_splits, function(s) {
    if (has_any_score) {
      if (all(is.na(s$score_mixed))) {
        return(s[0L, , drop = FALSE])
      }
      s <- s[
        !is.na(s$score_mixed) &
          s$score_mixed == max(s$score_mixed, na.rm = TRUE),
        ,
        drop = FALSE
      ]
    }
    if (!all(is.na(s$p_adjusted))) {
      s <- s[
        !is.na(s$p_adjusted) & s$p_adjusted == min(s$p_adjusted, na.rm = TRUE),
        ,
        drop = FALSE
      ]
    }
    s <- s[s$.n_win == max(s$.n_win, na.rm = TRUE), , drop = FALSE]
    if (nrow(s) > 1L) {
      s <- s[
        order(s$id_ion, as.character(s$fractions))[1L],
        ,
        drop = FALSE
      ]
    }
    s
  })
  top_pos <- do.call(rbind, pos_filtered_list)
  if (is.null(top_pos) || nrow(top_pos) == 0L) {
    stop(
      "No screened positive correlations passed the filtering thresholds.",
      call. = FALSE
    )
  }
  top_pos$.n_win <- NULL

  pos_pairs <- unique(
    top_pos[, c("id_ion", "id_taste", "fractions"), drop = FALSE]
  )
  pos_frac_tokens <- strsplit(
    as.character(pos_pairs$fractions),
    " ",
    fixed = TRUE
  )
  data.frame(
    id_ion = rep(as.integer(pos_pairs$id_ion), lengths(pos_frac_tokens)),
    id_taste = rep(as.character(pos_pairs$id_taste), lengths(pos_frac_tokens)),
    fraction = as.integer(unlist(pos_frac_tokens, use.names = FALSE)),
    stringsAsFactors = FALSE
  )
}

#' Select one ion-signal-maximizing window per annotated target-class ion
#'
#' Chooses each ion's window strictly from ion signal intensity (independent of
#' the displayed taste outcome) using a single flattened `match()` against
#' `ion_key` followed by `rowsum()` in exact left-to-right token order.
#'
#' @param correlations Full correlation table.
#' @param candidates Deduplicated confident candidate annotations.
#' @param ion_ids_int Integer vector of eligible ion IDs.
#' @param filter_overlap Window overlap filter closure.
#' @param min_consistency Minimum taxonomic consistency score.
#' @param df_ion_intensities Long ion intensity table.
#' @param target_class Target chemical class substring (default `"iridoid"`).
#' @param target_taste Target taste descriptor (default `"BITTER"`).
#'
#' @return Long `data.frame` with one window expanded per selected ion.
#' @noRd
select_bitter_iridoid_correlations <- function(
  correlations,
  candidates,
  ion_ids_int,
  filter_overlap,
  min_consistency,
  df_ion_intensities,
  target_class = "iridoid",
  target_taste = "BITTER"
) {
  iridoid_mask <- grepl(
    target_class,
    candidates$best_candidate_3,
    ignore.case = TRUE
  ) &
    grepl(target_class, candidates$consensus_3, ignore.case = TRUE) &
    !is.na(candidates$consistency_3) &
    (candidates$consistency_3 >= min_consistency)

  iridoids <- candidates[iridoid_mask, , drop = FALSE]
  iridoids <- iridoids[!duplicated(iridoids$feature_id), , drop = FALSE]
  names(iridoids)[names(iridoids) == "feature_id"] <- "id_ion"

  if (nrow(iridoids) == 0L) {
    stop(
      "No confident ",
      target_class,
      " annotations among fraction features.",
      call. = FALSE
    )
  }

  bitter_corr <- correlations[
    !is.na(correlations$correlation) &
      correlations$id_taste == target_taste &
      correlations$id_ion %in% iridoids$id_ion &
      correlations$id_ion %in% ion_ids_int,
    ,
    drop = FALSE
  ]
  bitter_irid <- merge(bitter_corr, iridoids, by = "id_ion")
  if (nrow(bitter_irid) == 0L) {
    stop(
      "No ",
      target_taste,
      " correlations found for ",
      target_class,
      " features.",
      call. = FALSE
    )
  }

  bitter_irid <- filter_overlap(bitter_irid)
  if (nrow(bitter_irid) == 0L) {
    stop(
      "No ",
      target_taste,
      " correlations found for ",
      target_class,
      " features after window overlap filtering.",
      call. = FALSE
    )
  }

  # One window per ion, chosen without looking at the taste: the one holding
  # the largest share of the ion's signal. Flatten tokens once to build a single
  # hash lookup instead of rebuilding the match table per row.
  win_tokens <- strsplit(as.character(bitter_irid$fractions), " ", fixed = TRUE)
  ion_key <- paste(df_ion_intensities$id_ion, df_ion_intensities$fraction)
  row_rep <- rep.int(seq_along(win_tokens), lengths(win_tokens))
  flat_tokens <- unlist(win_tokens, use.names = FALSE)
  win_signal <- numeric(length(win_tokens))
  if (length(row_rep) > 0L) {
    matched_idx <- match(
      paste(bitter_irid$id_ion[row_rep], flat_tokens),
      ion_key
    )
    matched_sig <- df_ion_intensities$intensity_ion[matched_idx]
    matched_sig[is.na(matched_sig)] <- 0
    row_sum <- rowsum(matched_sig, row_rep, reorder = FALSE)
    win_signal[as.integer(rownames(row_sum))] <- row_sum[, 1L]
  }
  bitter_irid <- bitter_irid[
    order(bitter_irid$id_ion, -win_signal, as.character(bitter_irid$fractions)),
    ,
    drop = FALSE
  ]
  bitter_irid <- bitter_irid[!duplicated(bitter_irid$id_ion), , drop = FALSE]

  irid_distinct <- unique(
    bitter_irid[,
      c(
        "id_ion",
        "id_taste",
        "fractions",
        "correlation",
        "p_adjusted",
        "smiles_2D"
      ),
      drop = FALSE
    ]
  )
  irid_tokens <- strsplit(
    as.character(irid_distinct$fractions),
    " ",
    fixed = TRUE
  )
  rep_idx <- rep(seq_len(nrow(irid_distinct)), lengths(irid_tokens))
  indices_iridoids <- irid_distinct[rep_idx, , drop = FALSE]
  indices_iridoids$id_ion <- as.integer(indices_iridoids$id_ion)
  indices_iridoids$fraction <- as.integer(unlist(
    irid_tokens,
    use.names = FALSE
  ))
  indices_iridoids$fractions <- NULL
  indices_iridoids
}

build_correlation_profile_data <- function(
  df_merged_pos,
  df_taste_intensities,
  df_ion_intensities
) {
  prof_corr_taste <- unique(data.frame(
    fraction = as.numeric(df_merged_pos$fraction),
    name = "intensity_taste",
    median = as.numeric(df_merged_pos$intensity_taste),
    taste = as.character(df_merged_pos$id_taste),
    color = as.character(df_merged_pos$id_ion),
    stringsAsFactors = FALSE
  ))
  prof_corr_ion <- unique(data.frame(
    fraction = as.numeric(df_merged_pos$fraction),
    name = "intensity_ion",
    median = as.numeric(df_merged_pos$intensity_ion),
    taste = as.character(df_merged_pos$id_taste),
    color = as.character(df_merged_pos$id_ion),
    stringsAsFactors = FALSE
  ))
  profiles_correlation <- rbind(prof_corr_taste, prof_corr_ion)

  all_taste_rows <- unique(data.frame(
    fraction = as.numeric(df_taste_intensities$fraction),
    median = as.numeric(df_taste_intensities$intensity_taste),
    taste = as.character(df_taste_intensities$id_taste),
    stringsAsFactors = FALSE
  ))
  taste_match_key <- paste(
    all_taste_rows$fraction,
    all_taste_rows$median,
    all_taste_rows$taste,
    sep = "\r"
  )
  corr_match_key <- paste(
    prof_corr_taste$fraction,
    prof_corr_taste$median,
    prof_corr_taste$taste,
    sep = "\r"
  )
  profile_anti_taste <- all_taste_rows[
    !taste_match_key %in% corr_match_key,
    ,
    drop = FALSE
  ]
  n_anti_taste <- nrow(profile_anti_taste)
  profile_anti_taste$taste <- rep("OTHER", n_anti_taste)
  profile_anti_taste$color <- rep("gray", n_anti_taste)
  profile_anti_taste$name <- rep("intensity_taste", n_anti_taste)

  u_ion_fracs <- unique(as.numeric(df_ion_intensities$fraction))
  zero_ion_match <- paste(u_ion_fracs, 0, sep = "\r")
  corr_frac_med <- paste(
    profiles_correlation$fraction,
    profiles_correlation$median,
    sep = "\r"
  )
  anti_ion_fracs <- u_ion_fracs[!zero_ion_match %in% corr_frac_med]
  n_anti_ion <- length(anti_ion_fracs)
  profile_anti_ion <- data.frame(
    fraction = anti_ion_fracs,
    name = rep("intensity_ion", n_anti_ion),
    median = rep(0, n_anti_ion),
    taste = rep("OTHER", n_anti_ion),
    color = rep("gray", n_anti_ion),
    stringsAsFactors = FALSE
  )

  profile_full <- rbind(
    profile_anti_taste[, names(profiles_correlation), drop = FALSE],
    profile_anti_ion[, names(profiles_correlation), drop = FALSE],
    profiles_correlation
  )
  profile_full$sum <- stats::ave(
    profile_full$median,
    profile_full$taste,
    FUN = sum
  )
  profile_full$sum[profile_full$taste == "OTHER"] <- Inf
  profile_full$fraction <- order_numeric_labels(profile_full$fraction)
  profile_full$taste <- fct_reorder_base(
    profile_full$taste,
    profile_full$sum,
    desc = TRUE
  )
  profile_full
}

build_correlation_scatter_panel <- function(
  df,
  mapping,
  facet_var,
  facet_scales,
  ncol,
  ylab_txt,
  color_scales,
  theme_extra,
  ylim_vals = NULL
) {
  p <- df |>
    ggplot2::ggplot(mapping = mapping) +
    ggplot2::facet_wrap(facet_var, scales = facet_scales, ncol = ncol) +
    ggplot2::geom_point(size = 2) +
    ggplot2::geom_smooth(linewidth = 0.5, method = "lm", formula = y ~ x) +
    ggrepel::geom_text_repel(
      mapping = ggplot2::aes(label = as.character(fraction)),
      size = 5,
      seed = 1L
    ) +
    ggplot2::xlab("Ion intensity") +
    ggplot2::ylab(ylab_txt) +
    ggplot2::scale_x_continuous(labels = label_si_number) +
    color_scales +
    ggplot2::theme_minimal() +
    theme_extra
  if (!is.null(ylim_vals)) {
    p <- p + ggplot2::coord_cartesian(ylim = ylim_vals)
  }
  p
}

build_correlation_profile_bar <- function(df, xlab_txt, ylab_txt) {
  df |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(
        x = fraction,
        y = median,
        fill = taste,
        color = taste
      )
    ) +
    ggplot2::geom_col() +
    ggplot2::scale_fill_manual(values = taste_palette) +
    ggplot2::scale_color_manual(values = taste_palette) +
    ggplot2::labs(fill = "Taste", color = "Taste") +
    ggplot2::theme_bw() +
    ggplot2::xlab(xlab_txt) +
    ggplot2::ylab(ylab_txt) +
    theme_sapid_bar()
}
