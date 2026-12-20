#' Plot screened ion-taste correlations and iridoid profiles
#'
#' Screen rolling-window ion-taste correlations by BH-adjusted p-value,
#' correlation coefficient, and TIMA annotation confidence, and export three
#' publication figures: (1) top positive ion-taste linear regressions per taste,
#' (2) bitter iridoid regressions colored by correlation strength, and (3)
#' stacked sensory and ion intensity profiles across fractions.
#'
#' @details
#' Within each taste, the plotted ion is the one maximizing
#' \deqn{s = \operatorname{sign}(r)\tanh\left(\frac{z}{3}\right) S,\quad
#'   z = \operatorname{atanh}(|r|)\sqrt{\max(1, n - 3)},}
#' where \eqn{r} is the window correlation (after the optional Greiner
#' transform), \eqn{n} the window width, and \eqn{S} the TIMA `score_final`
#' (multiplied by `0.1` when below `min_confidence`). \eqn{z} is the Fisher
#' statistic for a Pearson coefficient; for Kendall rows it is used as a
#' monotone ranking heuristic, not as a test statistic. Ties are broken by the
#' smallest `p_adjusted`, then the widest window.
#'
#' The retained rows are screening candidates, not discoveries with a
#' controlled false discovery rate: with the default
#' `fdr_scope = "window"` of [correlate_ion_taste_intensities()], `p_adjusted`
#' is adjusted only across the ions of one taste in one window.
#'
#' In the third figure, ion areas for tastes named in `taste_scales` are
#' divided by the corresponding factor (by default `BITTER` by 300 and
#' `PUNGENT` by 100) so they share an axis with the other tastes; the axis
#' label states the factors.
#'
#' @include colors.R
#' @concept EDAM:topic_3172 Metabolomics
#' @concept EDAM:topic_0092 Data visualisation
#' @concept EDAM:operation_3465 Correlation
#' @concept EDAM:operation_3803 Natural product identification
#' @concept EDAM:operation_0337 Visualisation
#' @param input_correlations Path to the TSV table produced by
#'   [correlate_ion_taste_intensities()].
#' @param input_ions Path to the mzmine feature table CSV.
#' @param input_tastes Optional path or `data.frame` of sensory profiles
#'   (defaults to built-in [profiles]).
#' @param output_1 Output PDF path for top positive taste correlations.
#' @param output_2 Output PDF path for bitter iridoid correlations.
#' @param output_3 Output PDF path for stacked sensory vs. ion profiles.
#' @param annotation_path_fractions Path to the TIMA fraction annotations TSV.
#' @param imputation_factor Zero or missing taste ratings are replaced by
#'   `imputation_factor` times the smallest positive rating before summing
#'   over jurors (default `0.5`). Ion areas are not imputed.
#' @param max_pval Maximum `p_adjusted` (default `0.05`). Its meaning depends
#'   on `fdr_scope` in [correlate_ion_taste_intensities()]; with the default
#'   per-window scope it is a screening threshold, not a family-wide FDR.
#' @param min_area_ion Minimum feature peak area threshold (default `1L`).
#' @param min_confidence Minimum TIMA final annotation score (default `0.45`).
#' @param min_consistency Minimum chemical class consistency score
#'   (default `0.9`).
#' @param min_corr Minimum correlation threshold (default `0.95`); rows are
#'   kept when `correlation > min_corr`. For Kendall rows the comparison is
#'   made after the optional Greiner transform: with `greiner_kendall = TRUE`
#'   (or rows already marked `"kendall_greiner"` upstream) the threshold
#'   applies to \eqn{\sin(\frac{\pi}{2}\tau)}, i.e. to Kendall's
#'   \eqn{\tau > \frac{2}{\pi}\arcsin(\code{min\_corr})}, about `0.798`
#'   for the default. For untied windows of 5 to 9 fractions the default then
#'   admits up to 1 (5 or 6 fractions), 2 (7 or 8) or 3 (9) discordant pairs.
#'   With `greiner_kendall = FALSE` the threshold applies to raw \eqn{\tau},
#'   and for those widths only \eqn{\tau = 1} passes `0.95`.
#' @param min_intense_ions_ratio Minimum overlap ratio with top-intensity
#'   fractions (default `0.8`).
#' @param min_jury Minimum number of distinct jurors per taste (default `2L`).
#' @param mode Ionization mode (`"pos"` or `"neg"`, default `"pos"`).
#' @param widths Integer vector of rolling window widths (default `5:9`).
#' @param rt_window Numeric retention-time bin width in minutes for local
#'   `inchikey_2D` deduplication (default `0.5`).
#' @param greiner_kendall Logical; if `TRUE` (default), map Kendall's \eqn{\tau}
#'   to Pearson-equivalent scale via \eqn{r_{\text{eq}} = \sin(\frac{\pi}{2}\tau)}
#'   before `min_corr` is applied. This loosens the cut on \eqn{\tau} itself;
#'   see `min_corr`.
#' @param complete_grid Logical; if `TRUE` (default), every juror who tasted a
#'   fraction contributes to every descriptor of that fraction: a descriptor
#'   the juror did not name counts as a zero rating and is imputed like one
#'   (`imputation_factor` times the smallest positive rating). The
#'   `fraction x taste` grid is completed on that basis.
#' @param taste_scales Named numeric vector of positive divisors applied to
#'   ion intensities in the third figure so dominant tastes share the y-axis
#'   (default `c(BITTER = 300, PUNGENT = 100)`). Set to `NULL` or `numeric(0)`
#'   to disable scaling.
#' @param ylim_vals Optional numeric length-2 y-axis limits for the second
#'   figure (default `c(0, 100)`).
#' @param target_class Character pattern matched case-insensitively against
#'   TIMA class annotations (`best_candidate_3` and `consensus_3`) for the
#'   second figure (default `"iridoid"`).
#' @param target_taste Character taste descriptor selected for the second
#'   figure (default `"BITTER"`).
#'
#' @return Named list with elements `plot_correlations_1`,
#'   `plot_correlations_2`, and `plot_correlations_3`.
#' @export
#' @examples
#' \dontrun{
#' plot_correlations()
#' }
plot_correlations <- function(
  input_correlations = "./data/correlations.tsv",
  input_ions = "./data/fractions_mzmine/fractions.csv",
  input_tastes = NULL,
  output_1 = "./data/figures/figure_correlations_1.pdf",
  output_2 = "./data/figures/figure_correlations_2.pdf",
  output_3 = "./data/figures/figure_correlations_3.pdf",
  annotation_path_fractions = "./data/processed/241217_130815_fractions/fractions_results.tsv",
  imputation_factor = 0.5,
  max_pval = 0.05,
  min_area_ion = 1L,
  min_confidence = 0.45,
  min_consistency = 0.9,
  min_corr = 0.95,
  min_intense_ions_ratio = 0.8,
  min_jury = 2L,
  mode = "pos",
  widths = 5:9,
  rt_window = 0.5,
  greiner_kendall = TRUE,
  complete_grid = TRUE,
  taste_scales = c(BITTER = 300, PUNGENT = 100),
  ylim_vals = c(0, 100),
  target_class = "iridoid",
  target_taste = "BITTER"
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
  if (
    !is.character(target_class) ||
      length(target_class) != 1L ||
      is.na(target_class) ||
      !nzchar(target_class)
  ) {
    stop("'target_class' must be a single non-empty string.", call. = FALSE)
  }
  if (
    !is.character(target_taste) ||
      length(target_taste) != 1L ||
      is.na(target_taste) ||
      !nzchar(target_taste)
  ) {
    stop("'target_taste' must be a single non-empty string.", call. = FALSE)
  }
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
    complete_grid = complete_grid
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

  df_merged <- merge(df_taste_intensities, df_ion_intensities, by = "fraction")
  df_merged_pos <- merge(
    df_merged,
    indices_significant_pos,
    by = c("fraction", "id_ion", "id_taste")
  )

  plot_correlations_1 <- build_correlation_scatter_panel(
    df = df_merged_pos,
    mapping = ggplot2::aes(
      x = intensity_ion,
      y = intensity_taste,
      color = id_taste,
      fill = id_taste
    ),
    facet_var = "id_taste",
    facet_scales = "free",
    ncol = 3,
    ylab_txt = "Taste intensity",
    color_scales = list(
      ggplot2::scale_color_manual(values = taste_palette),
      ggplot2::scale_fill_manual(values = taste_palette)
    ),
    theme_extra = theme_sapid_bold(
      strip.text = ggplot2::element_text(color = "#767676"),
      plot.margin = ggplot2::margin(l = 5, t = 5, b = 5, r = 20),
      legend.position = "none"
    )
  )
  ensure_dir(dirname(output_1))
  ggplot2::ggsave(
    plot = plot_correlations_1,
    filename = output_1,
    width = 12,
    height = 12
  )

  indices_iridoids <- select_bitter_iridoid_correlations(
    correlations = correlations,
    candidates = candidates_confident_fractions,
    ion_ids_int = overlap$ion_ids_int,
    filter_overlap = overlap$filter,
    min_consistency = min_consistency,
    target_class = target_class,
    target_taste = target_taste
  )
  df_merged_bitter_iridoids <- merge(
    df_merged,
    indices_iridoids,
    by = c("fraction", "id_ion", "id_taste")
  )
  df_merged_bitter_iridoids$id_ion <- fct_reorder_base(
    paste("Ion ID:", df_merged_bitter_iridoids$id_ion),
    df_merged_bitter_iridoids$correlation,
    desc = TRUE
  )

  target_taste_label <- paste0(
    toupper(substring(target_taste, 1L, 1L)),
    tolower(substring(target_taste, 2L)),
    " intensity"
  )
  plot_correlations_2 <- build_correlation_scatter_panel(
    df = df_merged_bitter_iridoids,
    mapping = ggplot2::aes(
      x = intensity_ion,
      y = intensity_taste,
      color = correlation,
      fill = correlation
    ),
    facet_var = "id_ion",
    facet_scales = "free_x",
    ncol = 2,
    ylab_txt = target_taste_label,
    color_scales = list(
      ggplot2::labs(color = "Correlation", fill = "Correlation"),
      scale_color_batlow(),
      scale_fill_batlow()
    ),
    theme_extra = theme_sapid_bold(
      strip.text = ggplot2::element_text(color = "#767676"),
      panel.spacing.x = ggplot2::unit(10, "lines"),
      plot.margin = ggplot2::margin(l = 5, t = 5, b = 5, r = 125),
      legend.position = "bottom"
    ),
    ylim_vals = ylim_vals
  )
  ensure_dir(dirname(output_2))
  ggplot2::ggsave(
    plot = plot_correlations_2,
    filename = output_2,
    width = 12,
    height = 12
  )

  profile_full <- build_correlation_profile_data(
    df_merged_pos,
    df_taste_intensities,
    df_ion_intensities
  )
  prof_sub_1 <- profile_full[
    profile_full$name == "intensity_taste",
    ,
    drop = FALSE
  ]
  profiles_correlation_1 <- build_correlation_profile_bar(
    prof_sub_1,
    "",
    "Taste intensity"
  )

  prof_sub_2 <- profile_full[
    profile_full$name == "intensity_ion",
    ,
    drop = FALSE
  ]
  if (length(taste_scales) > 0L) {
    scale_idx <- match(prof_sub_2$taste, names(taste_scales))
    scale_fac <- ifelse(is.na(scale_idx), 1, unname(taste_scales[scale_idx]))
    prof_sub_2$median <- prof_sub_2$median / scale_fac
    ylab_feat <- paste0(
      "Feature intensity (",
      paste(
        names(taste_scales),
        "/",
        unname(taste_scales),
        collapse = ", "
      ),
      ")"
    )
  } else {
    ylab_feat <- "Feature intensity"
  }
  profiles_correlation_2 <- build_correlation_profile_bar(
    prof_sub_2,
    "Fraction",
    ylab_feat
  )

  ensure_dir(dirname(output_3))
  ggpubr::ggarrange(
    profiles_correlation_1,
    profiles_correlation_2,
    nrow = 2,
    align = "hv",
    common.legend = TRUE,
    legend = "right"
  ) |>
    ggplot2::ggsave(
      filename = output_3,
      width = 15,
      height = 15
    )

  list(
    "plot_correlations_1" = output_1,
    "plot_correlations_2" = output_2,
    "plot_correlations_3" = output_3
  )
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
    p <- p + ggplot2::ylim(ylim_vals)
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
