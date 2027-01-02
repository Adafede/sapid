validate_cluster_nmr_args <- function(
  k,
  peak_width_ppm,
  ppm_min,
  ppm_max,
  range_exclude_area,
  range_without_peaks,
  area_min = 0,
  ylim = c(0, 5E10)
) {
  if (!is_scalar_int_ge(k, 1L)) {
    stop("'k' must be a positive integer.", call. = FALSE)
  }
  if (!is_scalar_finite(peak_width_ppm) || peak_width_ppm < 0) {
    stop(
      "'peak_width_ppm' must be a single non-negative finite number.",
      call. = FALSE
    )
  }
  if (!is_scalar_finite(area_min) || area_min < 0) {
    stop(
      "'area_min' must be a single non-negative finite number.",
      call. = FALSE
    )
  }
  if (
    !is_scalar_finite(ppm_min) ||
      !is_scalar_finite(ppm_max) ||
      ppm_min >= ppm_max
  ) {
    stop("'ppm_min' must be strictly less than 'ppm_max'.", call. = FALSE)
  }
  if (
    length(range_exclude_area) == 0L ||
      !all(vapply(range_exclude_area, is_finite_range2, logical(1L)))
  ) {
    stop(
      "'range_exclude_area' must be a finite length-2 vector with min <= max, ",
      "or a list of such vectors.",
      call. = FALSE
    )
  }
  for (rng_nm in c("range_without_peaks", "ylim")) {
    rng <- switch(
      rng_nm,
      range_without_peaks = range_without_peaks,
      ylim = ylim
    )
    if (!is_finite_range2(rng)) {
      stop(
        "'",
        rng_nm,
        "' must be a finite length-2 vector with min <= max.",
        call. = FALSE
      )
    }
  }
}

#' Group sorted NMR peak positions within `peak_width_ppm` and return midpoints
#'
#' Starts a new group whenever the chemical shift exceeds the current group's
#' anchor by more than `peak_width_ppm` (plus IEEE 754 tolerance), then
#' computes each group's midpoint directly from its boundary elements as
#' \eqn{(p_{\min} + p_{\max}) / 2}{(p_first + p_last) / 2}.
#'
#' @param raw_ppm Numeric vector of detected peak chemical shifts (ppm).
#' @param peak_width_ppm Non-negative maximum span per group (ppm).
#'
#' @return Numeric vector of sorted merged peak centers (ppm).
#' @noRd
merge_nmr_peaks <- function(raw_ppm, peak_width_ppm) {
  raw_ppm <- sort(unique(as.numeric(raw_ppm)))
  raw_ppm <- raw_ppm[is.finite(raw_ppm)]
  if (length(raw_ppm) < 2L || peak_width_ppm <= 0) {
    return(raw_ppm)
  }
  # A group spans at most `peak_width_ppm`, so the integration window centered
  # on its midpoint contains every peak of the group.
  eps <- 64 * .Machine$double.eps * pmax(abs(raw_ppm), 1)
  groups <- integer(length(raw_ppm))
  cur <- 1L
  start <- raw_ppm[1L]
  for (i in seq_along(raw_ppm)) {
    if (raw_ppm[i] - start > peak_width_ppm + eps[i]) {
      cur <- cur + 1L
      start <- raw_ppm[i]
    }
    groups[i] <- cur
  }
  n_p <- length(raw_ppm)
  is_start <- c(TRUE, groups[-n_p] != groups[-1L])
  is_end <- c(groups[-n_p] != groups[-1L], TRUE)
  (raw_ppm[is_start] + raw_ppm[is_end]) / 2
}

build_nmr_peak_matrix <- function(meta_df, range_exclude_area, area_min) {
  # Label rows from the dataset itself: AlpsNMR keeps the on-disk sample
  # order, not the order of `experiments_fractions`.
  frac_short <- gsub(
    "proton_",
    "",
    as.character(meta_df$NMRExperiment),
    fixed = TRUE
  )

  is_num <- vapply(meta_df, is.numeric, logical(1L))
  num_mat <- as.matrix(meta_df[, is_num, drop = FALSE])
  ppm_labels <- gsub(
    "\\.\\.\\..*",
    "",
    gsub("ppm_", "", colnames(num_mat), fixed = TRUE)
  )
  valid_ppm <- is_numeric_string(ppm_labels)
  ppm_cols <- rep(NA_real_, length(ppm_labels))
  ppm_cols[valid_ppm] <- as.numeric(trimws(ppm_labels[valid_ppm]))

  valid_cols <- !is.na(ppm_cols)
  for (rng in range_exclude_area) {
    valid_cols <- valid_cols & (ppm_cols < rng[1L] | ppm_cols > rng[2L])
  }
  num_mat <- num_mat[, valid_cols, drop = FALSE]
  if (ncol(num_mat) == 0L) {
    stop(
      "No NMR peak bins remain after excluding 'range_exclude_area'.",
      call. = FALSE
    )
  }
  num_mat[!is.finite(num_mat) | num_mat <= area_min] <- 0
  num_mat[num_mat < 0] <- 0
  peak_mat <- sqrt(num_mat)
  rownames(peak_mat) <- frac_short
  peak_mat
}

cluster_nmr_matrix <- function(peak_mat, k, dist_method) {
  n_samples <- nrow(peak_mat)
  if (n_samples < 2L) {
    stop(
      "At least 2 fraction spectra are required for hierarchical clustering; got ",
      n_samples,
      ".",
      call. = FALSE
    )
  }
  if (k > n_samples) {
    stop(
      "Number of clusters 'k' (",
      k,
      ") exceeds number of fraction spectra (",
      n_samples,
      ").",
      call. = FALSE
    )
  }
  dist_mat <- stats::dist(peak_mat, method = dist_method)
  if (!all(is.finite(dist_mat))) {
    stop(
      "Non-finite distances encountered during NMR clustering.",
      call. = FALSE
    )
  }
  hc <- stats::hclust(dist_mat, method = "ward.D2")

  paired_k <- resolve_discrete_palette(k, paired)
  dend <- hc |>
    stats::as.dendrogram() |>
    dendextend::set("branches_k_color", k = k, value = paired_k) |>
    dendextend::set("labels_colors", k = k, value = paired_k) |>
    dendextend::set("labels_cex", 1) |>
    sort()

  dend_attr <- dendextend::get_leaves_attr(dend, "nodePar")
  leaf_cols <- as.character(unlist(
    dend_attr[names(dend_attr) == "lab.col"],
    use.names = FALSE
  ))
  leaf_labels <- as.character(labels(dend))
  frac_short <- rownames(peak_mat)
  idx_match <- match(frac_short, leaf_labels)

  groups <- data.frame(
    group = leaf_cols[idx_match],
    rowname = frac_short,
    stringsAsFactors = FALSE
  )
  list(dend = dend, groups = groups)
}

#' Build stacked 1D NMR spectra plot binned to 0.001 ppm resolution
#'
#' Maps chemical shifts onto integer milli-ppm bins via
#' `round(axis * 1000)`, counts points per bin with `tabulate()`, sums spectral
#' rows with `rowsum()`, and rescales each bin by
#' \eqn{\mathrm{median}(n_b) / n_b}{median(bin_size) / bin_size} so uneven bin
#' occupancies do not introduce baseline oscillation.
#'
#' @param dataset_fractions Normalized `AlpsNMR` dataset.
#' @param groups Cluster assignment table with `rowname` and `group`.
#' @param ppm_min,ppm_max Plot x-axis bounds in ppm.
#' @param ylim Length-2 y-axis limits.
#' @param leaf_order Optional dendrogram leaf order for vertical stacking.
#'
#' @return A `ggplot2` object.
#' @noRd
build_nmr_spectra_plot <- function(
  dataset_fractions,
  groups,
  ppm_min,
  ppm_max,
  ylim,
  leaf_order = NULL
) {
  axis_int <- as.integer(round(as.numeric(dataset_fractions$axis) * 1000))
  min_bin <- min(axis_int)
  bin_idx <- axis_int - min_bin + 1L
  bin_counts <- tabulate(bin_idx, nbins = max(bin_idx))
  present <- bin_counts > 0L
  bin_size <- as.numeric(bin_counts[present])
  compact_idx <- cumsum(present)[bin_idx]
  data_mat <- as.matrix(dataset_fractions$data_1r)
  summed_mat <- rowsum(t(data_mat), compact_idx, reorder = TRUE, na.rm = TRUE)
  # 0.001 ppm bins hold unequal numbers of points; sums are rescaled to the
  # median bin size so the traces do not oscillate from bin to bin.
  summed_mat <- summed_mat * (stats::median(bin_size) / bin_size)
  ppm_vals <- (which(present) - 1L + min_bin) / 1000
  n_ppm <- length(ppm_vals)
  spectra_short <- gsub(
    "proton_",
    "",
    AlpsNMR::nmr_meta_get_column(dataset_fractions, "NMRExperiment"),
    fixed = TRUE
  )
  n_fr <- length(spectra_short)

  table_xy_ready <- data.frame(
    rowname = rep(spectra_short, each = n_ppm),
    name = rep(ppm_vals, times = n_fr),
    value = as.numeric(summed_mat),
    group = rep(
      groups$group[match(spectra_short, groups$rowname)],
      each = n_ppm
    ),
    stringsAsFactors = FALSE
  )
  table_xy_ready$rowname <- if (!is.null(leaf_order)) {
    factor(table_xy_ready$rowname, levels = rev(as.character(leaf_order)))
  } else {
    fct_rev_base(table_xy_ready$rowname)
  }

  table_xy_ready |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(
        x = name,
        y = value,
        group = group,
        color = group
      )
    ) +
    ggplot2::geom_line(linewidth = 0.5) +
    ggplot2::facet_grid(rowname ~ .) +
    ggplot2::ylim(ylim) +
    ggplot2::scale_x_reverse(
      limits = c(ppm_max, ppm_min),
      n.breaks = max(2L, round(ppm_max - ppm_min))
    ) +
    ggplot2::scale_color_identity() +
    ggplot2::theme_minimal() +
    ggplot2::xlab("ppm") +
    theme_sapid_bold(
      axis.text.y = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      axis.title.y = ggplot2::element_blank(),
      legend.position = "none",
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_blank(),
      panel.spacing.y = ggplot2::unit(x = -100, units = "pt"),
      plot.title = ggplot2::element_blank(),
      plot.subtitle = ggplot2::element_blank(),
      plot.caption = ggplot2::element_blank(),
      strip.text = ggplot2::element_blank(),
      strip.background = ggplot2::element_blank()
    )
}

build_nmr_dendrogram_plot <- function(dend) {
  dend |>
    dendextend::as.ggdend() |>
    ggplot2::ggplot(horiz = TRUE, mapping = ggplot2::aes(size = 0.5)) +
    ggplot2::theme(
      plot.margin = ggplot2::margin(t = 75, r = 0, b = 2, l = 0, "pt")
    )
}

#' Detect spectral peaks via windowed MassSpecWavelet CWT
#'
#' Pure-R replacement for `speaq::detectSpecPeaks()` used when `speaq` cannot
#' be loaded due to removed `rvest` imports. Preallocates the per-window peak
#' list across `nDivRange` before flattening, sorting, deduplicating, and
#' thresholding by `baselineThresh`.
#'
#' @param X Numeric matrix of spectra (samples x points).
#' @param nDivRange Window division width(s) (default `128`).
#' @param scales Wavelet scales passed to `MassSpecWavelet::peakDetectionCWT()`.
#' @param baselineThresh Minimum intensity required to keep a detected peak.
#' @param SNR.Th Signal-to-noise threshold; negative values use
#'   `max(scales) * 0.05`.
#' @param verbose Logical; kept for signature compatibility with `speaq`.
#'
#' @return List of integer peak-index vectors (or `NULL`), one per row of `X`.
#' @noRd
detect_spec_peaks <- function(
  X,
  nDivRange = 128,
  scales = seq(1, 16, 2),
  baselineThresh = 50000,
  SNR.Th = -1,
  verbose = TRUE
) {
  n_fea <- ncol(X)
  noise_esp <- 0.005
  if (SNR.Th < 0) {
    SNR.Th <- max(scales) * 0.05
  }
  max_windows <- as.integer(sum(vapply(
    nDivRange,
    function(div_r) max(trunc(n_fea / div_r) - 3, 0),
    numeric(1L)
  )))
  lapply(seq_len(nrow(X)), function(i) {
    spec <- X[i, ]
    peaks_list <- vector("list", max_windows)
    n_peaks_grp <- 0L
    for (div_r in nDivRange) {
      for (j in seq_len(max(trunc(n_fea / div_r) - 3, 0))) {
        start_r <- min((j - 1) * div_r + 1, n_fea)
        end_r <- min((j + 3) * div_r, n_fea)
        x_range <- spec[start_r:end_r]
        x_mean <- mean(x_range)
        x_median <- stats::median(x_range)
        denom <- (x_mean + x_median) * 2
        if (
          x_mean == x_median ||
            denom <= 0 ||
            abs(x_mean - x_median) / denom < noise_esp
        ) {
          next
        }
        major <- tryCatch(
          MassSpecWavelet::peakDetectionCWT(
            x_range,
            scales = scales,
            SNR.Th = SNR.Th
          )$majorPeakInfo,
          error = function(e) NULL
        )
        if (length(major$peakIndex) > 0L) {
          n_peaks_grp <- n_peaks_grp + 1L
          peaks_list[[n_peaks_grp]] <- major$peakIndex + start_r - 1
        }
      }
    }
    peaks <- if (n_peaks_grp > 0L) {
      unlist(peaks_list[seq_len(n_peaks_grp)], use.names = FALSE)
    } else {
      NULL
    }
    if (!is.null(peaks)) {
      peaks <- sort(unique(peaks))
      peaks <- peaks[X[i, peaks] > baselineThresh]
    }
    peaks
  })
}

# Run `expr` (an AlpsNMR::nmr_detect_peaks() call) so that it works whether or
# not speaq can be loaded. When it cannot, AlpsNMR's internal speaq caller is
# swapped for detect_spec_peaks() and the detection runs serially, because
# parallel workers would load the unpatched AlpsNMR namespace again.
with_speaq_fallback <- function(
  expr,
  speaq_available = requireNamespace("speaq", quietly = TRUE),
  ns = asNamespace("AlpsNMR")
) {
  if (isTRUE(speaq_available)) {
    return(expr)
  }
  if (!exists("callDetectSpecPeaks", envir = ns, inherits = FALSE)) {
    stop(
      "Cannot apply speaq fallback: 'callDetectSpecPeaks' not found in AlpsNMR.",
      call. = FALSE
    )
  }
  original <- get("callDetectSpecPeaks", envir = ns)
  previous <- BiocParallel::bpparam()
  on.exit(
    {
      utils::assignInNamespace("callDetectSpecPeaks", original, ns = ns)
      BiocParallel::register(previous)
    },
    add = TRUE
  )
  utils::assignInNamespace(
    "callDetectSpecPeaks",
    function(...) detect_spec_peaks(...)[[1L]],
    ns = ns
  )
  BiocParallel::register(BiocParallel::SerialParam())
  expr
}
