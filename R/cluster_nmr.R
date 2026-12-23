#' Cluster proton NMR spectra of fractions
#'
#' Load Bruker 1D proton NMR experiments, autophase, interpolate, exclude
#' solvent/artifact regions before total-area normalization, merge overlapping
#' detected peak positions within `peak_width_ppm`, integrate peaks,
#' cluster fractions using Euclidean distance on square-root-transformed areas
#' or Canberra distance with Ward's minimum-variance hierarchical linkage
#' (`ward.D2`), and export a dendrogram-aligned spectral figure and cluster
#' group table.
#'
#' @details
#' Four chemometric refinements are applied:
#' \enumerate{
#'   \item **Pre-normalization solvent exclusion**: `range_exclude_area` (e.g.,
#'     residual DMSO-d6 at 2.5--2.6 ppm) is excluded prior to
#'     `AlpsNMR::nmr_normalize()` so that solvent peak fluctuations do not
#'     distort total-area normalization across fractions.
#'   \item **Merged peak integration windows**: Detected peak positions are
#'     grouped in order of chemical shift, a group spanning at most
#'     `peak_width_ppm`, and each group is integrated once over a window
#'     centered on its midpoint, so that closely spaced positions are not
#'     integrated repeatedly. Windows of neighboring groups can overlap by up
#'     to half of `peak_width_ppm`.
#'   \item **Zero-preserving square-root/Ward.D2 clustering**: Sub-threshold
#'     peak areas (`<= area_min`) are set to `0` (not `NA`) before the
#'     square-root transformation, so absent peaks contribute zero coordinates
#'     compatible with Euclidean distance and Ward.D2. Spectra are area-normalized
#'     before integration, but the integrated peak areas are not re-closed to
#'     row sums of 1, so the distance approximates, and is not equal to, the
#'     Hellinger distance (Legendre and Gallagher, 2001,
#'     \doi{10.1007/s004420100716}).
#'   \item **Dendrogram leaf-to-fraction alignment**: After sorting the
#'     dendrogram (`sort(dend)`), leaf colors (`lab.col`) are matched back to
#'     `frac_short` via `labels(dend)` so each fraction receives its true
#'     cluster color.
#' }
#'
#' @concept EDAM:topic_0593 NMR
#' @concept EDAM:topic_3172 Metabolomics
#' @concept EDAM:operation_3214 Spectral analysis
#' @concept EDAM:operation_3432 Clustering
#' @concept EDAM:data_3488 NMR spectrum
#' @param nmr_dir Directory containing Bruker NMR experiment folders.
#' @param output_figure Output path for the PDF figure.
#' @param output_groups Output path for the TSV cluster groups table.
#' @param experiment_raw Identifier of the raw extract experiment.
#' @param experiment_ref Identifier of the reference experiment.
#' @param experiments_fractions Character vector of fraction experiment IDs.
#' @param experiments_to_fix Optional character vector of experiment IDs whose
#'   ppm axis should be aligned to `experiment_ref`.
#' @param k Integer number of hierarchical clusters (default `7`).
#' @param peak_width_ppm Numeric integration peak width in ppm (default `0.01`).
#' @param ppm_min Minimum chemical shift in ppm (default `0`).
#' @param ppm_max Maximum chemical shift in ppm (default `14.85`).
#' @param area_min Minimum integrated peak area threshold (default `0`).
#' @param range_exclude_area Numeric length-2 ppm range excluded from
#'   normalization and clustering.
#' @param range_without_peaks Numeric length-2 baseline noise ppm range.
#' @param ylim Numeric length-2 y-axis limits for spectral traces.
#' @param dist_method Distance metric on square-root-transformed peak areas:
#'   `"euclidean"` (default) or `"canberra"`.
#'
#' @return Named list with elements `figure` and `groups`.
#' @export
#' @examples
#' \dontrun{
#' cluster_nmr()
#' }
cluster_nmr <- function(
  nmr_dir = "./data/10043",
  output_figure = "./data/figures/figure_nmr.pdf",
  output_groups = "./data/groups.tsv",
  experiment_raw = "proton_00",
  experiment_ref = "proton_98",
  experiments_fractions = c(
    "proton_17",
    "proton_18",
    "proton_19",
    "proton_20",
    "proton_21",
    "proton_22",
    "proton_23",
    "proton_24",
    "proton_25",
    "proton_26",
    "proton_27",
    "proton_28",
    "proton_29",
    "proton_30",
    "proton_31",
    "proton_32",
    "proton_33",
    "proton_34",
    "proton_35",
    "proton_36",
    "proton_37",
    "proton_38",
    "proton_39",
    "proton_40",
    "proton_41",
    "proton_42",
    "proton_43",
    "proton_44",
    "proton_45",
    "proton_46",
    "proton_47",
    "proton_48",
    "proton_50",
    "proton_51",
    "proton_52",
    "proton_53",
    "proton_54",
    "proton_55",
    "proton_56",
    "proton_57",
    "proton_58",
    "proton_59",
    "proton_60",
    "proton_61",
    "proton_62",
    "proton_63",
    "proton_64",
    "proton_65",
    "proton_66",
    "proton_67",
    "proton_68",
    "proton_69",
    "proton_70",
    "proton_71"
  ),
  experiments_to_fix = c("proton_69", "proton_70", "proton_71"),
  k = 7,
  peak_width_ppm = 0.01,
  ppm_min = 0,
  ppm_max = 14.85,
  area_min = 0,
  range_exclude_area = c(2.5, 2.6),
  range_without_peaks = c(0, 0.4),
  ylim = c(0, 5E10),
  dist_method = c("euclidean", "canberra")
) {
  dist_method <- match.arg(dist_method)
  validate_cluster_nmr_args(
    k = k,
    peak_width_ppm = peak_width_ppm,
    ppm_min = ppm_min,
    ppm_max = ppm_max,
    range_exclude_area = range_exclude_area,
    range_without_peaks = range_without_peaks,
    area_min = area_min,
    ylim = ylim
  )

  dirnames <- nmr_dir |>
    dir(
      pattern = "proton_\\d",
      full.names = TRUE,
      recursive = TRUE,
      include.dirs = TRUE
    )
  dirnames <- dirnames[dir.exists(dirnames)]
  if (length(dirnames) == 0L) {
    stop("No samples to load in 'nmr_dir': ", nmr_dir, call. = FALSE)
  }

  experiments <- c(experiment_raw, experiments_fractions, experiment_ref)
  regions_to_exclude <- list(
    lower = c(-Inf, ppm_min),
    exclude_area = range_exclude_area,
    upper = c(ppm_max, Inf)
  )

  dataset <- AlpsNMR::nmr_read_samples(
    sample_names = dirnames,
    format = "bruker",
    all_components = TRUE
  )
  dataset_corrected <- dataset |>
    AlpsNMR::filter(NMRExperiment %in% experiments)

  if (!is.null(experiments_to_fix)) {
    avail_axes <- names(dataset_corrected$axis)
    if (!experiment_ref %in% avail_axes) {
      stop(
        "Reference experiment '",
        experiment_ref,
        "' not found in loaded NMR dataset.",
        call. = FALSE
      )
    }
    missing_fix <- setdiff(experiments_to_fix, avail_axes)
    if (length(missing_fix) > 0L) {
      stop(
        "Experiment(s) to fix not found in loaded NMR dataset: ",
        paste(missing_fix, collapse = ", "),
        call. = FALSE
      )
    }
    ref_axis <- dataset_corrected$axis[[experiment_ref]][[1]]
    for (experiment_to_fix in experiments_to_fix) {
      fix_axis <- dataset_corrected$axis[[experiment_to_fix]][[1]]
      if (length(fix_axis) != length(ref_axis)) {
        stop(
          "Axis length mismatch for experiment '",
          experiment_to_fix,
          "' (",
          length(fix_axis),
          ") vs reference '",
          experiment_ref,
          "' (",
          length(ref_axis),
          ").",
          call. = FALSE
        )
      }
      dataset_corrected$axis[[experiment_to_fix]][[1]] <- ref_axis
    }
  }

  dataset_autophased <- dataset_corrected |>
    AlpsNMR::nmr_autophase(withBC = TRUE)
  ppm_res <- AlpsNMR::nmr_ppm_resolution(dataset_autophased)[[1]]
  dataset_interpolated <- dataset_autophased |>
    AlpsNMR::nmr_interpolate_1D(
      axis = c(min = ppm_min, max = ppm_max, by = ppm_res)
    )
  dataset_excluded <- dataset_interpolated |>
    AlpsNMR::nmr_exclude_region(exclude = regions_to_exclude)

  peak_list_initial <- with_speaq_fallback(
    AlpsNMR::nmr_detect_peaks(
      dataset_excluded,
      baselineThresh = NULL,
      range_without_peaks = range_without_peaks,
      SNR.Th = -1,
      fit_lorentzians = TRUE
    )
  )
  merged_ppm <- merge_nmr_peaks(peak_list_initial$ppm, peak_width_ppm)
  if (length(merged_ppm) == 0L) {
    stop(
      "No NMR peaks detected within the specified ppm range.",
      call. = FALSE
    )
  }

  dataset_fractions <- dataset_excluded |>
    AlpsNMR::filter(NMRExperiment %in% experiments_fractions) |>
    AlpsNMR::nmr_normalize()

  peak_table_integration <- dataset_fractions |>
    AlpsNMR::nmr_integrate_peak_positions(
      peak_pos_ppm = merged_ppm,
      peak_width_ppm = peak_width_ppm,
      fix_baseline = TRUE,
      set_negative_areas_to_zero = TRUE
    )
  meta_df <- as.data.frame(
    AlpsNMR::get_integration_with_metadata(peak_table_integration),
    stringsAsFactors = FALSE
  )

  peak_mat <- build_nmr_peak_matrix(meta_df, range_exclude_area, area_min)
  clust_res <- cluster_nmr_matrix(peak_mat, k = k, dist_method = dist_method)
  plot_1 <- build_nmr_dendrogram_plot(clust_res$dend)
  plot_2 <- build_nmr_spectra_plot(
    dataset_fractions,
    clust_res$groups,
    ppm_min = ppm_min,
    ppm_max = ppm_max,
    ylim = ylim,
    leaf_order = as.character(labels(clust_res$dend))
  )

  ensure_dir(dirname(output_figure))
  ensure_dir(dirname(output_groups))
  ggpubr::ggarrange(plot_1, plot_2, widths = c(0.2, 1)) |>
    ggplot2::ggsave(
      filename = output_figure,
      width = 16,
      height = 12
    )
  data.table::fwrite(clust_res$groups, file = output_groups, sep = "\t")

  list(figure = output_figure, groups = output_groups)
}
