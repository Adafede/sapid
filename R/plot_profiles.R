#' Plot sensory and chemical class profiles across fractions
#'
#' Generate a 2-panel stacked bar chart comparing panel-consistent sensory
#' taste intensity profiles (top; mean rating per juror who tasted the
#' fraction) with CAD-informed chemical class profiles
#' annotated by TIMA (bottom) across chromatographic fractions.
#'
#' @concept EDAM:topic_3172 Metabolomics
#' @concept EDAM:topic_0092 Data visualisation
#' @concept EDAM:operation_3803 Natural product identification
#' @concept EDAM:operation_0337 Visualisation
#' @param input Optional path or `data.frame` of sensory profiles (defaults to
#'   built-in [profiles]).
#' @param output Output PDF file path.
#' @param annotation_path_extract Deprecated and ignored; supplying it warns.
#' @param annotation_path_fractions Path to TIMA annotations for fractions.
#' @param features_path_extract Deprecated and ignored; supplying it warns.
#' @param features_path_fractions Path to mzmine feature table for fractions.
#' @param peaks_dir_extract Deprecated and ignored; supplying it warns.
#' @param peaks_dir_fractions Directory of CAD peak comparison tables for
#'   fractions.
#' @param min_confidence Minimum TIMA final confidence score (default `0.45`).
#' @param min_similarity_prefilter Minimum peak shape correlation prefilter
#'   (default `0.6`).
#' @param min_similarity_filter Minimum peak shape correlation filter
#'   (default `0.8`).
#' @param mode Ionization mode (`"pos"` or `"neg"`, default `"pos"`).
#' @param detector Detector identifier (default `"ms"`).
#' @param type Hierarchy analysis type (default `"analysis"`).
#'
#' @return Output file path (`output`).
#' @export
#' @examples
#' \dontrun{
#' plot_profiles()
#' }
plot_profiles <- function(
  input = NULL,
  output = "./data/figures/figure_profiles.pdf",
  annotation_path_extract = "./data/processed/241026_103144_extract/extract_results.tsv",
  annotation_path_fractions = "./data/processed/241217_130815_fractions/fractions_results.tsv",
  features_path_extract = "./data/extract_mzmine/extract.csv",
  features_path_fractions = "./data/fractions_mzmine/fractions.csv",
  peaks_dir_extract = "./data/interim/peaks/extract",
  peaks_dir_fractions = "./data/interim/peaks/fractions",
  min_confidence = 0.45,
  min_similarity_prefilter = 0.6,
  min_similarity_filter = 0.8,
  mode = "pos",
  detector = "ms",
  type = "analysis"
) {
  supplied <- c(
    annotation_path_extract = !missing(annotation_path_extract),
    features_path_extract = !missing(features_path_extract),
    peaks_dir_extract = !missing(peaks_dir_extract)
  )
  if (any(supplied)) {
    warning(
      "Deprecated and ignored argument(s): ",
      paste(names(supplied)[supplied], collapse = ", "),
      call. = FALSE
    )
  }

  plot_data <- prepare_profiles_plot_data(
    input = input,
    annotation_path_fractions = annotation_path_fractions,
    features_path_fractions = features_path_fractions,
    peaks_dir_fractions = peaks_dir_fractions,
    min_confidence = min_confidence,
    min_similarity_prefilter = min_similarity_prefilter,
    min_similarity_filter = min_similarity_filter,
    mode = mode,
    detector = detector,
    type = type
  )

  profile_sensorial <- plot_data$sens_distinct |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(
        x = fraction,
        y = intensity,
        fill = taste,
        color = taste
      )
    ) +
    ggplot2::geom_col() +
    ggplot2::scale_fill_manual(
      values = plot_data$sens_colors,
      guide = ggplot2::guide_legend(reverse = TRUE, ncol = 1)
    ) +
    ggplot2::scale_color_manual(
      values = plot_data$sens_colors,
      guide = ggplot2::guide_legend(reverse = TRUE, ncol = 1)
    ) +
    ggplot2::labs(fill = "Taste", color = "Taste") +
    ggplot2::theme_bw() +
    ggplot2::xlab("Fraction") +
    ggplot2::ylab("Mean taste intensity") +
    theme_sapid_bar()

  profile_chemical <- plot_data$chem_df |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(
        x = fraction,
        y = values,
        fill = ids,
        color = ids
      )
    ) +
    ggplot2::geom_col() +
    ggplot2::scale_fill_manual(
      values = plot_data$chem_colors,
      guide = ggplot2::guide_legend(reverse = FALSE, ncol = 1)
    ) +
    ggplot2::scale_color_manual(
      values = plot_data$chem_colors,
      guide = ggplot2::guide_legend(reverse = FALSE, ncol = 1)
    ) +
    ggplot2::labs(color = "Chemical class", fill = "Chemical class") +
    ggplot2::theme_bw() +
    ggplot2::xlab("Fraction") +
    ggplot2::ylab("Feature intensity") +
    ggplot2::scale_y_continuous(labels = label_short_scale) +
    theme_sapid_bar()

  profiles <- ggpubr::ggarrange(
    profile_sensorial,
    profile_chemical,
    nrow = 2,
    align = "v"
  )
  ensure_dir(dirname(output))
  profiles |>
    ggplot2::ggsave(
      filename = output,
      width = 15,
      height = 15
    )
  output
}

prepare_profiles_sensory_data <- function(input = NULL) {
  raw_profiles <- load_dataset_or_file(input, "profiles")
  profiles_consistent <- load_consistent_profiles(raw_profiles)
  if (nrow(profiles_consistent) == 0L) {
    stop(
      "plot_profiles(): no consistent sensory profiles remain.",
      call. = FALSE
    )
  }

  n_tasters <- count_tasters(raw_profiles)
  profiles_consistent$intensity <- profiles_consistent$sum /
    as.numeric(n_tasters[as.character(profiles_consistent$fraction)])
  profiles_consistent$fraction <- order_numeric_labels(
    strip_fraction_prefix(profiles_consistent$fraction)
  )
  profiles_consistent$color <- discrete_rainbow_14[pmin(
    as.integer(profiles_consistent$group),
    length(discrete_rainbow_14)
  )]

  profiles_consistent$taste <- fct_reorder_base(
    profiles_consistent$taste,
    profiles_consistent$sum_taste,
    desc = FALSE
  )
  profiles_consistent$color <- fct_reorder_base(
    profiles_consistent$color,
    profiles_consistent$sum_taste,
    desc = FALSE
  )

  sens_distinct <- unique(
    profiles_consistent[,
      c("fraction", "intensity", "taste", "color"),
      drop = FALSE
    ]
  )
  taste_lvls <- levels(profiles_consistent$taste)
  taste_idx <- match(taste_lvls, as.character(profiles_consistent$taste))
  sens_colors <- stats::setNames(
    as.character(profiles_consistent$color[taste_idx]),
    taste_lvls
  )
  list(sens_distinct = sens_distinct, sens_colors = sens_colors)
}

prepare_profiles_plot_data <- function(
  input = NULL,
  annotation_path_fractions = "./data/processed/241217_130815_fractions/fractions_results.tsv",
  features_path_fractions = "./data/fractions_mzmine/fractions.csv",
  peaks_dir_fractions = "./data/interim/peaks/fractions",
  min_confidence = 0.45,
  min_similarity_prefilter = 0.6,
  min_similarity_filter = 0.8,
  mode = "pos",
  detector = "ms",
  type = "analysis"
) {
  sensory <- prepare_profiles_sensory_data(input = input)

  raw_feat_frac <- data.table::fread(
    features_path_fractions,
    data.table = FALSE
  )
  check_required_cols(raw_feat_frac, "id", "plot_profiles()")
  area_cols <- grepv(":area", names(raw_feat_frac), fixed = TRUE)
  if (length(area_cols) == 0L) {
    stop("At least one column must be supplied to cols (:area).", call. = FALSE)
  }

  features_informed_fractions <- list.files(
    peaks_dir_fractions,
    pattern = "featuresInformed_cad\\.tsv$",
    full.names = TRUE
  )
  features_not_informed_fractions <- list.files(
    peaks_dir_fractions,
    pattern = "featuresNotInformed_cad\\.tsv$",
    full.names = TRUE
  )
  if (
    length(features_informed_fractions) == 0L ||
      length(features_not_informed_fractions) == 0L ||
      length(features_informed_fractions) !=
        length(features_not_informed_fractions)
  ) {
    stop(
      "plot_profiles(): expected matching non-empty CAD informed and ",
      "non-informed peak tables in 'peaks_dir_fractions'.",
      call. = FALSE
    )
  }
  stems_inf <- sub(
    "featuresInformed_cad\\.tsv$",
    "",
    basename(features_informed_fractions)
  )
  stems_not <- sub(
    "featuresNotInformed_cad\\.tsv$",
    "",
    basename(features_not_informed_fractions)
  )
  if (!setequal(stems_inf, stems_not)) {
    stop(
      "plot_profiles(): mismatched CAD informed and non-informed peak table ",
      "stems in 'peaks_dir_fractions'.",
      call. = FALSE
    )
  }
  features_not_informed_fractions <- features_not_informed_fractions[
    match(stems_inf, stems_not)
  ]

  sample_names <- gsub(
    ":area",
    "",
    sub("^datafile:", "", area_cols),
    fixed = TRUE
  )
  feat_list <- lapply(seq_along(area_cols), function(i) {
    data.frame(
      feature_id = raw_feat_frac$id,
      sample = sample_names[[i]],
      intensity_new = raw_feat_frac[[area_cols[[i]]]],
      stringsAsFactors = FALSE
    )
  })
  features_fractions <- data.table::rbindlist(feat_list)

  candidates_confident_fractions <- load_confident_candidates(
    annotation_path_fractions,
    mode = mode,
    min_confidence = min_confidence,
    as_df = FALSE
  )

  chemicals_informed_fractions_list <- lapply(
    seq_along(features_informed_fractions),
    function(x) {
      .cascade_prepare_comparison(
        features_informed = features_informed_fractions[[x]],
        features_not_informed = features_not_informed_fractions[[x]],
        candidates_confident = candidates_confident_fractions,
        min_similarity_prefilter = min_similarity_prefilter,
        min_similarity_filter = min_similarity_filter,
        mode = mode
      )$peaks_maj_precor
    }
  )

  bound_peaks <- data.table::rbindlist(
    chemicals_informed_fractions_list,
    use.names = TRUE,
    fill = TRUE
  )
  joined_peaks <- merge(
    bound_peaks,
    features_fractions,
    by = c("feature_id", "sample")
  )
  joined_peaks[, intensity := intensity_new]

  hier <- joined_peaks |>
    .cascade_make_other() |>
    .cascade_no_other() |>
    .cascade_prepare_hierarchy(type = type, detector = detector)
  hier <- hier[!grepl("$", ids, fixed = TRUE)]
  hier[,
    ids := gsub(
      "-",
      "\n",
      gsub(
        " notClassified",
        "\nnotClassified",
        gsub(" and ", " &\n", ids, fixed = TRUE),
        fixed = TRUE
      ),
      fixed = TRUE
    )
  ]
  chemicals_informed_fractions <- .cascade_prepare_plot(hier)
  chem_df <- as.data.frame(chemicals_informed_fractions)
  chem_df$fraction <- order_numeric_labels(
    extract_fraction_number(chem_df$sample)
  )
  chem_col_pairs <- unique(data.frame(
    ids = as.character(chem_df$ids),
    color = as.character(chem_df$color),
    stringsAsFactors = FALSE
  ))
  chem_colors <- stats::setNames(chem_col_pairs$color, chem_col_pairs$ids)

  list(
    sens_distinct = sensory$sens_distinct,
    sens_colors = sensory$sens_colors,
    chem_df = chem_df,
    chem_colors = chem_colors
  )
}
