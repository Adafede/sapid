#' Plot classical vs. chemically informed tasting treemaps
#'
#' Compare relative taste descriptor proportions between classical raw extract
#' tasting and mass-weighted chemically informed fraction tasting using
#' side-by-side treemaps.
#'
#' @details
#' In the classical tasting a juror gives one intensity rating and any number
#' of free descriptors; the rating is shared equally between that juror's
#' descriptors. In the informed tasting the intensity of a descriptor in a
#' fraction is the mean rating per juror who tasted the fraction, weighted by
#' the fraction mass.
#'
#' The bundled [profiles] were rated on fractions presented at concentrations
#' proportional to their mass, except for a dilution (`session_03`) and a
#' concentration (`session_07`). With these data the mass weight counts the
#' mass a second time and neither change of concentration is corrected, so the
#' proportions follow the published method but are not those of the
#' reconstituted extract.
#'
#' @concept EDAM:topic_3172 Metabolomics
#' @concept EDAM:topic_0092 Data visualisation
#' @concept EDAM:operation_2942 Treemap visualisation
#' @concept EDAM:operation_0337 Visualisation
#' @param file_fractions_mass Optional path or `data.frame` of fraction masses
#'   (defaults to built-in [fractions]).
#' @param file_taste_raw Optional path or `data.frame` of concentration AFC data
#'   (defaults to built-in [concentration_afc]).
#' @param file_taste_informed Optional path or `data.frame` of fraction sensory
#'   profiles (defaults to built-in [profiles]).
#' @param output Output PDF file path.
#' @param raw_concentration Raw extract concentration in mg/L whose free
#'   descriptors form the classical tasting panel (default `3.10`).
#' @param min_panelists Minimum number of distinct jurors required to retain a
#'   harmonized taste descriptor (default `2`).
#' @param normalize_panelists Logical; if `TRUE` (default), apply RMS juror
#'   scaling before mass reconstitution.
#'
#' @return Output file path (`output`).
#' @export
#' @examples
#' \donttest{
#' out <- tempfile(fileext = ".pdf")
#' plot_informed_tasting(output = out)
#' }
plot_informed_tasting <- function(
  file_fractions_mass = NULL,
  file_taste_raw = NULL,
  file_taste_informed = NULL,
  output = "./data/figures/figure_chemically_informed_tasting.pdf",
  min_panelists = 2,
  normalize_panelists = TRUE,
  raw_concentration = 3.10
) {
  plot_data <- prepare_informed_tasting_plot_data(
    file_fractions_mass = file_fractions_mass,
    file_taste_raw = file_taste_raw,
    file_taste_informed = file_taste_informed,
    min_panelists = min_panelists,
    normalize_panelists = normalize_panelists,
    raw_concentration = raw_concentration
  )

  build_treemap_panel <- function(df, title, grow = FALSE, show_guide = TRUE) {
    df$value <- df$value * 100
    df$taste <- fct_reorder_base(df$taste, df$value, desc = TRUE)
    df$label <- sprintf("%0.1f%%", df$value)

    df |>
      ggplot2::ggplot(
        mapping = ggplot2::aes(area = value, fill = taste, label = label)
      ) +
      treemapify::geom_treemap() +
      treemapify::geom_treemap_text(
        place = "centre",
        grow = grow,
        reflow = grow
      ) +
      ggplot2::scale_fill_manual(
        values = plot_data$colors,
        na.value = "#777777",
        guide = if (show_guide) "legend" else "none"
      ) +
      ggplot2::labs(title = title, fill = "Taste") +
      ggplot2::theme_void() +
      ggplot2::theme(
        legend.text = ggplot2::element_text(color = "#767676"),
        text = ggplot2::element_text(
          face = "bold",
          color = "#767676",
          size = 20
        )
      )
  }

  plot_raw <- build_treemap_panel(
    plot_data$taste_raw,
    "Classical tasting",
    grow = TRUE,
    show_guide = FALSE
  )
  plot_informed <- build_treemap_panel(
    plot_data$taste_informed,
    "Chemically informed tasting"
  )

  ensure_dir(dirname(output))
  ggpubr::ggarrange(
    plotlist = list(plot_raw, plot_informed),
    ncol = 2,
    legend = "bottom",
    common.legend = TRUE
  ) |>
    ggplot2::ggsave(
      filename = output,
      width = 10,
      height = 6
    )
  output
}

prepare_informed_tasting_plot_data <- function(
  file_fractions_mass = NULL,
  file_taste_raw = NULL,
  file_taste_informed = NULL,
  min_panelists = 2,
  normalize_panelists = TRUE,
  raw_concentration = 3.10
) {
  if (!is_scalar_int_ge(min_panelists, 1L)) {
    stop("'min_panelists' must be a single integer >= 1.", call. = FALSE)
  }
  if (!is_scalar_finite(raw_concentration) || raw_concentration <= 0) {
    stop(
      "'raw_concentration' must be a single positive finite number.",
      call. = FALSE
    )
  }
  raw_fractions <- load_dataset_or_file(file_fractions_mass, "fractions")
  check_required_cols(
    raw_fractions,
    c("label", "mass"),
    "plot_informed_tasting()"
  )
  if (nrow(raw_fractions) == 0L) {
    stop(
      "plot_informed_tasting(): fraction mass table is empty.",
      call. = FALSE
    )
  }
  fraction_masses <- data.frame(
    fraction = gsub(
      "M_",
      "fraction_",
      as.character(raw_fractions$label),
      fixed = TRUE
    ),
    mass = as.numeric(raw_fractions$mass),
    stringsAsFactors = FALSE
  )
  if (any(!is.finite(fraction_masses$mass) | fraction_masses$mass < 0)) {
    stop(
      "plot_informed_tasting(): fraction masses must be finite and non-negative.",
      call. = FALSE
    )
  }

  raw_conc <- load_dataset_or_file(file_taste_raw, "concentration_afc")
  check_required_cols(
    raw_conc,
    c("concentration", "jury", "taste", "value"),
    "plot_informed_tasting()"
  )
  conc_num <- as.numeric(raw_conc$concentration)
  conc_sub <- raw_conc[
    !is.na(conc_num) & abs(conc_num - raw_concentration) < 1e-9,
    ,
    drop = FALSE
  ]
  if (nrow(conc_sub) == 0L) {
    stop(
      "No ratings at raw_concentration = ",
      raw_concentration,
      " mg/L.",
      call. = FALSE
    )
  }
  conc_sub$value <- as.numeric(conc_sub$value)
  if (any(!is.finite(conc_sub$value) | conc_sub$value < 0)) {
    stop(
      "plot_informed_tasting(): raw tasting values must be finite and non-negative.",
      call. = FALSE
    )
  }
  raw_map <- c(
    "amer" = "BITTER",
    "astringence moyenne" = "ASTRINGENT",
    "beaucoup de volume au depart" = "VOLUME"
  )
  mapped <- raw_map[conc_sub$taste]
  conc_sub$taste <- ifelse(!is.na(mapped), unname(mapped), conc_sub$taste)
  conc_sub <- unique(conc_sub[, c("jury", "taste", "value"), drop = FALSE])
  conc_sub$value <- conc_sub$value /
    stats::ave(conc_sub$value, conc_sub$jury, FUN = length)
  taste_raw <- stats::aggregate(value ~ taste, data = conc_sub, FUN = sum)
  raw_total <- sum(taste_raw$value)
  if (!is.finite(raw_total) || raw_total <= 0) {
    stop(
      "plot_informed_tasting(): total raw tasting intensity must be positive.",
      call. = FALSE
    )
  }
  taste_raw$value <- taste_raw$value / raw_total

  prof_df <- load_dataset_or_file(file_taste_informed, "profiles")
  prof_filtered <- load_consistent_profiles(
    prof_df,
    min_jury = as.integer(min_panelists),
    normalize_panelists = normalize_panelists
  )
  if (nrow(prof_filtered) == 0L) {
    stop(
      "plot_informed_tasting(): no consistent sensory profiles remain.",
      call. = FALSE
    )
  }

  n_tasters <- count_tasters(prof_df)
  prof_filtered$value <- prof_filtered$value /
    as.numeric(n_tasters[as.character(prof_filtered$fraction)])

  prof_joined <- merge(
    prof_filtered,
    fraction_masses,
    by = "fraction",
    all.x = TRUE
  )
  no_mass <- unique(prof_joined$fraction[is.na(prof_joined$mass)])
  if (length(no_mass) > 0L) {
    warning(
      "No mass for fraction(s) ",
      paste(no_mass, collapse = ", "),
      "; excluded from the informed tasting.",
      call. = FALSE
    )
  }
  prof_joined <- prof_joined[!is.na(prof_joined$mass), , drop = FALSE]
  if (nrow(prof_joined) == 0L) {
    stop(
      "plot_informed_tasting(): no fractions matched mass table.",
      call. = FALSE
    )
  }
  prof_joined$weighted <- prof_joined$value * prof_joined$mass
  taste_informed <- stats::aggregate(
    weighted ~ taste,
    data = prof_joined,
    FUN = sum
  )
  names(taste_informed)[names(taste_informed) == "weighted"] <- "value"

  informed_total <- sum(taste_informed$value)
  if (!is.finite(informed_total) || informed_total <= 0) {
    stop(
      "plot_informed_tasting(): total informed tasting intensity must be positive.",
      call. = FALSE
    )
  }
  taste_informed$value <- taste_informed$value / informed_total
  taste_informed <- taste_informed[
    order(taste_informed$value, decreasing = TRUE),
    ,
    drop = FALSE
  ]
  rownames(taste_informed) <- NULL

  u_tastes <- unique(taste_informed$taste)
  col <- stats::setNames(
    discrete_rainbow_14[pmin(seq_along(u_tastes), length(discrete_rainbow_14))],
    as.character(u_tastes)
  )

  list(
    taste_raw = taste_raw,
    taste_informed = taste_informed,
    colors = col
  )
}
