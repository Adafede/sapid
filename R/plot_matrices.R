#' Plot sensory matrices before and after vocabulary harmonization
#'
#' Render side-by-side heatmaps of fraction-by-juror bitterness ratings before
#' (`"AMER"`) and after (`"BITTER"`) descriptor vocabulary harmonization.
#'
#' @concept EDAM:topic_3370 Analytical chemistry
#' @concept EDAM:topic_0092 Data visualisation
#' @concept EDAM:operation_0337 Visualisation
#' @param input Optional path or `data.frame` of sensory profiles (defaults to
#'   built-in [profiles]).
#' @param output Output PDF file path.
#'
#' @return Output file path (`output`).
#' @export
#' @examples
#' \donttest{
#' out <- tempfile(fileext = ".pdf")
#' plot_matrices(output = out)
#' }
plot_matrices <- function(
  input = NULL,
  output = "./data/figures/figure_matrices.pdf"
) {
  input_data <- load_dataset_or_file(input, "profiles")
  check_required_cols(
    input_data,
    c("fraction", "jury", "taste_original", "taste_harmonized", "value"),
    "plot_matrices()"
  )
  if (nrow(input_data) == 0L) {
    stop("plot_matrices(): input data is empty.", call. = FALSE)
  }

  table_profiles <- unique(input_data)

  extract_matrix_df <- function(col_name, target_val) {
    sub_df <- table_profiles[
      !is.na(table_profiles[[col_name]]) &
        table_profiles[[col_name]] == target_val,
      ,
      drop = FALSE
    ]
    if (nrow(sub_df) == 0L) {
      stop(
        "plot_matrices(): no rows found for ",
        col_name,
        " == '",
        target_val,
        "'.",
        call. = FALSE
      )
    }
    frac_str <- strip_fraction_prefix(sub_df$fraction)
    jury_str <- gsub("jury_", "", sub_df$jury, fixed = TRUE)
    if (
      !all(is_numeric_string(frac_str)) || !all(is_numeric_string(jury_str))
    ) {
      stop(
        "plot_matrices(): non-numeric fraction or jury identifier(s).",
        call. = FALSE
      )
    }
    vals <- as.numeric(sub_df$value)
    if (any(is.na(vals) & !is.na(sub_df$value))) {
      stop("plot_matrices(): non-numeric rating value(s).", call. = FALSE)
    }
    unique(data.frame(
      fraction = as.numeric(frac_str),
      jury = as.numeric(jury_str),
      value = vals,
      stringsAsFactors = FALSE
    ))
  }

  build_matrix_plot <- function(df) {
    df |>
      ggplot2::ggplot(mapping = ggplot2::aes(fraction, jury, fill = value)) +
      ggplot2::geom_tile() +
      scale_fill_batlow() +
      ggplot2::labs(fill = "Intensity") +
      ggplot2::xlab("Fraction") +
      ggplot2::ylab("Jury") +
      ggplot2::theme_minimal() +
      theme_sapid_bold()
  }

  matrix_original <- build_matrix_plot(extract_matrix_df(
    "taste_original",
    "AMER"
  ))
  matrix_curated <- build_matrix_plot(extract_matrix_df(
    "taste_harmonized",
    "BITTER"
  ))

  ensure_dir(dirname(output))
  ggpubr::ggarrange(
    matrix_original,
    matrix_curated,
    labels = "AUTO",
    nrow = 2,
    common.legend = TRUE,
    legend = "right"
  ) |>
    ggplot2::ggsave(
      filename = output,
      width = 9,
      height = 12
    )

  output
}
