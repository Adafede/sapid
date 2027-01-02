#' Plot Chasselas baseline sensory variation across jurors and sessions
#'
#' Generate violin/jitter distribution plots of baseline (`before`) Chasselas
#' ratings stratified by juror and by session.
#'
#' @concept EDAM:topic_3370 Analytical chemistry
#' @concept EDAM:topic_0092 Data visualisation
#' @concept EDAM:operation_0337 Visualisation
#' @param input Optional path or `data.frame` of Chasselas ratings (defaults to
#'   built-in [chasselas]).
#' @param output_jury Output PDF file path for juror variation plots.
#' @param output_session Output PDF file path for session variation plots.
#'
#' @return Named list with elements `jury` and `session`.
#' @export
#' @examples
#' \donttest{
#' out_j <- tempfile(fileext = ".pdf")
#' out_s <- tempfile(fileext = ".pdf")
#' plot_chasselas_variation(output_jury = out_j, output_session = out_s)
#' }
plot_chasselas_variation <- function(
  input = NULL,
  output_jury = "./data/figures/figure_variation_jury.pdf",
  output_session = "./data/figures/figure_variation_session.pdf"
) {
  prep <- prepare_chasselas_variation_data(input = input)
  deltas_3 <- prep$data

  build_variation_panel <- function(
    mapping,
    facet_formula,
    colour_label,
    color_scale
  ) {
    deltas_3 |>
      ggplot2::ggplot(mapping = mapping) +
      ggplot2::scale_x_discrete() +
      color_scale +
      ggplot2::geom_violin() +
      ggplot2::geom_jitter(
        position = ggplot2::position_jitter(width = 0.05, seed = 1L),
        alpha = 0.5
      ) +
      ggplot2::facet_wrap(facets = facet_formula, ncol = 3) +
      ggplot2::theme_minimal() +
      ggplot2::ylab(label = "Intensity") +
      ggplot2::coord_cartesian(ylim = c(0, 10)) +
      ggplot2::labs(colour = colour_label) +
      theme_sapid_violin()
  }

  make_pal_scale <- function(n_vals, base_pal) {
    ggplot2::scale_color_manual(
      values = resolve_discrete_palette(n_vals, base_pal)
    )
  }
  taste_scale <- ggplot2::scale_color_brewer(palette = "Paired")

  p_1 <- build_variation_panel(
    mapping = ggplot2::aes(x = jury, y = value, colour = jury),
    facet_formula = ~ as.character(taste),
    colour_label = "Jury",
    color_scale = make_pal_scale(prep$n_jury, discrete_rainbow_14)
  )
  p_2 <- build_variation_panel(
    mapping = ggplot2::aes(x = taste, y = value, colour = taste),
    facet_formula = ~ as.character(jury),
    colour_label = "Taste",
    color_scale = taste_scale
  )
  p_3 <- build_variation_panel(
    mapping = ggplot2::aes(x = session, y = value, colour = session),
    facet_formula = ~ as.character(taste),
    colour_label = "Session",
    color_scale = make_pal_scale(prep$n_sess, discrete_rainbow_7)
  )
  p_4 <- build_variation_panel(
    mapping = ggplot2::aes(x = taste, y = value, colour = taste),
    facet_formula = ~ as.character(session),
    colour_label = "Taste",
    color_scale = taste_scale
  )

  save_variation_pair <- function(p_a, p_b, out_path) {
    ensure_dir(dirname(out_path))
    ggpubr::ggarrange(p_a, p_b, nrow = 2, labels = "AUTO", align = "hv") |>
      ggplot2::ggsave(filename = out_path, width = 9, height = 12)
  }
  save_variation_pair(p_1, p_2, output_jury)
  save_variation_pair(p_3, p_4, output_session)

  list(jury = output_jury, session = output_session)
}

#' Prepare baseline Chasselas variation data for plotting
#'
#' Validates input ratings, restricts rows to baseline (`before`) samples and
#' Chasselas taste descriptors, and keeps juror-by-taste groups with at least
#' three finite baseline ratings so violin densities are well-defined.
#'
#' @param input Optional path or `data.frame` of Chasselas ratings (defaults to
#'   built-in `chasselas`).
#'
#' @return List with `data` (filtered `data.frame`), `n_jury`, and `n_sess`.
#' @noRd
prepare_chasselas_variation_data <- function(input = NULL) {
  input_data <- load_dataset_or_file(input, "chasselas")
  check_required_cols(
    input_data,
    c("jury", "session", "taste", "product", "value"),
    "plot_chasselas_variation()"
  )
  if (nrow(input_data) == 0L) {
    stop("plot_chasselas_variation(): input data is empty.", call. = FALSE)
  }

  deltas <- as.data.frame(
    lapply(names(input_data), function(nm) {
      col_v <- input_data[[nm]]
      if (nm == "value" || is.numeric(col_v)) {
        col_v
      } else {
        gsub("_", " ", as.character(col_v), fixed = TRUE)
      }
    }),
    stringsAsFactors = FALSE
  )
  names(deltas) <- names(input_data)
  deltas$value <- as_num(deltas$value)

  deltas_before <- deltas[
    grepl(pattern = "before", x = deltas$product, fixed = TRUE),
    ,
    drop = FALSE
  ]

  deltas_3 <- deltas_before[
    deltas_before$taste %in% chasselas_tastes & !is.na(deltas_before$value),
    ,
    drop = FALSE
  ]

  jt_key <- paste(deltas_3$jury, deltas_3$taste, sep = "\r")
  deltas_3$n <- stats::ave(deltas_3$value, jt_key, FUN = length)
  deltas_3 <- deltas_3[deltas_3$n >= 3L, , drop = FALSE]
  if (nrow(deltas_3) == 0L) {
    stop(
      "plot_chasselas_variation(): no juror x taste groups with >= 3 baseline ratings remain.",
      call. = FALSE
    )
  }

  list(
    data = deltas_3,
    n_jury = length(unique(deltas_3$jury)),
    n_sess = length(unique(deltas_3$session))
  )
}

#' Plot Chasselas sensory taste modulation
#'
#' Compute the rating differences (`delta`) of a Chasselas wine tasted before
#' and after the fractions of each session, evaluate two-sided paired tests
#' around median zero using Pratt's zero-preserving signed-rank test (or exact
#' binomial sign test), adjust the p-values of all taste x group tests for
#' multiplicity, and save a 2-panel violin/jitter summary figure.
#'
#' @concept EDAM:topic_3370 Analytical chemistry
#' @concept EDAM:topic_0092 Data visualisation
#' @concept EDAM:operation_0337 Visualisation
#' @param input Optional path or `data.frame` of Chasselas ratings (defaults to
#'   built-in [chasselas]).
#' @param output Output PDF file path.
#' @param test_method Paired test method: `"pratt"` (default, Pratt's
#'   zero-preserving Wilcoxon signed-rank test, exact below 50 pairs and by
#'   normal approximation above) or `"sign"` (binomial sign test).
#' @param p_adjust Multiplicity adjustment across all taste x group tests,
#'   passed to [stats::p.adjust()] (default `"BH"`). `"none"` gives
#'   unadjusted p-values.
#'
#' @return Output file path (`output`).
#' @export
#' @examples
#' \donttest{
#' out <- tempfile(fileext = ".pdf")
#' plot_chasselas_modulation(output = out)
#' }
plot_chasselas_modulation <- function(
  input = NULL,
  output = "./data/figures/figure_modulation.pdf",
  test_method = c("pratt", "sign"),
  p_adjust = "BH"
) {
  plot_data <- prepare_chasselas_modulation_plot_data(
    input = input,
    test_method = test_method,
    p_adjust = p_adjust
  )
  deltas_3 <- plot_data$data
  caption_label <- plot_data$caption

  build_modulation_panel <- function(
    mapping,
    text_mapping,
    facet_formula,
    colour_label,
    color_scale
  ) {
    deltas_3 |>
      ggplot2::ggplot(mapping = mapping) +
      color_scale +
      ggplot2::geom_violin() +
      ggplot2::geom_jitter(
        position = ggplot2::position_jitter(width = 0.05, seed = 1L),
        alpha = 0.5
      ) +
      ggplot2::facet_wrap(facets = facet_formula, scales = "free") +
      ggplot2::theme_minimal() +
      ggplot2::ylab(label = "Intensity difference") +
      ggplot2::labs(colour = colour_label, caption = caption_label) +
      ggplot2::coord_cartesian(ylim = c(-8, 8)) +
      theme_sapid_violin(plot.caption = ggplot2::element_text(face = "bold")) +
      ggplot2::geom_text(
        data = plot_data$tests,
        mapping = text_mapping,
        color = "black",
        size = 8,
        vjust = 0
      )
  }

  p_1 <- build_modulation_panel(
    mapping = ggplot2::aes(x = group, y = delta, colour = group),
    text_mapping = ggplot2::aes(x = group, y = 5, label = stars),
    facet_formula = ~taste,
    colour_label = "Group",
    color_scale = ggplot2::scale_color_manual(values = discrete_rainbow_7)
  )
  p_2 <- build_modulation_panel(
    mapping = ggplot2::aes(x = taste, y = delta, colour = taste),
    text_mapping = ggplot2::aes(x = taste, y = 5, label = stars),
    facet_formula = ~group,
    colour_label = "Taste",
    color_scale = ggplot2::scale_color_brewer(palette = "Paired")
  )

  ensure_dir(dirname(output))
  ggpubr::ggarrange(p_1, p_2, nrow = 2, labels = "AUTO", align = "hv") |>
    ggplot2::ggsave(
      filename = output,
      width = 9,
      height = 12
    )

  output
}

prepare_chasselas_modulation_plot_data <- function(
  input = NULL,
  test_method = c("pratt", "sign"),
  p_adjust = "BH"
) {
  test_method <- match.arg(test_method)
  p_adjust <- match.arg(p_adjust, stats::p.adjust.methods)
  input_data <- load_dataset_or_file(input, "chasselas")
  check_required_cols(
    input_data,
    c("date", "jury", "session", "taste", "product", "value"),
    "plot_chasselas_modulation()"
  )
  if (nrow(input_data) == 0L) {
    stop("plot_chasselas_modulation(): input data is empty.", call. = FALSE)
  }
  if (!all(c("product_1before", "product_2after") %in% input_data$product)) {
    stop(
      "plot_chasselas_modulation(): input must contain both ",
      "'product_1before' and 'product_2after' ratings.",
      call. = FALSE
    )
  }

  req_cols <- c("date", "jury", "session", "taste", "product", "value")
  wide <- stats::reshape(
    input_data[, req_cols, drop = FALSE],
    idvar = c("date", "jury", "session", "taste"),
    timevar = "product",
    direction = "wide"
  )
  wide$delta <- wide$value.product_2after - wide$value.product_1before

  deltas_3 <- wide[wide$taste %in% chasselas_tastes, , drop = FALSE]
  if (nrow(deltas_3) == 0L) {
    stop(
      "plot_chasselas_modulation(): no rows match Chasselas taste descriptors.",
      call. = FALSE
    )
  }
  deltas_3 <- deltas_3[is.finite(deltas_3$delta), , drop = FALSE]
  if (nrow(deltas_3) == 0L) {
    stop(
      "plot_chasselas_modulation(): no finite delta rows match Chasselas taste descriptors.",
      call. = FALSE
    )
  }

  deltas_3$group <- unname(session_fraction_labels[deltas_3$session])
  if (anyNA(deltas_3$group)) {
    stop(
      "plot_chasselas_modulation(): unrecognized session identifier(s).",
      call. = FALSE
    )
  }

  grp_key <- paste(deltas_3$taste, deltas_3$group, sep = "\r")
  is_pratt <- test_method == "pratt"
  test_fn <- if (is_pratt) pratt_wilcox_pvalue else sign_test_pvalue
  p_raw <- stats::ave(deltas_3$delta, grp_key, FUN = test_fn)
  u_key <- !duplicated(grp_key)
  p_adj <- stats::p.adjust(p_raw[u_key], method = p_adjust)
  p_vals <- p_adj[match(grp_key, grp_key[u_key])]
  caption_label <- sprintf(
    "* p < 0.05, ** p < 0.01, *** p < 0.001 (%s, %s adjustment over %d tests)",
    if (is_pratt) "Pratt signed-rank test" else "sign test",
    p_adjust,
    sum(u_key)
  )

  stars_from_p <- function(p) {
    ifelse(
      p < 0.001,
      "***",
      ifelse(p < 0.01, "**", ifelse(p < 0.05, "*", ""))
    )
  }
  deltas_3$stars <- stars_from_p(p_vals)

  tests_df <- data.frame(
    taste = deltas_3$taste[u_key],
    group = deltas_3$group[u_key],
    p_raw = p_raw[u_key],
    p_adj = p_adj,
    stars = stars_from_p(p_adj),
    stringsAsFactors = FALSE
  )

  list(data = deltas_3, tests = tests_df, caption = caption_label)
}
