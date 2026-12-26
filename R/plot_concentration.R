#' Plot concentration-response and m-AFC threshold results
#'
#' Visualize perceived taste intensity, a guessing-corrected m-alternative
#' forced choice (m-AFC) psychometric detection curve with 95% confidence
#' band and estimated detection threshold, and raw/weighted descriptor
#' counts across tested extract concentrations.
#'
#' @details
#' The proportion correct is modeled as
#' \deqn{P(c) = \gamma + (1 - \gamma)\,
#'   \operatorname{logistic}(\beta(\log_{10} c - \mu)),\quad \gamma = 1/m,}
#' fitted by penalized binomial maximum likelihood with penalty
#' \eqn{\tfrac{\lambda}{2}(\log\beta)^2}, \eqn{\lambda = 0.05}, which keeps
#' the slope finite when no concentration lies on the rising part of the curve.
#' The band is the delta-method 95% interval on the linear predictor. The
#' threshold \eqn{10^{\mu}} (vertical line) is the concentration at which
#' \eqn{P = (1 + \gamma)/2}. A warning is raised when it lies outside the
#' tested range.
#'
#' The input holds an intensity rating only for jurors whose 3-AFC answer was
#' correct at that concentration (see [concentration_afc]), so the intensity
#' panel shows those jurors only and prints their number out of the panel above
#' each distribution. At low concentrations it overstates the intensity
#' perceived by the panel, and some of those answers are correct guesses.
#'
#' @concept EDAM:topic_3370 Analytical chemistry
#' @concept EDAM:topic_0092 Data visualisation
#' @concept EDAM:operation_0337 Visualisation
#' @param input Optional path or `data.frame` of concentration AFC data
#'   (defaults to built-in [concentration_afc]).
#' @param output Output PDF file path.
#' @param afc_m Integer number of forced-choice alternatives (default `3L` for
#'   3-AFC, with chance level \eqn{\gamma = 1/3} and threshold at
#'   \eqn{P = 2/3}).
#'
#' @return Output file path (`output`).
#' @export
#' @examples
#' \donttest{
#' out <- tempfile(fileext = ".pdf")
#' plot_concentration(output = out)
#' }
plot_concentration <- function(
  input = NULL,
  output = "./data/figures/figure_raw_extract.pdf",
  afc_m = 3L
) {
  plot_data <- prepare_concentration_plot_data(input = input, afc_m = afc_m)
  afc_fit <- plot_data$afc_fit

  boxes <- plot_data$panel_ratings |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(
        x = conc_num,
        y = value,
        color = conc_num,
        group = conc_num
      )
    ) +
    ggplot2::geom_violin() +
    ggplot2::scale_x_log10() +
    ggplot2::scale_y_continuous(
      expand = ggplot2::expansion(mult = c(0.05, 0.12))
    ) +
    ggplot2::geom_jitter(
      position = ggplot2::position_jitter(width = 0.05, seed = 1L),
      alpha = 0.5
    ) +
    ggplot2::geom_text(
      data = plot_data$panel_n,
      mapping = ggplot2::aes(x = concentration, y = Inf, label = label),
      inherit.aes = FALSE,
      vjust = 1.5,
      size = 3
    ) +
    scale_color_concentration() +
    ggplot2::theme_minimal() +
    ggplot2::xlab(label = "Concentration [mg/L]") +
    ggplot2::ylab(label = "Intensity (correct answers only)") +
    ggplot2::theme(
      legend.position = "none",
      plot.margin = ggplot2::margin(t = 5, r = 15, b = 5, l = 5),
      text = ggplot2::element_text(face = "bold")
    )

  scurve <- plot_data$afc_unique |>
    ggplot2::ggplot(
      mapping = ggplot2::aes(
        x = conc_num,
        y = correct_percent
      )
    ) +
    ggplot2::geom_ribbon(
      data = afc_fit$curve,
      mapping = ggplot2::aes(x = x, ymin = ymin, ymax = ymax),
      inherit.aes = FALSE,
      fill = "#74c476",
      alpha = 0.2
    ) +
    ggplot2::geom_line(
      data = afc_fit$curve,
      mapping = ggplot2::aes(x = x, y = y),
      inherit.aes = FALSE,
      color = "#00441b",
      linewidth = 0.8
    ) +
    ggplot2::geom_point(
      mapping = ggplot2::aes(color = conc_num),
      size = 2.5
    ) +
    ggplot2::scale_x_log10() +
    scale_color_concentration() +
    ggplot2::xlab(label = "Concentration [mg/L]") +
    ggplot2::ylab("Correct answers [%]") +
    ggplot2::scale_y_continuous(
      limits = c(0, 1),
      labels = function(x) paste0(round(x * 100), "%")
    ) +
    ggplot2::theme_minimal() +
    ggplot2::geom_hline(
      yintercept = afc_fit$gamma,
      linetype = "dotted",
      color = "#767676"
    ) +
    ggplot2::geom_hline(
      yintercept = afc_fit$p_threshold,
      linetype = "dashed",
      color = "#19597e"
    ) +
    ggplot2::geom_vline(
      xintercept = afc_fit$ec50,
      linetype = "dashed",
      color = "#19597e"
    ) +
    ggplot2::theme(
      legend.position = "none",
      text = ggplot2::element_text(face = "bold")
    )

  dots_corrected <- plot_data$counted |>
    ggplot2::ggplot() +
    ggplot2::geom_segment(
      mapping = ggplot2::aes(
        x = taste,
        xend = taste,
        y = 0,
        yend = m
      ),
      color = "#19597e"
    ) +
    ggplot2::geom_point(
      mapping = ggplot2::aes(
        x = taste,
        color = conc_num,
        y = m
      ),
      size = 3
    ) +
    scale_color_concentration() +
    ggplot2::coord_flip() +
    ggplot2::xlab("") +
    ggplot2::ylab("Value") +
    ggplot2::facet_wrap(
      facets = ~conc_facet,
      ncol = 1,
      scales = "free_y"
    ) +
    ggplot2::theme_bw() +
    ggplot2::theme(
      legend.position = "none",
      text = ggplot2::element_text(face = "bold"),
      panel.spacing = ggplot2::unit(0.2, "lines"),
      strip.text.x = ggplot2::element_text(size = 10),
      strip.background = ggplot2::element_rect(fill = "white")
    )

  ensure_dir(dirname(output))
  ggpubr::ggarrange(
    ggpubr::ggarrange(boxes, scurve, ncol = 2, labels = "AUTO"),
    dots_corrected,
    nrow = 2,
    labels = c("", "C"),
    heights = c(1, 2)
  ) |>
    ggplot2::ggsave(
      filename = output,
      width = 9,
      height = 12
    )

  output
}

prepare_concentration_plot_data <- function(input = NULL, afc_m = 3L) {
  prepared <- load_dataset_or_file(input, "concentration_afc")
  check_required_cols(
    prepared,
    c("concentration", "jury", "taste", "value", "afc_correct", "afc_total"),
    "plot_concentration()"
  )
  if (nrow(prepared) == 0L) {
    stop("plot_concentration(): input data is empty.", call. = FALSE)
  }

  conc_num <- signif(as_num(prepared$concentration), 15L)
  prepared$conc_num <- conc_num
  prepared$value <- as_num(prepared$value)
  if (!is.integer(prepared$afc_correct)) {
    prepared$afc_correct <- as_num(prepared$afc_correct)
  }
  if (!is.integer(prepared$afc_total)) {
    prepared$afc_total <- as_num(prepared$afc_total)
  }
  afc_counts <- unique(data.frame(
    conc_num,
    prepared$afc_correct,
    prepared$afc_total
  ))
  if (anyDuplicated(afc_counts$conc_num) > 0L) {
    stop(
      "plot_concentration(): 'afc_correct' and 'afc_total' must be panel ",
      "totals, identical on all rows of a concentration.",
      call. = FALSE
    )
  }

  prepared$correct_percent <- ifelse(
    prepared$afc_total > 0,
    prepared$afc_correct / prepared$afc_total,
    NA_real_
  )
  conc_idx <- match(conc_num, afc_counts$conc_num, incomparables = NA)
  raw_panel_key <- paste(
    conc_idx,
    prepared$jury,
    prepared$value,
    sep = "\r"
  )
  keep_panel <- !duplicated(raw_panel_key) & !is.na(prepared$value)
  panel_ratings <- prepared[keep_panel, , drop = FALSE]
  if (nrow(panel_ratings) == 0L) {
    stop(
      "plot_concentration(): no non-missing panel intensity ratings found.",
      call. = FALSE
    )
  }

  n_rated <- tapply(
    panel_ratings$jury,
    conc_idx[keep_panel],
    function(j) length(unique(j))
  )
  idx <- as.integer(names(n_rated))
  panel_n <- data.frame(
    concentration = afc_counts$conc_num[idx],
    label = paste0(
      n_rated,
      "/",
      afc_counts$prepared.afc_total[idx]
    ),
    stringsAsFactors = FALSE
  )
  panel_n <- panel_n[order(panel_n$concentration), , drop = FALSE]
  rownames(panel_n) <- NULL

  ct_key <- paste(conc_idx, prepared$taste, sep = "\r")
  prepared$n <- stats::ave(
    prepared$value,
    ct_key,
    FUN = function(v) sum(!is.na(v))
  )
  prepared$m <- stats::ave(
    prepared$value,
    ct_key,
    FUN = function(v) sum(v, na.rm = TRUE)
  )
  prepared$value <- stats::ave(
    prepared$value,
    ct_key,
    FUN = function(v) mean(v, na.rm = TRUE)
  )

  dedup_key <- paste(
    conc_idx,
    prepared$taste,
    prepared$value,
    prepared$n,
    prepared$m,
    sep = "\r"
  )
  counted <- prepared[
    !duplicated(dedup_key) & !is.na(prepared$value),
    ,
    drop = FALSE
  ]
  counted <- counted[order(counted$m, counted$n, counted$taste), , drop = FALSE]
  counted$taste <- factor(counted$taste, levels = unique(counted$taste))
  conc_num_vec <- counted$conc_num
  u_conc <- unique(conc_num_vec[!is.na(conc_num_vec)])
  dec <- 2L
  while (
    dec < 15L &&
      (anyDuplicated(sprintf("%.*f", dec, u_conc)) > 0L ||
        any(u_conc > 0 & as.numeric(sprintf("%.*f", dec, u_conc)) == 0))
  ) {
    dec <- dec + 1L
  }
  counted$conc_facet <- fct_reorder_base(
    paste(sprintf("%.*f", dec, conc_num_vec), "[mg/L]"),
    conc_num_vec,
    fun = min
  )

  afc_unique <- prepared[
    !duplicated(prepared$conc_num),
    c(
      "concentration",
      "afc_correct",
      "afc_total",
      "correct_percent",
      "conc_num"
    ),
    drop = FALSE
  ]
  afc_unique <- afc_unique[order(afc_unique$conc_num), , drop = FALSE]
  afc_fit <- fit_afc_psychometric(
    conc = afc_unique$conc_num,
    k = afc_unique$afc_correct,
    n = afc_unique$afc_total,
    m = afc_m
  )

  list(
    panel_ratings = panel_ratings,
    panel_n = panel_n,
    counted = counted,
    afc_unique = afc_unique,
    afc_fit = afc_fit
  )
}
