#' Plot sensory descriptors network
#'
#' Construct and render a network connecting sample fractions, original panelist
#' taste terms, and harmonized taste descriptors for descriptors used by at
#' least two panelists.
#'
#' @details
#' Duplicate parallel edges (when multiple panelists assign the same descriptor
#' to the same fraction, or when multiple original terms map to the same
#' harmonized taste) are collapsed into a single weighted directed graph
#' (`weight` attribute) prior to layout computation (`layout = "stress"`), while
#' preserving total vertex in-strength (`size`) for node scaling. An original
#' term identical to its harmonized descriptor is a single vertex without a
#' self-loop, so that each citation is counted once.
#'
#' @concept EDAM:topic_0092 Data visualisation
#' @concept EDAM:operation_3925 Network visualisation
#' @concept EDAM:operation_0337 Visualisation
#' @param input Optional path or `data.frame` of napping descriptors (defaults
#'   to built-in [napping_descriptors]).
#' @param output Output PDF file path.
#'
#' @return Output file path (`output`).
#' @export
#' @examples
#' \donttest{
#' out <- tempfile(fileext = ".pdf")
#' plot_descriptors_network(output = out)
#' }
plot_descriptors_network <- function(
  input = NULL,
  output = "./data/figures/figure_network.pdf"
) {
  net_data <- prepare_descriptors_network_plot_data(input = input)

  mygraph <- igraph::graph_from_data_frame(
    d = net_data$edges,
    vertices = net_data$vertices
  )

  n_colors <- nlevels(net_data$vertices$color)
  node_pal <- resolve_discrete_palette(n_colors, discrete_rainbow_14)

  plot <- ggraph::ggraph(mygraph, layout = "stress") +
    ggraph::geom_edge_arc(
      ggplot2::aes(edge_alpha = weight),
      strength = 0.2,
      width = 0.5,
      show.legend = FALSE
    ) +
    ggraph::scale_edge_alpha(range = c(0.15, 0.7)) +
    ggraph::geom_node_point(
      ggplot2::aes(size = size, color = color),
      show.legend = FALSE
    ) +
    ggraph::geom_node_text(
      ggplot2::aes(label = name, size = size, color = color),
      repel = TRUE,
      seed = 1L,
      show.legend = FALSE
    ) +
    ggplot2::scale_color_manual(
      values = node_pal,
      na.value = "#767676"
    ) +
    ggplot2::theme_void()

  ensure_dir(dirname(output))
  plot |>
    ggplot2::ggsave(
      filename = output,
      width = 7,
      height = 7
    )
  output
}

prepare_descriptors_network_plot_data <- function(input = NULL) {
  input_data <- load_dataset_or_file(input, "napping_descriptors")
  check_required_cols(
    input_data,
    c("fraction", "jury", "taste_original", "taste_harmonized"),
    "plot_descriptors_network()"
  )
  if (nrow(input_data) == 0L) {
    stop("plot_descriptors_network(): input data is empty.", call. = FALSE)
  }

  table_descriptors <- unique(input_data[
    !is.na(input_data$taste_harmonized) &
      input_data$taste_harmonized != "" &
      !is.na(input_data$fraction) &
      !is.na(input_data$taste_original) &
      nzchar(input_data$taste_original),
    c("fraction", "jury", "taste_original", "taste_harmonized"),
    drop = FALSE
  ])
  if (nrow(table_descriptors) == 0L) {
    stop(
      "plot_descriptors_network(): no harmonized descriptors found.",
      call. = FALSE
    )
  }

  jury_per_orig <- tapply(
    table_descriptors$jury,
    table_descriptors$taste_original,
    function(x) length(unique(x))
  )
  keep_orig <- names(jury_per_orig)[jury_per_orig >= 2L]
  table_descriptors <- table_descriptors[
    table_descriptors$taste_original %in% keep_orig,
    ,
    drop = FALSE
  ]
  if (nrow(table_descriptors) == 0L) {
    stop(
      "plot_descriptors_network(): no descriptors used by at least 2 panelists remain.",
      call. = FALSE
    )
  }

  table_edges_raw <- rbind(
    data.frame(
      from = table_descriptors$fraction,
      to = table_descriptors$taste_original,
      stringsAsFactors = FALSE
    ),
    data.frame(
      from = table_descriptors$taste_original,
      to = table_descriptors$taste_harmonized,
      stringsAsFactors = FALSE
    )
  )
  table_edges_raw <- table_edges_raw[
    table_edges_raw$from != table_edges_raw$to,
    ,
    drop = FALSE
  ]

  to_counts <- table(table_edges_raw$to)
  table_edges_size <- data.frame(
    name = names(to_counts),
    size = as.numeric(to_counts),
    stringsAsFactors = FALSE
  )

  edge_key <- paste(table_edges_raw$from, table_edges_raw$to, sep = "\r")
  edge_weights <- stats::ave(
    rep(1, nrow(table_edges_raw)),
    edge_key,
    FUN = sum
  )
  table_edges <- table_edges_raw[!duplicated(edge_key), , drop = FALSE]
  table_edges$weight <- as.numeric(edge_weights[!duplicated(edge_key)])
  rownames(table_edges) <- NULL

  from_only <- setdiff(unique(table_edges$from), table_edges_size$name)
  vertices_raw <- rbind(
    table_edges_size,
    data.frame(
      name = from_only,
      size = rep(NA_real_, length(from_only)),
      stringsAsFactors = FALSE
    )
  )
  vertices_raw <- vertices_raw[
    order(vertices_raw$size, decreasing = TRUE, na.last = TRUE),
    ,
    drop = FALSE
  ]

  color_map_df <- unique(rbind(
    data.frame(
      name = table_descriptors$taste_original,
      color = table_descriptors$taste_harmonized,
      stringsAsFactors = FALSE
    ),
    data.frame(
      name = table_descriptors$taste_harmonized,
      color = table_descriptors$taste_harmonized,
      stringsAsFactors = FALSE
    )
  ))
  color_map_df <- color_map_df[!duplicated(color_map_df$name), , drop = FALSE]

  table_vertices <- merge(
    vertices_raw,
    color_map_df,
    by = "name",
    all.x = TRUE,
    sort = FALSE
  )
  is_frac <- table_vertices$name %in% from_only
  table_vertices$size[is_frac] <- 1
  table_vertices$sum <- stats::ave(
    table_vertices$size,
    ifelse(is.na(table_vertices$color), "__NA__", table_vertices$color),
    FUN = function(x) sum(x, na.rm = TRUE)
  )
  table_vertices$sum[is.na(table_vertices$color)] <- NA_real_

  table_vertices$color <- fct_reorder_base(
    table_vertices$color,
    table_vertices$sum,
    desc = TRUE
  )

  list(edges = table_edges, vertices = table_vertices)
}
