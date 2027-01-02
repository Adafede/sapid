#' Plot raw extract and fraction chromatograms
#'
#' Load and baseline-correct `.mzML` chromatograms for the raw plant extract
#' and its fractions (mirrored along the y-axis), colored by NMR cluster group.
#'
#' @concept EDAM:topic_3172 Metabolomics
#' @concept EDAM:operation_3203 Chromatogram visualisation
#' @concept EDAM:data_2536 Mass spectrometry data
#' @concept EDAM:format_3244 mzML
#' @param input_dir Directory containing `.mzML` files.
#' @param input_groups Optional path or `data.frame` of sample cluster groups
#'   (defaults to built-in [groups]).
#' @param raw_index Integer index of the raw extract file in `input_dir`.
#' @param fractions_indices Integer vector of fraction file indices in
#'   `input_dir`.
#' @param xlim Numeric length-2 retention time range in minutes
#'   (default `c(2, 25)`).
#' @param ylim Numeric length-2 y-axis limits for mirrored chromatogram traces
#'   (default `c(-32, 32)`).
#' @param output Output PDF file path.
#'
#' @return Output file path (`output`).
#' @export
#' @examples
#' \dontrun{
#' plot_chromatograms()
#' }
plot_chromatograms <- function(
  input_dir = "./data/20210619",
  input_groups = NULL,
  raw_index = 7,
  fractions_indices = 12:65,
  xlim = c(2, 25),
  ylim = c(-32, 32),
  output = "./data/figures/figure_chromatograms.pdf"
) {
  plot_data <- prepare_chromatograms_plot_data(
    input_dir = input_dir,
    input_groups = input_groups,
    raw_index = raw_index,
    fractions_indices = fractions_indices,
    xlim = xlim,
    ylim = ylim
  )

  plot <- ggplot2::ggplot(
    plot_data$data,
    mapping = ggplot2::aes(x = time, y = intensity, color = id, group = trace)
  ) +
    ggplot2::geom_line(linewidth = 0.2, show.legend = FALSE) +
    ggplot2::scale_color_manual(
      values = plot_data$color_values,
      na.value = "#767676"
    ) +
    ggplot2::xlim(xlim) +
    ggplot2::ylim(ylim) +
    ggplot2::xlab("Time [min]") +
    ggplot2::ylab("Intensity") +
    ggplot2::theme_minimal() +
    theme_sapid_bold()

  ensure_dir(dirname(output))
  ggplot2::ggsave(
    filename = output,
    plot = plot,
    width = 16,
    height = 12
  )
  output
}

#' Prepare mirrored chromatogram traces and cluster color mapping
#'
#' Validates axis limits, file indices, and group table; loads and
#' baseline-corrects the selected `.mzML` chromatogram objects via `cascade`;
#' negates fraction intensities for mirrored display; and maps each fraction
#' identifier to its NMR cluster color.
#'
#' @param input_dir Directory containing `.mzML` files.
#' @param input_groups Optional path or `data.frame` of sample cluster groups.
#' @param raw_index Integer index vector of raw extract `.mzML` files.
#' @param fractions_indices Integer index vector of fraction `.mzML` files.
#' @param xlim Finite length-2 retention time range in minutes.
#' @param ylim Finite length-2 mirrored intensity axis limits.
#'
#' @return List with `data` (`data.frame` of trace points) and `color_values`
#'   (named character vector mapping fraction IDs to cluster colors).
#' @noRd
prepare_chromatograms_plot_data <- function(
  input_dir = "./data/20210619",
  input_groups = NULL,
  raw_index = 7,
  fractions_indices = 12:65,
  xlim = c(2, 25),
  ylim = c(-32, 32)
) {
  if (!is_finite_range2(xlim)) {
    stop(
      "'xlim' must be a finite length-2 numeric vector with min <= max.",
      call. = FALSE
    )
  }
  if (!is_finite_range2(ylim)) {
    stop(
      "'ylim' must be a finite length-2 numeric vector with min <= max.",
      call. = FALSE
    )
  }
  table_groups <- load_dataset_or_file(input_groups, "groups")
  check_required_cols(
    table_groups,
    c("rowname", "group"),
    "plot_chromatograms()"
  )

  files <- list.files(
    path = input_dir,
    pattern = "\\.mzML$",
    full.names = TRUE
  )
  if (length(files) == 0L) {
    stop("No .mzML files found in input_dir: ", input_dir, call. = FALSE)
  }
  raw_index <- check_file_indices(raw_index, length(files), "raw_index")
  fractions_indices <- check_file_indices(
    fractions_indices,
    length(files),
    "fractions_indices"
  )

  extract_chromatogram_df <- function(file) {
    chrom_loaded <- .cascade_load_chromatograms(file)
    if (length(chrom_loaded) < 3L) {
      stop(
        "plot_chromatograms(): expected at least 3 chromatogram objects in '",
        basename(file),
        "'.",
        call. = FALSE
      )
    }
    preprocessed <- .cascade_preprocess_chromatograms(
      list = list(chrom_loaded[[3L]]),
      name = basename(file)
    )
    baselined <- as.data.frame(
      preprocessed$chromatograms_baselined[[1L]],
      stringsAsFactors = FALSE
    )
    if ("rtime" %in% names(baselined) && !"time" %in% names(baselined)) {
      names(baselined)[names(baselined) == "rtime"] <- "time"
    }
    out <- unique(baselined[, c("time", "intensity"), drop = FALSE])
    out$id <- file
    out
  }

  data_raw <- as.data.frame(
    data.table::rbindlist(lapply(seq_along(raw_index), function(i) {
      out <- extract_chromatogram_df(files[raw_index[[i]]])
      out$trace <- paste0("raw_", i)
      out
    })),
    stringsAsFactors = FALSE
  )
  data_fractions <- as.data.frame(
    data.table::rbindlist(lapply(seq_along(fractions_indices), function(i) {
      out <- extract_chromatogram_df(files[fractions_indices[[i]]])
      out$trace <- paste0("frac_", i)
      out
    })),
    stringsAsFactors = FALSE
  )
  data_fractions$intensity <- -1 * data_fractions$intensity

  data_full <- rbind(data_raw, data_fractions)
  data_full$id <- as.character(extract_fraction_number(data_full$id))

  groups_lookup <- data.frame(
    id = as.character(table_groups$rowname),
    group = as.character(table_groups$group),
    stringsAsFactors = FALSE
  )
  data_full <- merge(data_full, groups_lookup, by = "id", all.x = TRUE)

  id_group_pairs <- unique(data_full[, c("id", "group"), drop = FALSE])
  color_values <- stats::setNames(id_group_pairs$group, id_group_pairs$id)

  list(data = data_full, color_values = color_values)
}
