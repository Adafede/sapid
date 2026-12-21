paired <- c(
  "#a6cee3",
  "#1f78b4",
  "#b2df8a",
  "#33a02c",
  "#fb9a99",
  "#e31a1c",
  "#fdbf6f",
  "#ff7f00",
  "#cab2d6",
  "#6a3d9a",
  "#ffff99",
  "#b15928"
)

# Paul Tol's discrete rainbow (14 colors) plus grey #777777 as a 15th entry
# for overflow groups.
discrete_rainbow_14 <- c(
  "#D1BBD7",
  "#AE76A3",
  "#882E72",
  "#1965B0",
  "#5289C7",
  "#7BAFDE",
  "#4EB265",
  "#90C987",
  "#CAE0AB",
  "#F7F056",
  "#F6C141",
  "#F1932D",
  "#E8601C",
  "#DC050C",
  "#777777"
)

# Even-indexed subset of discrete_rainbow_14 (7 colors) used for 7-group plots.
discrete_rainbow_7 <- discrete_rainbow_14[rep(
  c(FALSE, TRUE),
  length.out = length(discrete_rainbow_14)
)]

taste_palette <- c(
  "OTHER" = "grey90",
  "ACID" = "#882E72",
  "ASTRINGENT" = "#7BAFDE",
  "BITTER" = "#D1BBD7",
  "CARTON" = "#DC050C",
  "FATTY" = "#AE76A3",
  "FRESH" = "#5289C7",
  "METALLIC" = "#E8601C",
  "MOUTHFILLING" = "#4EB265",
  "PUNGENT" = "#F1932D",
  "SALTY" = "#F6C141",
  "SWEET" = "#90C987",
  "UMAMI" = "#CAE0AB",
  "VOLUME" = "#1965B0",
  "WOODY" = "#F7F056"
)

batlow <- c(
  "#011959",
  "#144D62",
  "#3C6D56",
  "#818231",
  "#D29343",
  "#FDAC9C",
  "#FACCFA"
)

scale_fill_batlow <- function(...) {
  ggplot2::scale_fill_gradientn(colours = batlow, ...)
}

scale_color_batlow <- function(...) {
  ggplot2::scale_color_gradientn(colours = batlow, ...)
}

scale_color_concentration <- function() {
  ggplot2::scale_color_gradient2(
    low = "#f7fcf5",
    mid = "#74c476",
    high = "#00441b"
  )
}

theme_sapid_bold <- function(...) {
  ggplot2::theme(
    axis.text = ggplot2::element_text(color = "#767676"),
    axis.title = ggplot2::element_text(color = "#767676"),
    legend.text = ggplot2::element_text(color = "#767676"),
    text = ggplot2::element_text(face = "bold", color = "#767676", size = 20),
    ...
  )
}

theme_sapid_violin <- function(...) {
  ggplot2::theme(
    legend.position = "right",
    title = ggplot2::element_text(face = "bold"),
    strip.text = ggplot2::element_text(face = "bold"),
    axis.title.x = ggplot2::element_blank(),
    axis.text.x = ggplot2::element_blank(),
    axis.ticks = ggplot2::element_blank(),
    ...
  )
}

theme_sapid_bar <- function(...) {
  theme_sapid_bold(
    legend.title = ggplot2::element_text(face = "bold"),
    axis.text.x = ggplot2::element_text(angle = 90, hjust = 1),
    ...
  )
}

format_scaled_number <- function(x, suffixes) {
  vapply(
    x,
    function(v) {
      if (!is.finite(v)) {
        return(as.character(v))
      }
      av <- abs(v)
      if (av >= 1e9) {
        paste0(format(round(v / 1e9, 2), trim = TRUE), suffixes[[3L]])
      } else if (av >= 1e6) {
        paste0(format(round(v / 1e6, 2), trim = TRUE), suffixes[[2L]])
      } else if (av >= 1e3) {
        paste0(format(round(v / 1e3, 2), trim = TRUE), suffixes[[1L]])
      } else {
        format(round(v, 2), trim = TRUE)
      }
    },
    character(1L)
  )
}

label_si_number <- function(x) {
  format_scaled_number(x, c("k", "M", "G"))
}

label_short_scale <- function(x) {
  format_scaled_number(x, c("K", "M", "B"))
}

resolve_discrete_palette <- function(n, base_pal) {
  if (n > length(base_pal)) {
    grDevices::hcl.colors(n, "Dark 3")
  } else {
    base_pal[seq_len(n)]
  }
}
