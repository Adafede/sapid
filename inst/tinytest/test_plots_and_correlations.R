library(tinytest)
source(
  if (file.exists("helpers.R")) {
    "helpers.R"
  } else {
    file.path("inst", "tinytest", "helpers.R")
  },
  local = TRUE
)

ns <- asNamespace("sapid")
plot_chasselas_modulation <- get("plot_chasselas_modulation", envir = ns)
plot_chasselas_variation <- get("plot_chasselas_variation", envir = ns)
plot_concentration <- get("plot_concentration", envir = ns)
plot_descriptors_network <- get("plot_descriptors_network", envir = ns)
plot_matrices <- get("plot_matrices", envir = ns)
plot_informed_tasting <- get("plot_informed_tasting", envir = ns)
correlate_ion_taste_intensities <- get(
  "correlate_ion_taste_intensities",
  envir = ns
)

withr::with_tempdir({
  tmp_dir <- getwd()

  out_mod <- file.path(tmp_dir, "modulation.pdf")
  ret_mod <- plot_chasselas_modulation(output = out_mod)
  expect_identical(ret_mod, out_mod)
  expect_valid_pdf(out_mod)

  out_var_jury <- file.path(tmp_dir, "variation_jury.pdf")
  out_var_session <- file.path(tmp_dir, "variation_session.pdf")
  ret_var <- plot_chasselas_variation(
    output_jury = out_var_jury,
    output_session = out_var_session
  )
  expect_identical(ret_var$jury, out_var_jury)
  expect_identical(ret_var$session, out_var_session)
  expect_valid_pdf(out_var_jury)
  expect_valid_pdf(out_var_session)

  out_conc <- file.path(tmp_dir, "concentration.pdf")
  ret_conc <- plot_concentration(output = out_conc)
  expect_identical(ret_conc, out_conc)
  expect_valid_pdf(out_conc)

  # Regression check: character concentrations + NA values + no leaked Rplots.pdf
  data(concentration_afc, package = "sapid")
  conc_char <- as.data.frame(concentration_afc)
  conc_char$concentration <- as.character(conc_char$concentration)
  conc_char$value[1:2] <- NA_real_
  out_conc_char <- file.path(tmp_dir, "concentration_char.pdf")
  ret_conc_char <- plot_concentration(input = conc_char, output = out_conc_char)
  expect_identical(ret_conc_char, out_conc_char)
  expect_valid_pdf(out_conc_char)
  expect_false(any(grepl("^Rplots", list.files(tmp_dir))))

  out_network <- file.path(tmp_dir, "network.pdf")
  ret_network <- plot_descriptors_network(output = out_network)
  expect_true(!is.null(ret_network))
  expect_valid_pdf(out_network)

  out_matrices <- file.path(tmp_dir, "matrices.pdf")
  ret_matrices <- plot_matrices(output = out_matrices)
  expect_true(!is.null(ret_matrices))
  expect_valid_pdf(out_matrices)

  # Both panels of plot_matrices() share identical fill limits even when raw
  # and harmonized subsets span different value ranges.
  trace_env <- new.env(parent = emptyenv())
  trace_env$panels <- NULL
  on.exit(
    try(untrace(ggpubr::ggarrange), silent = TRUE),
    add = TRUE
  )
  trace(
    ggpubr::ggarrange,
    tracer = bquote(
      base::assign("panels", list(...)[1:2], envir = .(trace_env))
    ),
    print = FALSE
  )
  mat_df <- data.frame(
    fraction = c("fraction_1", "fraction_1", "fraction_2"),
    jury = c("jury_1", "jury_1", "jury_2"),
    taste_original = c("AMER", "AUTRE", "AUTRE"),
    taste_harmonized = c("BITTER", "BITTER", "BITTER"),
    value = c(2, 10, 5),
    stringsAsFactors = FALSE
  )
  plot_matrices(input = mat_df, output = file.path(tmp_dir, "matrices_lim.pdf"))
  untrace(ggpubr::ggarrange)
  captured_panels <- trace_env$panels
  expect_equal(captured_panels[[1L]]$scales$get_scales("fill")$limits, c(2, 10))
  expect_equal(captured_panels[[2L]]$scales$get_scales("fill")$limits, c(2, 10))
  mat_na <- mat_df
  mat_na$value <- NA_real_
  plot_matrices(input = mat_na, output = file.path(tmp_dir, "matrices_na.pdf"))
  expect_valid_pdf(file.path(tmp_dir, "matrices_na.pdf"))

  data(fractions, package = "sapid")
  data(concentration_afc, package = "sapid")
  data(profiles, package = "sapid")

  consistent_prof <- get("load_consistent_profiles", envir = ns)(
    profiles,
    min_jury = 2L
  )
  expect_identical(nrow(consistent_prof), 1535L)
  expect_identical(
    names(consistent_prof),
    c(
      "fraction",
      "session",
      "jury",
      "taste_original",
      "taste",
      "value",
      "sum",
      "sum_taste",
      "group"
    )
  )
  expect_false(anyNA(consistent_prof$taste))

  fractions_path <- file.path(tmp_dir, "fractions.tsv")
  concentration_path <- file.path(tmp_dir, "concentration_afc.tsv")
  profiles_path <- file.path(tmp_dir, "profiles.tsv")
  utils::write.table(
    x = as.data.frame(fractions),
    file = fractions_path,
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )
  utils::write.table(
    x = as.data.frame(concentration_afc),
    file = concentration_path,
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )
  utils::write.table(
    x = as.data.frame(profiles),
    file = profiles_path,
    sep = "\t",
    row.names = FALSE,
    quote = FALSE
  )

  out_informed <- file.path(tmp_dir, "informed.pdf")
  ret_informed <- plot_informed_tasting(
    file_fractions_mass = fractions_path,
    file_taste_raw = concentration_path,
    file_taste_informed = profiles_path,
    output = out_informed,
    min_panelists = 2L
  )
  expect_identical(ret_informed, out_informed)
  expect_valid_pdf(out_informed)

  ions <- data.frame(id = c(101L, 102L), rt = c(1, 2), mz = c(100.1, 200.2))
  for (fraction in 32:38) {
    ions[[sprintf(
      "datafile:210619_AR_%02d_M_%d_01.mzML:area",
      fraction - 20,
      fraction
    )]] <-
      c(fraction * 100, fraction * 120)
  }
  ions_path <- file.path(tmp_dir, "ions.csv")
  utils::write.table(
    ions,
    ions_path,
    sep = ",",
    row.names = FALSE,
    quote = FALSE
  )

  corr_path <- file.path(tmp_dir, "correlations.tsv")
  ret_corr <- correlate_ion_taste_intensities(
    input_ions = ions_path,
    output = corr_path,
    min_jury = 1L,
    min_area_ion = 1L,
    widths = 2:3
  )
  expect_identical(ret_corr, corr_path)
  expect_true(file.exists(corr_path))

  corr <- utils::read.delim(corr_path, check.names = FALSE)
  expect_true(nrow(corr) > 0)
  expect_identical(
    names(corr),
    c(
      "id_ion",
      "id_taste",
      "fractions",
      "correlation",
      "p_value",
      "p_adjusted",
      "method"
    )
  )
  expect_true(all(corr$method %in% c("kendall", "pearson")))
  expect_false(any(grepl("^Rplots", list.files(tmp_dir))))
})

# Session labels agree with the fraction ranges stored in `profiles`.
data(profiles, package = "sapid")
labels_ns <- get("session_fraction_labels", envir = asNamespace("sapid"))
frac_num <- as.integer(sub("fraction_", "", profiles$fraction, fixed = TRUE))
ranges <- tapply(frac_num, profiles$session, function(f) {
  sprintf("Fractions %d-%d", min(f), max(f))
})
expect_identical(labels_ns[names(ranges)], c(ranges))

# p_adjust accepts stats::p.adjust methods and rejects others.
withr::with_tempdir({
  expect_identical(
    plot_chasselas_modulation(output = "bh.pdf", p_adjust = "none"),
    "bh.pdf"
  )
  expect_error(
    plot_chasselas_modulation(output = "x.pdf", p_adjust = "bogus"),
    "should be one of"
  )
})

# plot_informed_tasting(): unknown classical concentration fails loudly
expect_error(
  plot_informed_tasting(
    output = tempfile(fileext = ".pdf"),
    raw_concentration = 99
  ),
  "No ratings at raw_concentration = 99"
)

# The iridoid panel is drawn on the 0-10 scale of the ratings by default, and
# its limits zoom without removing points from the regression.
expect_identical(eval(formals(plot_correlations)$ylim_vals), c(0, 10))
scatter <- get("build_correlation_scatter_panel", envir = ns)(
  df = data.frame(ion = 1:4, taste = c(1, 2, 3, 12), fraction = 1:4, id = "a"),
  mapping = ggplot2::aes(x = ion, y = taste),
  facet_var = "id",
  facet_scales = "free_x",
  ncol = 1,
  ylab_txt = "Taste intensity",
  color_scales = NULL,
  theme_extra = NULL,
  ylim_vals = c(0, 10)
)
expect_equal(
  range(ggplot2::layer_data(scatter, 2L)$y),
  range(stats::fitted(stats::lm(c(1, 2, 3, 12) ~ seq_len(4L))))
)
