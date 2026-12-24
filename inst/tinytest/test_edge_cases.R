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
prepare_taste_intensities_df <- get("prepare_taste_intensities_df", envir = ns)
prepare_ion_intensities_df <- get("prepare_ion_intensities_df", envir = ns)
build_fraction_windows <- get("build_fraction_windows", envir = ns)
prepare_chasselas <- get("prepare_chasselas", envir = ns)
prepare_concentration <- get("prepare_concentration", envir = ns)
correlate_ion_taste_intensities <- get(
  "correlate_ion_taste_intensities",
  envir = ns
)
plot_correlations <- get("plot_correlations", envir = ns)
select_top_positive_correlations <- get(
  "select_top_positive_correlations",
  envir = ns
)
cluster_nmr <- get("cluster_nmr", envir = ns)
merge_nmr_peaks <- get("merge_nmr_peaks", envir = ns)
build_nmr_peak_matrix <- get("build_nmr_peak_matrix", envir = ns)
cluster_nmr_matrix <- get("cluster_nmr_matrix", envir = ns)
geom_sigmoid <- get("geom_sigmoid", envir = ns)
sigmoid <- get("sigmoid", envir = ns)
stat_sigmoid <- get("StatSigmoid", envir = ns)
is_numeric_string <- get("is_numeric_string", envir = ns)
order_numeric_labels <- get("order_numeric_labels", envir = ns)

# 1. prepare_taste_intensities_df: all-zero and all-NA intensity inputs
mk_tastes <- function(vals) {
  data.frame(
    fraction = c("fraction_1", "fraction_1", "fraction_2", "fraction_2"),
    session = "session_01",
    jury = rep(c("jury_01", "jury_02"), 2L),
    taste_original = "AMER",
    taste_harmonized = "BITTER",
    value = vals,
    stringsAsFactors = FALSE
  )
}

res_zero <- capture_warnings(
  prepare_taste_intensities_df(
    mk_tastes(c(0, 0, 0, 0)),
    min_jury = 2L,
    imputation_factor = 0.5
  )
)
expect_true(any(grepl("baseline set to 0", res_zero$warnings)))
expect_identical(res_zero$value$intensity_taste, c(0, 0))
expect_true(all(is.finite(res_zero$value$intensity_taste)))

res_na <- capture_warnings(
  prepare_taste_intensities_df(
    mk_tastes(c(NA_real_, NA_real_, Inf, -Inf)),
    min_jury = 2L,
    imputation_factor = 0.5
  )
)
expect_true(any(grepl("baseline set to 0", res_na$warnings)))
expect_identical(res_na$value$intensity_taste, c(0, 0))

# 2. prepare_ion_intensities_df: non-finite values, single fraction, 0 rows, rle equivalence
ions_inf <- data.frame(
  id = c(1L, 2L),
  `datafile:s_M_01_01.mzML:area` = c(100, Inf),
  `datafile:s_M_02_01.mzML:area` = c(NaN, 200),
  `datafile:s_M_03_01.mzML:area` = c(300, -Inf),
  check.names = FALSE
)
res_inf <- prepare_ion_intensities_df(
  ions_inf,
  min_width = 2L,
  min_area_ion = 50
)
expect_identical(nrow(res_inf), 0L)

ions_single <- data.frame(
  id = c(1L, 2L),
  `datafile:s_M_05_01.mzML:area` = c(500, 10),
  check.names = FALSE
)
res_single <- prepare_ion_intensities_df(
  ions_single,
  min_width = 1L,
  min_area_ion = 100
)
expect_identical(res_single$fraction, 5L)
expect_identical(res_single$id_ion, 1L)

res_zero_rows <- prepare_ion_intensities_df(
  ions_single[0L, , drop = FALSE],
  min_width = 1L,
  min_area_ion = 1
)
expect_identical(nrow(res_zero_rows), 0L)

# Seeded equivalence check against reference row-wise rle()
set.seed(42L)
n_r <- 12L
n_c <- 7L
rand_mat <- matrix(
  ifelse(stats::runif(n_r * n_c) > 0.35, stats::runif(n_r * n_c, 10, 500), NA),
  nrow = n_r,
  ncol = n_c
)
ions_rand <- as.data.frame(
  c(
    list(id = seq_len(n_r)),
    stats::setNames(
      lapply(seq_len(n_c), function(j) rand_mat[, j]),
      sprintf("datafile:s_M_%02d_01.mzML:area", seq_len(n_c))
    )
  ),
  check.names = FALSE
)
got_rand <- prepare_ion_intensities_df(
  ions_rand,
  min_width = 3L,
  min_area_ion = 100
)
ref_mask <- matrix(FALSE, nrow = n_r, ncol = n_c)
for (i in seq_len(n_r)) {
  valid_i <- is.finite(rand_mat[i, ]) &
    (rand_mat[i, ] > 0) &
    (rand_mat[i, ] >= 100)
  rv <- rle(valid_i)
  rc <- rep(rv$lengths * rv$values, rv$lengths)
  ref_mask[i, ] <- (rc >= 3L) & valid_i
}
w_ref <- which(ref_mask, arr.ind = TRUE)
ref_df <- data.frame(
  fraction = w_ref[, 2L],
  id_ion = w_ref[, 1L],
  intensity_ion = rand_mat[ref_mask],
  stringsAsFactors = FALSE
)
ref_df <- ref_df[order(ref_df$fraction), , drop = FALSE]
rownames(got_rand) <- NULL
rownames(ref_df) <- NULL
expect_identical(got_rand, ref_df)

# Contiguous integer adjacency and strict positivity:
# - Missing fraction 3 breaks a run across fractions 1, 2, 4, 5
# - Zero intensity does not satisfy min_area_ion = 0
ions_gap <- data.frame(
  id = c(1L, 2L),
  `datafile:s_M_01_01.mzML:area` = c(100, 0),
  `datafile:s_M_02_01.mzML:area` = c(200, 0),
  `datafile:s_M_04_01.mzML:area` = c(300, 100),
  `datafile:s_M_05_01.mzML:area` = c(400, 200),
  check.names = FALSE
)
res_gap_w3 <- prepare_ion_intensities_df(
  ions_gap,
  min_width = 3L,
  min_area_ion = 0
)
expect_identical(nrow(res_gap_w3), 0L)
res_gap_w2 <- prepare_ion_intensities_df(
  ions_gap,
  min_width = 2L,
  min_area_ion = 0
)
expect_identical(res_gap_w2$fraction, c(1L, 2L, 4L, 4L, 5L, 5L))
expect_identical(res_gap_w2$id_ion, c(1L, 1L, 1L, 2L, 1L, 2L))

# build_fraction_windows() only emits contiguous integer windows
expect_identical(
  build_fraction_windows(c(5L, 1L, 2L, 2L, 4L), widths = 2:3),
  list(c(1L, 2L), c(4L, 5L))
)

# 3. correlate_ion_taste_intensities: zero-variance taste, all-zero/non-finite ions, arg errors
withr::with_tempdir({
  ions_ok <- data.frame(
    id = 1:2,
    `datafile:s_M_01_01.mzML:area` = c(10, 0),
    `datafile:s_M_02_01.mzML:area` = c(20, 0),
    `datafile:s_M_03_01.mzML:area` = c(30, 0),
    check.names = FALSE
  )
  tastes_const <- data.frame(
    fraction = rep(paste0("fraction_", 1:3), each = 2L),
    session = "session_01",
    jury = rep(c("jury_01", "jury_02"), 3L),
    taste_original = "AMER",
    taste_harmonized = "BITTER",
    value = rep(4, 6L),
    stringsAsFactors = FALSE
  )
  out_zv <- file.path(getwd(), "zv.tsv")
  res_zv <- capture_warnings(
    correlate_ion_taste_intensities(
      input_ions = ions_ok,
      input_tastes = tastes_const,
      output = out_zv,
      min_jury = 2L,
      min_area_ion = 0,
      widths = 3L
    )
  )
  expect_true(any(grepl("All values in x or y are identical", res_zv$warnings)))
  zv_df <- utils::read.delim(out_zv, stringsAsFactors = FALSE)
  expect_identical(nrow(zv_df), 0L)

  expect_error(
    correlate_ion_taste_intensities(
      ions_ok,
      tastes_const,
      out_zv,
      widths = integer(0)
    ),
    "widths"
  )
  expect_error(
    correlate_ion_taste_intensities(ions_ok, tastes_const, out_zv, widths = 1L),
    "widths"
  )
  expect_error(
    correlate_ion_taste_intensities(
      ions_ok,
      tastes_const,
      out_zv,
      widths = 2.5
    ),
    "widths"
  )
  expect_error(
    correlate_ion_taste_intensities(
      ions_ok,
      tastes_const,
      out_zv,
      min_jury = 0L
    ),
    "min_jury"
  )
  expect_error(
    correlate_ion_taste_intensities(
      ions_ok,
      tastes_const,
      out_zv,
      imputation_factor = -1
    ),
    "imputation_factor"
  )
  expect_error(
    correlate_ion_taste_intensities(
      ions_ok,
      tastes_const,
      out_zv,
      min_area_ion = NA_real_
    ),
    "min_area_ion"
  )
})

# 4. NMR clustering helpers and upfront validation
expect_identical(merge_nmr_peaks(numeric(0), 0.01), numeric(0))
expect_identical(merge_nmr_peaks(c(NA_real_, Inf, 3.5), 0.01), 3.5)
expect_equal(
  merge_nmr_peaks(c(1.000, 1.004, 2.000), 0.01),
  c(1.002, 2.000),
  tolerance = 1e-12
)
expect_equal(
  merge_nmr_peaks(c(1.000, 1.006, 2.000), 0.01),
  c(1.003, 2.000),
  tolerance = 1e-12
)
expect_equal(
  merge_nmr_peaks(c(1.000, 1.010, 1.021), 0.01),
  c(1.005, 1.021),
  tolerance = 1e-12
)
# A run of closely spaced peaks must not collapse into one integration window
dense_ppm <- seq(1, 1.05, by = 0.005)
dense_gap <- vapply(
  dense_ppm,
  function(p) min(abs(merge_nmr_peaks(dense_ppm, 0.01) - p)),
  numeric(1L)
)
expect_true(all(dense_gap <= 0.005 + 1e-12))
expect_equal(
  merge_nmr_peaks(c(1.000, 1.004, 2.000), 0),
  c(1.000, 1.004, 2.000),
  tolerance = 1e-12
)

meta_only_excl <- data.frame(
  NMRExperiment = c("proton_17", "proton_18"),
  ppm_2.55 = c(10, 20),
  note = c("a", "b"),
  stringsAsFactors = FALSE
)
expect_error(
  build_nmr_peak_matrix(meta_only_excl, list(c(2.5, 2.6)), area_min = 0),
  "No NMR peak bins remain"
)

meta_mixed <- data.frame(
  NMRExperiment = c("proton_17", "proton_18", "proton_19"),
  sample_idx = 1:3,
  ppm_1.2 = c(-5, NA_real_, 9),
  ppm_4.5 = c(Inf, 16, 0),
  stringsAsFactors = FALSE
)
pmat <- build_nmr_peak_matrix(meta_mixed, list(c(2.5, 2.6)), area_min = 0)
expect_identical(rownames(pmat), c("17", "18", "19"))
expect_identical(ncol(pmat), 2L)
expect_equal(unname(pmat["17", ]), c(0, 0), tolerance = 1e-12)
expect_equal(unname(pmat["18", ]), c(0, 4), tolerance = 1e-12)
expect_equal(unname(pmat["19", ]), c(3, 0), tolerance = 1e-12)
# Every excluded range is applied
expect_identical(
  colnames(build_nmr_peak_matrix(
    meta_mixed,
    list(c(1, 2), c(2.5, 2.6)),
    area_min = 0
  )),
  "ppm_4.5"
)

expect_error(
  cluster_nmr_matrix(
    pmat[1L, , drop = FALSE],
    k = 1L,
    dist_method = "euclidean"
  ),
  "At least 2 fraction spectra"
)
expect_error(
  cluster_nmr_matrix(pmat, k = 5L, dist_method = "euclidean"),
  "exceeds number of fraction spectra"
)
clust_k1 <- cluster_nmr_matrix(pmat, k = 1L, dist_method = "euclidean")
expect_identical(length(unique(clust_k1$groups$group)), 1L)

zero_mat <- matrix(
  0,
  nrow = 3L,
  ncol = 2L,
  dimnames = list(c("17", "18", "19"), c("a", "b"))
)
clust_zero_euc <- cluster_nmr_matrix(
  zero_mat,
  k = 2L,
  dist_method = "euclidean"
)
expect_identical(nrow(clust_zero_euc$groups), 3L)
expect_error(
  cluster_nmr_matrix(zero_mat, k = 2L, dist_method = "canberra"),
  "Non-finite distances"
)

expect_error(cluster_nmr(k = 0), "positive integer")
expect_error(cluster_nmr(ppm_min = 5, ppm_max = 5), "ppm_min")
expect_error(cluster_nmr(range_exclude_area = c(3, 2)), "range_exclude_area")
expect_error(
  cluster_nmr(range_exclude_area = list(c(2, 3), c(4, 3))),
  "range_exclude_area"
)

# 5. plot_correlations() empty-input guards and fraction-count tie-breaking
withr::with_tempdir({
  empty_corr <- file.path(getwd(), "empty_corr.tsv")
  write_tsv(
    data.frame(
      id_ion = integer(0),
      id_taste = character(0),
      fractions = character(0),
      correlation = numeric(0),
      p_value = numeric(0),
      p_adjusted = numeric(0),
      method = character(0)
    ),
    empty_corr
  )
  expect_error(
    plot_correlations(input_correlations = empty_corr),
    "Input correlation table is empty"
  )

  corr_one <- file.path(getwd(), "one_corr.tsv")
  write_tsv(
    data.frame(
      id_ion = 101L,
      id_taste = "BITTER",
      fractions = "1 2 3",
      correlation = 0.99,
      p_value = 0.001,
      p_adjusted = 0.01,
      method = "kendall"
    ),
    corr_one
  )
  ions_low <- file.path(getwd(), "ions_low.csv")
  write_csv_plain(
    data.frame(
      id = 101L,
      `datafile:s_M_01_01.mzML:area` = 1,
      check.names = FALSE
    ),
    ions_low
  )
  expect_error(
    plot_correlations(
      input_correlations = corr_one,
      input_ions = ions_low,
      min_area_ion = 1000,
      widths = 2:3
    ),
    "No ion features passed"
  )
  expect_error(
    plot_correlations(input_correlations = corr_one, ylim_vals = c(10, 5)),
    "ylim_vals"
  )
  expect_error(
    plot_correlations(input_correlations = corr_one, taste_scales = c(300)),
    "taste_scales"
  )
  expect_error(
    plot_correlations(
      input_correlations = corr_one,
      taste_scales = c(BITTER = -1)
    ),
    "taste_scales"
  )
  expect_error(
    plot_correlations(input_correlations = corr_one, target_class = ""),
    "target_class"
  )
  expect_error(
    plot_correlations(input_correlations = corr_one, target_taste = NA),
    "target_taste"
  )
  expect_error(prepare_chasselas(input_dir = NULL), "input_dir")
  expect_error(prepare_concentration(input_xlsx = NULL), "input_xlsx")
})

# Tie-breaking uses true window count (5 fractions) rather than string nchar
cand_tie <- data.frame(feature_id = 1L, score_final = NA_real_)
corr_tie <- data.frame(
  id_ion = c(1L, 1L),
  id_taste = c("BITTER", "BITTER"),
  fractions = c("68 69 70 71", "1 2 3 4 5"),
  correlation = c(0.99, 0.99),
  p_adjusted = c(0.01, 0.01),
  stringsAsFactors = FALSE
)
res_tie <- select_top_positive_correlations(
  corr_tie,
  cand_tie,
  min_corr = 0.5,
  min_confidence = 0.45
)
expect_identical(sort(res_tie$fraction), 1:5)

# 6. geom_sigmoid() and sigmoid() edge geometry and validation
vert <- sigmoid(3, 3, 0, 10, n = 2L, direction = "x")
expect_identical(vert$x, c(3, 3))
expect_equal(vert$y, c(0, 10), tolerance = 1e-12)

horiz <- sigmoid(10, 0, 4, 4, n = 5L, direction = "y")
expect_identical(horiz$y, seq(4, 4, length.out = 5L))
expect_true(all(diff(horiz$x) < 0))

pt <- sigmoid(2, 2, 5, 5, n = 3L)
expect_identical(pt$x, c(2, 2, 2))
expect_identical(pt$y, c(5, 5, 5))

expect_error(sigmoid(NA_real_, 1, 0, 1), "x_from")
expect_error(sigmoid(0, Inf, 0, 1), "x_to")
expect_error(sigmoid(0, 1, NaN, 1), "y_from")
expect_error(sigmoid(0, 1, 0, c(1, 2)), "y_to")
expect_error(sigmoid(0, 1, 0, 1, smooth = Inf), "smooth")
expect_error(sigmoid(0, 1, 0, 1, n = 2.5), "n")
expect_error(sigmoid(0, 1, 0, 1, n = Inf), "n")

empty_setup <- stat_sigmoid$setup_data(
  data.frame(PANEL = integer(0), x = numeric(0), y = numeric(0)),
  list()
)
expect_identical(empty_setup$group, integer(0))

# 7. is_numeric_string() and order_numeric_labels() without warnings
expect_identical(
  is_numeric_string(c(" 10 ", "-3.5", "1e-4", ".25", "abc", "", NA_character_)),
  c(TRUE, TRUE, TRUE, TRUE, FALSE, FALSE, FALSE)
)
expect_identical(
  as.character(order_numeric_labels(c("10", "2", "-1"))),
  c("10", "2", "-1")
)
expect_identical(
  levels(order_numeric_labels(c("10", "2", "-1"))),
  c("-1", "2", "10")
)
expect_identical(order_numeric_labels(c("10", "x")), c("10", "x"))
expect_identical(order_numeric_labels(character(0)), character(0))

# 8. .onAttach guard paths and deduplicate_confident_candidates RT/score edge cases
on_attach <- get(".onAttach", envir = ns)
expect_true(is.null(on_attach(1L, "sapid")))
expect_true(is.null(on_attach(tempfile("missing_lib_"), "sapid")))

dedup_cands <- get("deduplicate_confident_candidates", envir = ns)
ion_int_toy <- data.frame(
  id_ion = c(1L, 2L),
  intensity_ion = c(100, 200),
  stringsAsFactors = FALSE
)
cand_frt <- data.frame(
  feature_id = c(1L, 2L),
  inchikey_2D = c("IK1", "IK1"),
  feature_rt = c(1.0, 5.0),
  stringsAsFactors = FALSE
)
res_frt <- dedup_cands(cand_frt, ion_int_toy, rt_window = 0.5)
expect_identical(nrow(res_frt), 2L)

res_nowin <- dedup_cands(cand_frt, ion_int_toy, rt_window = 0)
expect_identical(res_nowin$feature_id, 2L)

cand_nort <- data.frame(
  feature_id = c(1L, 2L),
  inchikey_2D = c("IK1", "IK1"),
  stringsAsFactors = FALSE
)
w_nort <- capture_warnings(dedup_cands(cand_nort, ion_int_toy, rt_window = 0.5))
expect_true(any(grepl("No 'rt' or 'feature_rt'", w_nort$warnings)))
expect_identical(w_nort$value$feature_id, 2L)

# select_top_positive_correlations: taste with all-NA score_mixed dropped when another taste has scores
corr_mixed <- data.frame(
  id_ion = c(1L, 2L),
  id_taste = c("BITTER", "SOUR"),
  fractions = c("1 2 3 4", "1 2 3 4"),
  correlation = c(0.95, 0.90),
  p_adjusted = c(0.01, 0.01),
  stringsAsFactors = FALSE
)
cand_mixed <- data.frame(
  feature_id = c(1L, 2L),
  score_final = c(0.8, NA_real_),
  stringsAsFactors = FALSE
)
res_mixed <- select_top_positive_correlations(
  corr_mixed,
  cand_mixed,
  min_corr = 0.5,
  min_confidence = 0.45
)
expect_true(all(res_mixed$id_taste == "BITTER"))
