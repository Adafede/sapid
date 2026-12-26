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
validate_cluster_nmr_args <- get("validate_cluster_nmr_args", envir = ns)
build_nmr_peak_matrix <- get("build_nmr_peak_matrix", envir = ns)
cluster_nmr_matrix <- get("cluster_nmr_matrix", envir = ns)
build_nmr_spectra_plot <- get("build_nmr_spectra_plot", envir = ns)
pratt_wilcox_pvalue <- get("pratt_wilcox_pvalue", envir = ns)
fit_afc_psychometric <- get("fit_afc_psychometric", envir = ns)
harmonize_terms <- get("harmonize_terms", envir = ns)
harmonize_terms_df <- get("harmonize_terms_df", envir = ns)
prepare_concentration <- get("prepare_concentration", envir = ns)
prep_conc <- get("prepare_concentration_plot_data", envir = ns)
load_consistent_profiles <- get("load_consistent_profiles", envir = ns)
prepare_ion_intensities_df <- get("prepare_ion_intensities_df", envir = ns)
prepare_taste_intensities_df <- get("prepare_taste_intensities_df", envir = ns)
correlate_window_for_taste <- get("correlate_window_for_taste", envir = ns)
make_kendall_lut_cache <- get("make_kendall_lut_cache", envir = ns)
load_confident_candidates <- get("load_confident_candidates", envir = ns)
plot_correlations <- get("plot_correlations", envir = ns)
deduplicate_confident_candidates <- get(
  "deduplicate_confident_candidates",
  envir = ns
)
select_bitter_iridoid_correlations <- get(
  "select_bitter_iridoid_correlations",
  envir = ns
)
irid_no_ions <- data.frame(
  fraction = integer(0),
  id_ion = integer(0),
  intensity_ion = numeric(0)
)
build_correlation_profile_data <- get(
  "build_correlation_profile_data",
  envir = ns
)
prep_informed <- get("prepare_informed_tasting_plot_data", envir = ns)
plot_napping <- get("plot_napping", envir = ns)
prep_network <- get("prepare_descriptors_network_plot_data", envir = ns)
plot_descriptors_network <- get("plot_descriptors_network", envir = ns)
prep_mod <- get("prepare_chasselas_modulation_plot_data", envir = ns)
plot_chasselas_modulation <- get("plot_chasselas_modulation", envir = ns)
plot_chasselas_variation <- get("plot_chasselas_variation", envir = ns)
prepare_chemical_profiles <- get("prepare_chemical_profiles", envir = ns)
prepare_profiles_plot_data <- get("prepare_profiles_plot_data", envir = ns)
pivot_cols_long <- get("pivot_cols_long", envir = ns)

# 1. cluster_nmr helpers: validation, clamping, palette extension, leaf order
expect_error(
  validate_cluster_nmr_args(
    2L,
    0.01,
    0,
    10,
    list(c(2, 3)),
    c(0, 1),
    area_min = -1
  ),
  "area_min"
)
expect_error(
  validate_cluster_nmr_args(
    2L,
    0.01,
    0,
    10,
    list(c(2, 3)),
    c(0, 1),
    ylim = c(5, 1)
  ),
  "ylim"
)
expect_error(
  validate_cluster_nmr_args(
    2L,
    0.01,
    0,
    10,
    list(c(2, 3)),
    c(0, 1),
    ylim = c(0, Inf)
  ),
  "ylim"
)

meta_neg <- data.frame(
  NMRExperiment = c("proton_01", "proton_02"),
  ppm_1.0 = c(-5, 4),
  ppm_3.0 = c(9, 16),
  stringsAsFactors = FALSE
)
pmat_neg <- build_nmr_peak_matrix(meta_neg, list(c(2.5, 2.6)), area_min = -10)
expect_true(all(is.finite(pmat_neg)))
expect_equal(unname(pmat_neg[1L, 1L]), 0)
expect_equal(unname(pmat_neg[1L, 2L]), 3)

mat_13 <- diag(13)
rownames(mat_13) <- as.character(seq_len(13))
clust_13 <- cluster_nmr_matrix(mat_13, k = 13L, dist_method = "euclidean")
expect_identical(length(unique(clust_13$groups$group)), 13L)

if (requireNamespace("AlpsNMR", quietly = TRUE)) {
  groups_3 <- data.frame(
    rowname = c("1", "2", "3"),
    group = c("#111111", "#222222", "#333333"),
    stringsAsFactors = FALSE
  )
  leaf_ord <- c("3", "1", "2")
  fake_nmr <- structure(
    list(
      axis = c(1.0, 2.0),
      data_1r = matrix(c(1, 2, 3, 4, 5, 6), nrow = 3, byrow = TRUE),
      metadata = list(
        simple = data.frame(
          NMRExperiment = c("proton_1", "proton_2", "proton_3"),
          stringsAsFactors = FALSE
        )
      )
    ),
    class = "nmr_dataset_1D"
  )
  p_nmr <- build_nmr_spectra_plot(
    fake_nmr,
    groups_3,
    ppm_min = 0,
    ppm_max = 3,
    ylim = c(0, 10),
    leaf_order = leaf_ord
  )
  expect_identical(levels(p_nmr$data$rowname), rev(leaf_ord))
  p_nmr_default <- build_nmr_spectra_plot(
    fake_nmr,
    groups_3,
    ppm_min = 0,
    ppm_max = 3,
    ylim = c(0, 10),
    leaf_order = NULL
  )
  expect_identical(
    levels(p_nmr_default$data$rowname),
    c("3", "2", "1")
  )
  # A flat spectrum stays flat when 0.001 ppm bins hold unequal point counts
  flat_axis <- seq(1, 1.02, by = 0.0003)
  flat_nmr <- fake_nmr
  flat_nmr$axis <- flat_axis
  flat_nmr$data_1r <- matrix(1, nrow = 3, ncol = length(flat_axis))
  p_flat <- build_nmr_spectra_plot(
    flat_nmr,
    groups_3,
    ppm_min = 0,
    ppm_max = 3,
    ylim = c(0, 10)
  )
  expect_identical(length(unique(p_flat$data$value)), 1L)
  expect_equal(sort(unique(p_flat$data$name)), seq(1, 1.02, by = 0.001))
}

# The default exclusions cover, on both sides, the residual DMSO-d6 multiplet
# and water, centered at 2.51 and 3.34 ppm in the study spectra
excluded <- eval(formals(cluster_nmr)$range_exclude_area)
for (signal in list(c(2.47, 2.54), c(3.30, 3.38))) {
  expect_true(any(vapply(
    excluded,
    function(r) r[1L] <= signal[1L] && r[2L] >= signal[2L],
    logical(1L)
  )))
}

# 2. utils_stats: validation and Cholesky PD check
expect_error(
  fit_afc_psychometric(c(1, 2), c(1, 1), c(2, 2), lambda = -0.1),
  "lambda"
)
expect_error(
  fit_afc_psychometric(c(1, 2), c(1, 1), c(2, 2), n_grid = 1L),
  "n_grid"
)
expect_error(
  fit_afc_psychometric(c(1, 2), c(1, 1), c(2, 2), m = Inf),
  "m"
)
fit_inf <- fit_afc_psychometric(
  conc = c(Inf, 0.2, 1, 5),
  k = c(1, 2, 6, 9),
  n = c(10, 10, 10, 10),
  m = 3L
)
expect_true(is.finite(fit_inf$ec50))

# 3. harmonize_terms: lowercase dictionary patterns & NA_<intensity> prevention
dict_lc <- data.frame(
  original = c("amer", "a+b"),
  translated = c("BITTER", "PLUS"),
  stringsAsFactors = FALSE
)
expect_identical(
  harmonize_terms(dict_lc, c("AMER", "amertume"), mode = "word"),
  c("BITTER", "AMERTUME")
)
expect_identical(
  harmonize_terms(dict_lc, c("A+B", "AAB"), mode = "fixed"),
  c("PLUS", "AAB")
)
expect_identical(
  harmonize_terms(dict_lc, c("amertume"), mode = "substring"),
  "BITTERTUME"
)

df_na_int <- data.frame(
  Produit = "17",
  session = "session_01",
  J01 = "inconnu_fort",
  stringsAsFactors = FALSE
)
dict_gen_empty <- data.frame(
  original = "INCONNU",
  translated = NA_character_,
  stringsAsFactors = FALSE
)
dict_nap_pass <- data.frame(
  original = "INCONNU_FORT",
  translated = "INCONNU_FORT",
  stringsAsFactors = FALSE
)
dict_spec_empty <- data.frame(
  original = "INCONNU",
  translated = NA_character_,
  stringsAsFactors = FALSE
)
res_hdf <- harmonize_terms_df(
  df_na_int,
  dict_gen_empty,
  dict_nap_pass,
  dict_spec_empty
)
expect_identical(nrow(res_hdf), 0L)

# 4. prepare_concentration & plot_concentration: sprintf, afc_total == 0, dedup
conc_xlsx <- build_test_xlsx(
  sheets_xml = list(
    "<?xml version=\"1.0\"?><worksheet><sheetData/></worksheet>",
    "<?xml version=\"1.0\"?><worksheet><sheetData/></worksheet>",
    paste0(
      "<?xml version=\"1.0\"?><worksheet><sheetData>",
      "<row r=\"1\"><c r=\"A1\" t=\"inlineStr\"><is><t>concentration</t></is></c>",
      "<c r=\"B1\" t=\"inlineStr\"><is><t>correct.responses</t></is></c>",
      "<c r=\"C1\" t=\"inlineStr\"><is><t>Total.responses</t></is></c></row>",
      "<row r=\"2\"><c r=\"A2\"><v>3.1</v></c><c r=\"B2\"><v>5</v></c><c r=\"C2\"><v>10</v></c></row>",
      "<row r=\"3\"><c r=\"A3\"><v>12.5</v></c><c r=\"B3\"><v>9</v></c><c r=\"C3\"><v>10</v></c></row>",
      "</sheetData></worksheet>"
    ),
    paste0(
      "<?xml version=\"1.0\"?><worksheet><sheetData>",
      "<row r=\"1\"><c r=\"A1\" t=\"inlineStr\"><is><t>judge</t></is></c>",
      "<c r=\"B1\" t=\"inlineStr\"><is><t>concentration</t></is></c>",
      "<c r=\"C1\" t=\"inlineStr\"><is><t>intensity</t></is></c></row>",
      "<row r=\"2\"><c r=\"A2\" t=\"inlineStr\"><is><t>A</t></is></c>",
      "<c r=\"B2\"><v>3.1</v></c><c r=\"C2\"><v>4</v></c></row>",
      "<row r=\"3\"><c r=\"A3\" t=\"inlineStr\"><is><t>A</t></is></c>",
      "<c r=\"B3\"><v>12.5</v></c><c r=\"C3\"><v>8</v></c></row>",
      "</sheetData></worksheet>"
    ),
    paste0(
      "<?xml version=\"1.0\"?><worksheet><sheetData>",
      "<row r=\"1\"><c r=\"A1\" t=\"inlineStr\"><is><t>judge</t></is></c>",
      "<c r=\"B1\" t=\"inlineStr\"><is><t>concentration</t></is></c>",
      "<c r=\"C1\" t=\"inlineStr\"><is><t>attribut_1</t></is></c></row>",
      "<row r=\"2\"><c r=\"A2\" t=\"inlineStr\"><is><t>A</t></is></c>",
      "<c r=\"B2\"><v>3.1</v></c>",
      "<c r=\"C2\" t=\"inlineStr\"><is><t>amer_1</t></is></c></row>",
      "<row r=\"3\"><c r=\"A3\" t=\"inlineStr\"><is><t>A</t></is></c>",
      "<c r=\"B3\"><v>12.5</v></c>",
      "<c r=\"C3\" t=\"inlineStr\"><is><t>amer_2</t></is></c></row>",
      "</sheetData></worksheet>"
    )
  )
)
withr::with_tempdir({
  out_c <- file.path(getwd(), "c.tsv")
  prepare_concentration(input_xlsx = conc_xlsx, output = out_c)
  c_res <- utils::read.delim(
    out_c,
    colClasses = c(concentration = "character"),
    stringsAsFactors = FALSE
  )
  expect_identical(sort(unique(c_res$concentration)), c("12.50", "3.10"))
  expect_false(any(grepl("^ ", c_res$concentration)))
})

conc_edge <- data.frame(
  concentration = c(" 3.10", "3.1", "10.0"),
  jury = c("j1", "j2", "j1"),
  taste = c("amer", "amer", "amer"),
  value = c(5, 7, 8),
  afc_correct = c(2, 2, 5),
  afc_total = c(0, 0, 10),
  stringsAsFactors = FALSE
)
expect_error(
  prep_conc(conc_edge),
  "At least two distinct concentrations"
)
conc_edge2 <- data.frame(
  concentration = c(" 3.10", "3.1", "10.0", "20.0"),
  jury = c("j1", "j2", "j1", "j1"),
  taste = c("amer", "amer", "amer", "amer"),
  value = c(5, 7, 8, 9),
  afc_correct = c(2, 2, 5, 9),
  afc_total = c(10, 10, 10, 10),
  stringsAsFactors = FALSE
)
pd_c <- prep_conc(conc_edge2)
expect_identical(nrow(pd_c$afc_unique), 3L)
expect_false(any(grepl("^ ", as.character(pd_c$counted$conc_facet))))
expect_identical(nrow(pd_c$panel_n), 3L)
expect_identical(
  pd_c$panel_n$label[pd_c$panel_n$concentration == 3.1],
  "2/10"
)
expect_identical(nrow(pd_c$counted), 3L)
expect_equal(pd_c$counted$n[pd_c$counted$conc_num == 3.1], 2)
expect_equal(pd_c$counted$m[pd_c$counted$conc_num == 3.1], 12)
expect_equal(pd_c$counted$value[pd_c$counted$conc_num == 3.1], 6)

# Floating-point serial dilutions keep exact panel counts without "<n>/NA"
conc_dil3 <- data.frame(
  concentration = 10 / 3^(0:5),
  jury = "j1",
  taste = "amer",
  value = 1:6,
  afc_correct = 1:6,
  afc_total = 10L,
  stringsAsFactors = FALSE
)
pd_dil3 <- prep_conc(conc_dil3)
expect_identical(pd_dil3$panel_n$label, rep("1/10", 6L))

conc_seq <- data.frame(
  concentration = seq(0.1, 0.5, by = 0.1),
  jury = "j1",
  taste = "amer",
  value = 1:5,
  afc_correct = 1:5,
  afc_total = 10L,
  stringsAsFactors = FALSE
)
pd_seq <- prep_conc(conc_seq)
expect_identical(pd_seq$panel_n$label, rep("1/10", 5L))

# Factor concentration/value/afc columns parse labels instead of level codes
conc_fac <- data.frame(
  concentration = factor(c("0.1", "1.0", "10.0")),
  jury = factor("j1"),
  taste = factor("amer"),
  value = factor(c("2", "5", "8")),
  afc_correct = factor(c("2", "6", "10")),
  afc_total = factor(c("10", "10", "10")),
  stringsAsFactors = TRUE
)
pd_fac <- prep_conc(conc_fac)
expect_equal(pd_fac$afc_unique$conc_num, c(0.1, 1.0, 10.0))
local({
  out_fac <- tempfile(fileext = ".pdf")
  on.exit(unlink(out_fac), add = TRUE)
  expect_identical(
    plot_concentration(input = conc_fac, output = out_fac),
    out_fac
  )
  expect_true(file.exists(out_fac) && file.info(out_fac)$size > 0)
})

# Distinct concentrations below 0.005 mg/L do not collide on %.2f facet labels
conc_low <- data.frame(
  concentration = c("0.003", "0.004", "0.01"),
  jury = c("j1", "j2", "j1"),
  taste = "amer",
  value = c(2, 4, 8),
  afc_correct = c(2, 3, 5),
  afc_total = 10L,
  stringsAsFactors = FALSE
)
pd_low <- prep_conc(conc_low)
expect_identical(
  levels(pd_low$counted$conc_facet),
  c("0.003 [mg/L]", "0.004 [mg/L]", "0.010 [mg/L]")
)

# A single positive concentration below 0.005 mg/L never formats as 0.00
conc_low_single <- data.frame(
  concentration = c(0.003, 0.01, 0.1),
  jury = "j1",
  taste = "amer",
  value = c(2, 4, 8),
  afc_correct = c(2, 5, 9),
  afc_total = 10L,
  stringsAsFactors = FALSE
)
pd_low_s <- prep_conc(conc_low_single)
expect_identical(
  levels(pd_low_s$counted$conc_facet),
  c("0.003 [mg/L]", "0.010 [mg/L]", "0.100 [mg/L]")
)

# Direct factor calls to fit_afc_psychometric() coerce before filtering
fit_afc <- get("fit_afc_psychometric", envir = asNamespace("sapid"))
expect_true(is.finite(
  fit_afc(
    factor(c("0.1", "1", "10")),
    factor(c("2", "5", "9")),
    factor(c("10", "10", "10"))
  )$ec50
))

# 1-ULP IEEE-754 equivalents (seq vs literal, 0.1+0.2 vs 0.3) group identically
conc_ulp <- data.frame(
  concentration = c(seq(0.1, 0.5, by = 0.1), 0.3),
  jury = paste0("j", 1:6),
  taste = "amer",
  value = 1:6,
  afc_correct = c(1L, 2L, 3L, 4L, 5L, 3L),
  afc_total = 10L,
  stringsAsFactors = FALSE
)
pd_ulp <- prep_conc(conc_ulp)
expect_identical(nrow(pd_ulp$afc_unique), 5L)
expect_identical(nrow(pd_ulp$panel_n), 5L)
expect_identical(nrow(pd_ulp$counted), 5L)
expect_identical(
  pd_ulp$panel_n$label[pd_ulp$panel_n$concentration == 0.3],
  "2/10"
)

conc_ulp_bad <- data.frame(
  concentration = c(0.1 + 0.2, 0.3, 1.0),
  jury = c("j1", "j2", "j1"),
  taste = "amer",
  value = c(5, 5, 9),
  afc_correct = c(2L, 5L, 9L),
  afc_total = 10L,
  stringsAsFactors = FALSE
)
expect_error(prep_conc(conc_ulp_bad), "afc_correct")
conc_zero_tot <- conc_edge2
conc_zero_tot$afc_total[1:2] <- 0
pd_c0 <- prep_conc(conc_zero_tot)
expect_true(is.na(pd_c0$afc_unique$correct_percent[1L]))

# 5. load_consistent_profiles & utils_intensities
prof_dup <- data.frame(
  fraction = rep("fraction_1", 4L),
  session = "session_01",
  jury = c("j1", "j1", "j2", "j2"),
  taste_original = c("a", "a", "b", "b"),
  taste_harmonized = c("BITTER", "BITTER", "ACID", "ACID"),
  value = c(5, 5, 5, 5),
  stringsAsFactors = FALSE
)
prof_dup_full <- rbind(
  prof_dup,
  data.frame(
    fraction = "fraction_1",
    session = "session_01",
    jury = c("j2", "j1"),
    taste_original = c("a", "b"),
    taste_harmonized = c("BITTER", "ACID"),
    value = c(5, 5),
    stringsAsFactors = FALSE
  )
)
withr::with_tempdir({
  p_tsv <- file.path(getwd(), "prof.tsv")
  write_tsv(prof_dup_full, p_tsv)
  res_df <- load_consistent_profiles(prof_dup_full, min_jury = 2L)
  res_file <- load_consistent_profiles(p_tsv, min_jury = 2L)
  expect_identical(res_df, res_file)
  # Tied sum_taste: ACID sorts before BITTER deterministically
  expect_identical(unique(res_df$taste), c("ACID", "BITTER"))
  expect_identical(unique(res_df$group), c(1L, 2L))
})

prof_inf <- unique(prof_dup_full)
prof_inf$value[1L] <- Inf
res_rms_inf <- load_consistent_profiles(
  prof_inf,
  min_jury = 2L,
  normalize_panelists = TRUE
)
expect_identical(sum(is.finite(res_rms_inf$value)), 3L)
expect_identical(sum(is.infinite(res_rms_inf$value)), 1L)

prof_neg <- unique(prof_dup_full)
prof_neg$value[1L] <- -3
res_neg_cap <- capture_warnings(
  prepare_taste_intensities_df(
    prof_neg,
    min_jury = 2L,
    imputation_factor = 0.5
  )
)
expect_identical(length(res_neg_cap$warnings), 0L)
res_neg_imp <- res_neg_cap$value
# Positive values are all 5, so negative rating is imputed to 0.5 * 5 = 2.5
expect_equal(
  res_neg_imp$intensity_taste[res_neg_imp$id_taste == "BITTER"],
  (5 + 2.5) / 2
)

expect_error(
  prepare_ion_intensities_df(
    data.frame(mz = 100, "datafile:a_M_1.mzML:area" = 10, check.names = FALSE),
    min_width = 1L,
    min_area_ion = 0
  ),
  "Column 'id' not found"
)

# 6. correlate_helpers, plot_correlations, plot_correlations_helpers
ion_mat_w <- matrix(
  c(1, 2, 3, 4),
  nrow = 4L,
  ncol = 1L,
  dimnames = list(c("1", "2", "3", "4"), "10")
)
cw_res <- correlate_window_for_taste(
  fractions_list = c(1L, 2L, 3L, 4L),
  taste = "BITTER",
  taste_fracs = c(1L, 2L, 4L),
  taste_vals = c(1, 2, 4),
  fractions = c(1L, 2L, 3L, 4L),
  ion_mat = ion_mat_w,
  row_has_any_ion = rep(TRUE, 4L),
  u_ions = 10L,
  correlation_method = "kendall",
  greiner_kendall = FALSE,
  fdr_scope = "window",
  win_cache = new.env(parent = emptyenv()),
  get_kendall_lut = make_kendall_lut_cache()
)
expect_identical(cw_res$fractions, "1 2 4")

expect_true("species" %in% names(formals(load_confident_candidates)))
expect_identical(
  formals(load_confident_candidates)$species,
  "Swertia chirayita"
)

expect_error(plot_correlations(max_pval = 0), "max_pval")
expect_error(plot_correlations(max_pval = 1.5), "max_pval")
expect_error(plot_correlations(min_corr = 2), "min_corr")
expect_error(plot_correlations(min_confidence = NA_real_), "min_confidence")
expect_error(plot_correlations(min_consistency = Inf), "min_consistency")
expect_error(
  plot_correlations(min_intense_ions_ratio = 1.5),
  "min_intense_ions_ratio"
)
expect_error(plot_correlations(rt_window = -0.1), "rt_window")
expect_error(plot_correlations(mode = "invalid"), "arg")

cand_na_ik <- data.frame(
  feature_id = c(1L, 2L),
  inchikey_2D = c(NA_character_, NA_character_),
  rt = c(5.0, 5.0),
  stringsAsFactors = FALSE
)
ions_na_ik <- data.frame(
  fraction = c(1L, 1L),
  id_ion = c(1L, 2L),
  intensity_ion = c(100, 200),
  stringsAsFactors = FALSE
)
dedup_na <- deduplicate_confident_candidates(
  cand_na_ik,
  ions_na_ik,
  rt_window = 0.5
)
expect_identical(nrow(dedup_na), 2L)

irid_na_corr <- data.frame(
  id_ion = c(1L, 2L),
  id_taste = c("BITTER", "BITTER"),
  fractions = c("1 2", "1 2"),
  correlation = c(0.8, 0.9),
  p_adjusted = c(0.01, 0.01),
  stringsAsFactors = FALSE
)
irid_na_cand <- data.frame(
  feature_id = c(1L, 2L),
  inchikey_2D = c(NA_character_, NA_character_),
  best_candidate_3 = c("Iridoids", "Iridoids"),
  consensus_3 = c("Iridoids", "Iridoids"),
  consistency_3 = c(0.95, 0.95),
  smiles_2D = c("C", "CC"),
  stringsAsFactors = FALSE
)
irid_na_out <- select_bitter_iridoid_correlations(
  correlations = irid_na_corr,
  candidates = irid_na_cand,
  ion_ids_int = c(1L, 2L),
  filter_overlap = function(df) df,
  min_consistency = 0.9,
  df_ion_intensities = irid_no_ions
)
expect_identical(sort(unique(irid_na_out$id_ion)), c(1L, 2L))

prof_collision <- build_correlation_profile_data(
  df_merged_pos = data.frame(
    fraction = 1,
    intensity_taste = 5,
    intensity_ion = 9,
    id_taste = "BITTER",
    id_ion = 1L,
    stringsAsFactors = FALSE
  ),
  df_taste_intensities = data.frame(
    fraction = c(1, 1),
    intensity_taste = c(5, 9),
    id_taste = c("BITTER", "BITTER"),
    stringsAsFactors = FALSE
  ),
  df_ion_intensities = data.frame(
    fraction = 1,
    id_ion = 1L,
    intensity_ion = 9,
    stringsAsFactors = FALSE
  )
)
# Taste row (fraction=1, median=9, BITTER) must NOT be dropped due to ion intensity=9
expect_true(
  any(
    prof_collision$name == "intensity_taste" &
      prof_collision$taste == "OTHER" &
      prof_collision$median == 9
  )
)

# 7. plot_informed_tasting, plot_napping, plot_descriptors_network,
#    plot_chasselas_modulation, plot_chasselas_variation, prepare_chemical_profiles,
#    plot_profiles, pivot_cols_long
prof_it_ok <- data.frame(
  fraction = c("fraction_1", "fraction_1"),
  session = "session_01",
  jury = c("j1", "j2"),
  taste_original = "amer",
  taste_harmonized = "BITTER",
  value = c(3, 5),
  stringsAsFactors = FALSE
)
expect_error(
  prep_informed(
    file_fractions_mass = data.frame(label = "M_1", mass = -1),
    mass_weighted = TRUE,
    file_taste_informed = prof_it_ok,
    min_panelists = 2L
  ),
  "non-negative"
)
raw_merge_conc <- data.frame(
  concentration = c(NA_real_, 3.10, 3.10),
  jury = c("jury_01", "jury_01", "jury_02"),
  taste = c("amer", "amer", "BITTER"),
  value = c(5, 2, 3),
  stringsAsFactors = FALSE
)
it_merged <- prep_informed(
  file_fractions_mass = data.frame(label = "M_1", mass = 1),
  file_taste_raw = raw_merge_conc,
  file_taste_informed = prof_it_ok,
  min_panelists = 2L
)
expect_identical(nrow(it_merged$taste_raw), 1L)
expect_identical(it_merged$taste_raw$taste, "BITTER")
expect_equal(it_merged$taste_raw$value, 1)

expect_error(
  prep_informed(
    file_fractions_mass = data.frame(label = "M_1", mass = 1),
    file_taste_raw = data.frame(
      concentration = 3.10,
      jury = "jury_01",
      taste = "amer",
      value = -2,
      stringsAsFactors = FALSE
    ),
    file_taste_informed = prof_it_ok,
    min_panelists = 2L
  ),
  "non-negative"
)

data(napping_coordinates, package = "sapid")
data(napping_descriptors, package = "sapid")
expect_error(
  plot_napping(
    input_coordinates = napping_coordinates,
    input_descriptors = napping_descriptors,
    sessions = 99L
  ),
  "No coordinate rows"
)
coords_cross <- as.data.frame(napping_coordinates)
sess2 <- coords_cross$session == "session_02"
coords_cross$J01X[sess2] <- NA_real_
coords_cross$J02Y[sess2] <- NA_real_
expect_error(
  plot_napping(
    input_coordinates = coords_cross,
    input_descriptors = napping_descriptors,
    sessions = 2L
  ),
  "incomplete pair"
)
desc_other <- napping_descriptors[napping_descriptors$session != "session_02", ]
expect_error(
  plot_napping(
    input_coordinates = napping_coordinates,
    input_descriptors = desc_other,
    sessions = 2L
  ),
  "No descriptor rows found for session 'session_02'"
)
coords_all_na <- as.data.frame(napping_coordinates)
coord_cols <- setdiff(names(coords_all_na), c("fraction", "session"))
coords_all_na[coords_all_na$session == "session_02", coord_cols] <- NA_real_
expect_error(
  plot_napping(
    input_coordinates = coords_all_na,
    input_descriptors = napping_descriptors,
    sessions = 2L
  ),
  "No complete X/Y coordinate pairs remain for session 'session_02'"
)

net_in <- data.frame(
  fraction = c("sample_1", "sample_2"),
  jury = c("j1", "j2"),
  taste_original = c("fraction_note", "fraction_note"),
  taste_harmonized = c("BITTER", "BITTER"),
  stringsAsFactors = FALSE
)
net_pd <- prep_network(net_in)
desc_row <- net_pd$vertices[net_pd$vertices$name == "fraction_note", ]
expect_equal(desc_row$size, 2)
sample_row <- net_pd$vertices[net_pd$vertices$name == "sample_1", ]
expect_equal(sample_row$size, 1)

# More than 15 tastes in network
t_many <- sprintf("T%02d", seq_len(16L))
net_many <- data.frame(
  fraction = rep("s1", 32L),
  jury = rep(c("j1", "j2"), each = 16L),
  taste_original = rep(paste0("o", seq_len(16L)), 2L),
  taste_harmonized = rep(t_many, 2L),
  stringsAsFactors = FALSE
)
withr::with_tempdir({
  out_net <- file.path(getwd(), "net16.pdf")
  plot_descriptors_network(input = net_many, output = out_net)
  expect_valid_pdf(out_net)
})

# Chasselas modulation drops NA deltas before testing
data(chasselas, package = "sapid")
chas_na <- as.data.frame(chasselas)
chas_na$value[1L] <- NA_real_
mod_na <- prep_mod(input = chas_na)
expect_true(all(is.finite(mod_na$data$delta)))
withr::with_tempdir({
  out_mod <- file.path(getwd(), "mod.pdf")
  plot_chasselas_modulation(input = chas_na, output = out_mod)
  expect_valid_pdf(out_mod)
})
chas_all_na_delta <- data.frame(
  date = c("2024-01-01", "2024-01-01"),
  jury = c("J1", "J1"),
  session = c("session_01", "session_01"),
  taste = c("sourness", "sourness"),
  product = c("product_1before", "product_2after"),
  value = c(5, NA_real_),
  stringsAsFactors = FALSE
)
expect_error(
  plot_chasselas_modulation(
    input = chas_all_na_delta,
    output = file.path(tempdir(), "unused_mod.pdf")
  ),
  "no finite delta rows match Chasselas taste descriptors"
)

# Chasselas variation handles >14 jurors and >7 sessions safely
chas_ext <- data.frame(
  jury = rep(paste0("J", seq_len(15L)), each = 3L),
  session = rep(paste0("S", seq_len(15L)), each = 3L),
  taste = rep("sourness", 45L),
  product = "before",
  value = rep(c(2, 5, 8), 15L),
  stringsAsFactors = FALSE
)
withr::with_tempdir({
  out_j <- file.path(getwd(), "vj.pdf")
  out_s <- file.path(getwd(), "vs.pdf")
  plot_chasselas_variation(
    input = chas_ext,
    output_jury = out_j,
    output_session = out_s
  )
  expect_valid_pdf(out_j)
  expect_valid_pdf(out_s)
})

# prepare_chemical_profiles rejects start > end
withr::with_tempdir({
  mz_dir <- file.path(getwd(), "mz")
  dir.create(mz_dir)
  file.create(file.path(mz_dir, c("a.mzML", "b.mzML")))
  expect_error(
    prepare_chemical_profiles(
      mzmls_dir = mz_dir,
      start_extract = 2L,
      end_extract = 1L,
      start_fractions = 1L,
      end_fractions = 2L
    ),
    "start_extract"
  )
  expect_error(
    prepare_chemical_profiles(
      mzmls_dir = mz_dir,
      start_extract = 1L,
      end_extract = 2L,
      start_fractions = 2L,
      end_fractions = 1L
    ),
    "start_fractions"
  )

  # prepare_profiles_plot_data rejects mismatched peak table stems
  feat_csv <- file.path(getwd(), "feat.csv")
  write_csv_plain(
    data.frame(
      id = 1L,
      "datafile:a_M_1.mzML:area" = 10,
      check.names = FALSE
    ),
    feat_csv
  )
  pk_dir <- file.path(getwd(), "pk")
  dir.create(pk_dir)
  file.create(file.path(pk_dir, "sample_A_featuresInformed_cad.tsv"))
  file.create(file.path(pk_dir, "sample_B_featuresNotInformed_cad.tsv"))
  expect_error(
    prepare_profiles_plot_data(
      features_path_fractions = feat_csv,
      peaks_dir_fractions = pk_dir
    ),
    "mismatched CAD informed and non-informed peak table stems"
  )
})

# pivot_cols_long empty measure_cols and all-NA rows
expect_null(pivot_cols_long(data.frame(id = 1L), "id", character(0)))
piv_empty <- pivot_cols_long(
  data.frame(id = 1L, x = NA_real_),
  "id",
  "x"
)
expect_identical(nrow(piv_empty), 0L)

# 8. Numerical and ordering invariants
# 8a. prepare_concentration_plot_data computes m from raw value before mean overwrite
conc_na_m <- data.frame(
  concentration = c("1.0", "1.0", "1.0", "10.0"),
  jury = c("j1", "j2", "j3", "j1"),
  taste = c("amer", "amer", "amer", "amer"),
  value = c(2, 6, NA_real_, 8),
  afc_correct = c(2, 2, 2, 9),
  afc_total = c(10, 10, 10, 10),
  stringsAsFactors = FALSE
)
pd_na_m <- prep_conc(conc_na_m)
row_1 <- pd_na_m$counted[as.numeric(pd_na_m$counted$concentration) == 1.0, ]
expect_equal(row_1$n, 2)
expect_equal(row_1$value, 4)
expect_equal(row_1$m, 8)
expect_true(is.factor(pd_na_m$counted$taste))

# 8b. select_bitter_iridoid_correlations preserves resolved isomers via rt_bin
irid_iso_corr <- data.frame(
  id_ion = c(10L, 11L),
  id_taste = c("BITTER", "BITTER"),
  fractions = c("1 2", "1 2"),
  correlation = c(0.85, 0.95),
  p_adjusted = c(0.01, 0.01),
  stringsAsFactors = FALSE
)
irid_iso_cand <- data.frame(
  feature_id = c(10L, 11L),
  inchikey_2D = c("SAMEIK", "SAMEIK"),
  rt = c(2.0, 6.0),
  best_candidate_3 = c("Iridoids", "Iridoids"),
  consensus_3 = c("Iridoids", "Iridoids"),
  consistency_3 = c(0.95, 0.95),
  smiles_2D = c("C", "C"),
  stringsAsFactors = FALSE
)
irid_iso_dedup <- deduplicate_confident_candidates(
  irid_iso_cand,
  data.frame(id_ion = c(10L, 11L), intensity_ion = c(100, 200)),
  rt_window = 0.5
)
irid_iso_out <- select_bitter_iridoid_correlations(
  correlations = irid_iso_corr,
  candidates = irid_iso_dedup,
  ion_ids_int = c(10L, 11L),
  filter_overlap = function(df) df,
  min_consistency = 0.9,
  df_ion_intensities = irid_no_ions
)
expect_identical(sort(unique(irid_iso_out$id_ion)), c(10L, 11L))

# An ion belongs to the class only when its best candidate and the consensus
# both say so
irid_mixed <- irid_iso_dedup
irid_mixed$consensus_3[irid_mixed$feature_id == 11L] <- "Flavonoids"
irid_mixed_out <- select_bitter_iridoid_correlations(
  correlations = irid_iso_corr,
  candidates = irid_mixed,
  ion_ids_int = c(10L, 11L),
  filter_overlap = function(df) df,
  min_consistency = 0.9,
  df_ion_intensities = irid_no_ions
)
expect_identical(unique(irid_mixed_out$id_ion), 10L)

# The plotted window of an ion is the one carrying most of its signal,
# whatever its correlation with the taste
irid_win_out <- select_bitter_iridoid_correlations(
  correlations = data.frame(
    id_ion = c(10L, 10L),
    id_taste = c("BITTER", "BITTER"),
    fractions = c("1 2", "2 3"),
    correlation = c(0.99, 0.2),
    p_adjusted = c(0.01, 0.5),
    stringsAsFactors = FALSE
  ),
  candidates = irid_iso_dedup,
  ion_ids_int = 10L,
  filter_overlap = function(df) df,
  min_consistency = 0.9,
  df_ion_intensities = data.frame(
    fraction = 1:3,
    id_ion = 10L,
    intensity_ion = c(1, 50, 100)
  )
)
expect_identical(irid_win_out$fraction, 2:3)
expect_identical(irid_win_out$correlation, c(0.2, 0.2))

# 8c. plot_napping seed determinism, RNG restoration, and no 0-page PDF on bad input
withr::with_tempdir({
  bad_pdf <- file.path(getwd(), "should_not_exist.pdf")
  expect_error(
    plot_napping(
      input_coordinates = napping_coordinates,
      input_descriptors = napping_descriptors,
      sessions = 99L,
      output = bad_pdf
    ),
    "No coordinate rows"
  )
  expect_false(file.exists(bad_pdf))
  set.seed(123L)
  seed_before <- .Random.seed
  nap_a <- plot_napping(
    input_coordinates = napping_coordinates,
    input_descriptors = napping_descriptors,
    sessions = 2L,
    seed = 7L
  )
  expect_identical(.Random.seed, seed_before)
  nap_b <- plot_napping(
    input_coordinates = napping_coordinates,
    input_descriptors = napping_descriptors,
    sessions = 2L,
    seed = 7L
  )
  expect_identical(.Random.seed, seed_before)
  expect_equal(nap_a$indscal$points, nap_b$indscal$points, tolerance = 1e-12)
})

# 8d. sigmoid() falls back to linear interpolation when smooth underflows denom
sigmoid_fn <- get("sigmoid", envir = ns)
tiny_sig <- sigmoid_fn(0, 10, 0, 1, smooth = 1e-20, n = 5L)
expect_true(all(is.finite(tiny_sig$y)))
expect_equal(tiny_sig$y, seq(0, 1, length.out = 5L), tolerance = 1e-12)

# 8e. prepare_ion_intensities_df rejects duplicate _M_<n> fraction tags
expect_error(
  prepare_ion_intensities_df(
    data.frame(
      id = 1L,
      "datafile:a_M_5_rep1.mzML:area" = 10,
      "datafile:b_M_5_rep2.mzML:area" = 20,
      check.names = FALSE
    ),
    min_width = 1L,
    min_area_ion = 0
  ),
  "Duplicate fraction number"
)

# 8f. correlate_ion_taste_intensities(..., fdr_scope = "taste") deduplicates
# identical (id_ion, id_taste, fractions) before BH adjustment
withr::with_tempdir({
  in_ion_f <- file.path(getwd(), "ions_fdr.tsv")
  in_prof_f <- file.path(getwd(), "prof_fdr.tsv")
  out_fdr_f <- file.path(getwd(), "cor_fdr.tsv")
  utils::write.table(
    data.frame(
      id = 10L,
      "datafile:a_M_1_01.mzML:area" = 1,
      "datafile:a_M_2_01.mzML:area" = 2,
      "datafile:a_M_3_01.mzML:area" = 3,
      "datafile:a_M_4_01.mzML:area" = 4,
      check.names = FALSE
    ),
    in_ion_f,
    sep = "\t",
    row.names = FALSE
  )
  utils::write.table(
    data.frame(
      fraction = c("fraction_1", "fraction_2", "fraction_3"),
      session = "session_01",
      jury = "jury_01",
      taste_original = "AMER",
      taste_harmonized = "BITTER",
      value = c(1, 2, 3),
      stringsAsFactors = FALSE
    ),
    in_prof_f,
    sep = "\t",
    row.names = FALSE
  )
  correlate_ion_taste_intensities(
    input_ions = in_ion_f,
    input_tastes = in_prof_f,
    output = out_fdr_f,
    min_jury = 1L,
    min_area_ion = 0,
    widths = 3:4,
    correlation_method = "kendall",
    fdr_scope = "taste"
  )
  dedup_res <- utils::read.delim(out_fdr_f, stringsAsFactors = FALSE)
  expect_identical(
    anyDuplicated(dedup_res[, c("id_ion", "id_taste", "fractions")]),
    0L
  )
  expect_equal(
    dedup_res$p_adjusted,
    stats::p.adjust(dedup_res$p_value, method = "BH"),
    tolerance = 1e-12
  )
})

# 9. Error guards
# 9a. dead helper correlate_one_taste() is removed
expect_false(exists("correlate_one_taste", envir = ns, inherits = FALSE))

# 9b. assign_rt_clusters assigns 0L to non-finite RT alongside finite RT
assign_rt_clusters <- get("assign_rt_clusters", envir = ns)
expect_identical(
  assign_rt_clusters(c("IK1", "IK1"), c(2.0, NA_real_), rt_window = 0.5),
  c(1L, 0L)
)

# 9c. select_top_positive_correlations breaks exact ties deterministically
select_top_positive_correlations <- get(
  "select_top_positive_correlations",
  envir = ns
)
top_tie <- select_top_positive_correlations(
  corr_sig = data.frame(
    id_ion = c(20L, 10L),
    id_taste = c("BITTER", "BITTER"),
    fractions = c("1 2 3", "1 2 3"),
    correlation = c(0.9, 0.9),
    p_adjusted = c(0.01, 0.01),
    stringsAsFactors = FALSE
  ),
  candidates = data.frame(
    feature_id = c(20L, 10L),
    score_final = c(0.8, 0.8),
    stringsAsFactors = FALSE
  ),
  min_corr = 0.5,
  min_confidence = 0.45
)
expect_identical(unique(top_tie$id_ion), 10L)

# 9d. prepare_informed_tasting_plot_data parameter validation
expect_error(
  prep_informed(min_panelists = 0L),
  "'min_panelists' must be a single integer >= 1"
)
expect_error(
  prep_informed(raw_concentration = 0),
  "'raw_concentration' must be a single positive finite number"
)

# 9e. prepare_chemical_profiles negative min_intensity guard
expect_error(
  prepare_chemical_profiles(min_intensity = -1),
  "'min_intensity' must be a single non-negative finite number"
)

# 9f. ensure_dir fails loudly when parent path is a regular file
ensure_dir <- get("ensure_dir", envir = ns)
withr::with_tempdir({
  blocker <- file.path(getwd(), "blocker")
  file.create(blocker)
  expect_error(
    ensure_dir(file.path(blocker, "sub")),
    "Failed to create directory"
  )
})

# 9g. prepare_taste_intensities_df rejects non-numeric fraction labels
expect_error(
  prepare_taste_intensities_df(
    data.frame(
      fraction = "fraction_abc",
      session = "session_01",
      jury = "jury_01",
      taste_original = "AMER",
      taste_harmonized = "BITTER",
      value = 2,
      stringsAsFactors = FALSE
    ),
    min_jury = 1L,
    imputation_factor = 0.5,
    complete_grid = FALSE
  ),
  "non-numeric fraction label"
)
expect_error(
  prepare_taste_intensities_df(
    data.frame(
      fraction = c("fraction_1", "fraction_1", "fraction_abc"),
      session = "session_01",
      jury = c("jury_01", "jury_02", "jury_03"),
      taste_original = c("AMER", "AMER", "SWEET"),
      taste_harmonized = c("BITTER", "BITTER", "SWEET"),
      value = c(2, 3, 1),
      stringsAsFactors = FALSE
    ),
    min_jury = 2L,
    imputation_factor = 0.5,
    complete_grid = TRUE
  ),
  "non-numeric fraction label"
)

# 9h. fit_afc_psychometric rejects non-integer counts
expect_error(
  fit_afc_psychometric(c(1, 2), c(1.5, 2), c(5, 5)),
  "'k' and 'n' must contain integer counts"
)

# 9i. plot_napping seed/sessions validation, absent .Random.seed, and interactive par restore
expect_error(
  plot_napping(seed = -1L),
  "'seed' must be NULL or a single non-negative integer"
)
expect_error(
  plot_napping(
    input_coordinates = napping_coordinates,
    input_descriptors = napping_descriptors,
    sessions = NA
  ),
  "'sessions' must be a single session number"
)
expect_error(
  plot_napping(
    input_coordinates = napping_coordinates,
    input_descriptors = napping_descriptors,
    sessions = 2.5
  ),
  "'sessions' must be a single session number"
)
local({
  had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  saved_seed <- if (had_seed) {
    get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
  } else {
    NULL
  }
  on.exit(
    {
      if (had_seed) {
        assign(".Random.seed", saved_seed, envir = .GlobalEnv)
      } else if (exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)) {
        rm(".Random.seed", envir = .GlobalEnv)
      }
    },
    add = TRUE
  )
  if (had_seed) {
    rm(".Random.seed", envir = .GlobalEnv)
  }
  plot_napping(
    input_coordinates = napping_coordinates,
    input_descriptors = napping_descriptors,
    sessions = 2L,
    seed = 7L
  )
  expect_false(exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE))
})
configure_napping_device <- get("configure_napping_device", envir = ns)
withr::with_tempdir(local({
  tf <- file.path(getwd(), "par_test.pdf")
  grDevices::pdf(tf)
  dev_id <- grDevices::dev.cur()
  on.exit(
    if (dev_id %in% grDevices::dev.list()) grDevices::dev.off(dev_id),
    add = TRUE
  )
  graphics::par(mar = c(3, 3, 2, 1))
  restore_dev <- configure_napping_device(output = NULL, is_interactive = TRUE)
  graphics::par(mar = c(6, 6, 4, 4))
  restore_dev()
  expect_equal(graphics::par("mar"), c(3, 3, 2, 1))
}))
# Interactive output = NULL with no open device must not open a stray device
withr::with_tempdir({
  out_rc <- system2(
    file.path(R.home("bin"), "Rscript"),
    c(
      "--vanilla",
      "-e",
      shQuote(
        paste(
          "fn <- get('configure_napping_device', envir = asNamespace('sapid'))",
          "stopifnot(is.null(grDevices::dev.list()))",
          "r <- fn(output = NULL, is_interactive = TRUE)",
          "stopifnot(is.null(grDevices::dev.list()))",
          "r()",
          "stopifnot(is.null(grDevices::dev.list()))",
          sep = "; "
        )
      )
    )
  )
  expect_identical(out_rc, 0L)
  expect_false(any(grepl("^Rplots", list.files(getwd()))))
})
