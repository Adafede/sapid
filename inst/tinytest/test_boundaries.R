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
apply_greiner_idempotent <- get("apply_greiner_idempotent", envir = ns)
build_correlation_profile_data <- get(
  "build_correlation_profile_data",
  envir = ns
)
build_window_overlap_filter <- get("build_window_overlap_filter", envir = ns)
check_file_indices <- get("check_file_indices", envir = ns)
check_required_cols <- get("check_required_cols", envir = ns)
compute_kendall_block <- get("compute_kendall_block", envir = ns)
compute_window_info <- get("compute_window_info", envir = ns)
correlate_ion_taste_intensities <- get(
  "correlate_ion_taste_intensities",
  envir = ns
)
deduplicate_confident_candidates <- get(
  "deduplicate_confident_candidates",
  envir = ns
)
fit_afc_psychometric <- get("fit_afc_psychometric", envir = ns)
ensure_dir <- get("ensure_dir", envir = ns)
is_finite_range2 <- get("is_finite_range2", envir = ns)
load_consistent_profiles <- get("load_consistent_profiles", envir = ns)
make_kendall_lut_cache <- get("make_kendall_lut_cache", envir = ns)
mark_utf8 <- get("mark_utf8", envir = ns)
order_numeric_labels <- get("order_numeric_labels", envir = ns)
pivot_cols_long <- get("pivot_cols_long", envir = ns)
pivot_numeric_descriptors_long <- get(
  "pivot_numeric_descriptors_long",
  envir = ns
)
pkendall_lut <- get("pkendall_lut", envir = ns)
plot_chasselas_variation <- get("plot_chasselas_variation", envir = ns)
plot_napping <- get("plot_napping", envir = ns)
prepare_informed_tasting_plot_data <- get(
  "prepare_informed_tasting_plot_data",
  envir = ns
)
read_xlsx_base <- get("read_xlsx_base", envir = ns)
select_bitter_iridoid_correlations <- get(
  "select_bitter_iridoid_correlations",
  envir = ns
)
irid_no_ions <- data.frame(
  fraction = integer(0),
  id_ion = integer(0),
  intensity_ion = numeric(0)
)
select_top_positive_correlations <- get(
  "select_top_positive_correlations",
  envir = ns
)
sign_test_pvalue <- get("sign_test_pvalue", envir = ns)

# 1. check_required_cols rejects non-data.frame input
expect_error(
  check_required_cols(list(a = 1), "a", "ctx"),
  "ctx: input must be a data\\.frame\\."
)

# 2. load_consistent_profiles handles a zero-only juror during RMS normalization
prof_zero <- data.frame(
  fraction = c("fraction_1", "fraction_2", "fraction_1", "fraction_2"),
  session = c("session_1", "session_1", "session_1", "session_1"),
  jury = c("J1", "J1", "J2", "J2"),
  taste_original = c("AMER", "AMER", "AMER", "AMER"),
  taste_harmonized = c("BITTER", "BITTER", "BITTER", "BITTER"),
  value = c(2, 4, 0, 0),
  stringsAsFactors = FALSE
)
res_norm <- load_consistent_profiles(
  prof_zero,
  min_jury = 2L,
  normalize_panelists = TRUE
)
expect_identical(nrow(res_norm), 4L)
expect_true(all(res_norm$value[res_norm$jury == "J2"] == 0))
expect_false(anyNA(res_norm$value))

# 3. plot_chasselas_variation rejects empty 0-row data.frame
empty_chas <- data.frame(
  jury = character(0),
  session = character(0),
  taste = character(0),
  product = character(0),
  value = numeric(0),
  stringsAsFactors = FALSE
)
expect_error(
  plot_chasselas_variation(input = empty_chas),
  "plot_chasselas_variation\\(\\): input data is empty\\."
)

# 4. prepare_informed_tasting_plot_data error paths (no matched fractions / zero total)
prof_it <- data.frame(
  fraction = c("fraction_1", "fraction_2"),
  session = c("session_1", "session_1"),
  jury = c("J1", "J2"),
  taste_original = c("AMER", "AMER"),
  taste_harmonized = c("BITTER", "BITTER"),
  value = c(3, 5),
  stringsAsFactors = FALSE
)
no_match_cap <- capture_warnings(
  tryCatch(
    prepare_informed_tasting_plot_data(
      file_fractions_mass = data.frame(label = "M_99", mass = 1.0),
      mass_weighted = TRUE,
      file_taste_informed = prof_it,
      min_panelists = 2L
    ),
    error = identity
  )
)
expect_true(any(grepl("No mass for fraction\\(s\\)", no_match_cap$warnings)))
expect_true(inherits(no_match_cap$value, "error"))
expect_true(grepl(
  "plot_informed_tasting\\(\\): no fractions matched mass table\\.",
  conditionMessage(no_match_cap$value)
))
expect_error(
  prepare_informed_tasting_plot_data(
    file_fractions_mass = data.frame(
      label = c("M_1", "M_2"),
      mass = c(0, 0)
    ),
    mass_weighted = TRUE,
    file_taste_informed = prof_it,
    min_panelists = 2L
  ),
  "plot_informed_tasting\\(\\): total informed tasting intensity must be positive\\."
)

# 5. plot_napping rejects odd number of non-empty coordinate columns
data(napping_coordinates, package = "sapid")
data(napping_descriptors, package = "sapid")
coords_odd <- as.data.frame(napping_coordinates)
sess2_rows <- coords_odd$session == "session_02"
coord_cols <- setdiff(names(coords_odd), c("fraction", "session"))
non_empty_cols <- coord_cols[
  vapply(
    coord_cols,
    function(cn) !all(is.na(coords_odd[sess2_rows, cn])),
    logical(1L)
  )
]
coords_odd[[non_empty_cols[1L]]] <- NULL
expect_error(
  plot_napping(
    input_coordinates = coords_odd,
    input_descriptors = napping_descriptors,
    sessions = 2L
  ),
  "Napping coordinates must come in X/Y column pairs"
)

# 6. fit_afc_psychometric singular Hessian returns NA confidence bounds with warning
sing_res <- capture_warnings(
  fit_afc_psychometric(conc = c(1, 2), k = c(100, 100), n = c(100, 100))
)
expect_true(any(grepl("Hessian is singular or non-finite", sing_res$warnings)))
expect_true(all(is.na(sing_res$value$curve$ymin)))
expect_true(all(is.na(sing_res$value$curve$ymax)))

# 7. correlate_ion_taste_intensities with fdr_scope = "taste"
withr::with_tempdir({
  ions <- data.frame(
    id = c(101L, 102L),
    rt = c(1.0, 2.0),
    mz = c(150.0, 250.0),
    stringsAsFactors = FALSE
  )
  ions[["datafile:210619_AR_01_M_1_01.mzML:area"]] <- c(100, 500)
  ions[["datafile:210619_AR_02_M_2_01.mzML:area"]] <- c(200, 400)
  ions[["datafile:210619_AR_03_M_3_01.mzML:area"]] <- c(300, 300)
  ions[["datafile:210619_AR_04_M_4_01.mzML:area"]] <- c(400, 200)

  tastes <- data.frame(
    fraction = rep(paste0("fraction_", 1:4), times = 2L),
    session = rep("session_1", 8L),
    jury = rep(c("J1", "J2"), each = 4L),
    taste_original = rep("AMER", 8L),
    taste_harmonized = rep("BITTER", 8L),
    value = c(1, 2, 3, 4, 2, 4, 6, 8),
    stringsAsFactors = FALSE
  )

  ions_path <- file.path(getwd(), "ions.csv")
  tastes_path <- file.path(getwd(), "tastes.tsv")
  out_taste <- file.path(getwd(), "corr_taste.tsv")
  write_csv_plain(ions, ions_path)
  write_tsv(tastes, tastes_path)

  ret_path <- correlate_ion_taste_intensities(
    input_ions = ions_path,
    input_tastes = tastes_path,
    output = out_taste,
    widths = 3:4,
    min_jury = 2L,
    min_area_ion = 1L,
    correlation_method = "kendall",
    fdr_scope = "taste"
  )
  expect_identical(ret_path, out_taste)
  res_taste <- utils::read.delim(out_taste, stringsAsFactors = FALSE)
  expect_true(nrow(res_taste) >= 2L)
  expect_equal(
    res_taste$p_adjusted,
    stats::p.adjust(res_taste$p_value, method = "BH"),
    tolerance = 1e-12
  )
})

# 8. read_xlsx_base edge cases: missing rel target, missing sheet XML, no workbook.xml, styles without cellXfs
withr::with_tempdir({
  sheet_min <- paste0(
    "<worksheet><sheetData>",
    "<row r=\"1\"><c r=\"A1\" t=\"inlineStr\"><is><t>val</t></is></c></row>",
    "<row r=\"2\"><c r=\"A2\" s=\"0\"><v>42</v></c></row>",
    "</sheetData></worksheet>"
  )

  # 8a. Missing relationship target for sheet rId
  z_missing_rel <- build_test_xlsx(
    sheets_xml = list(sheet_min),
    extra_xml = list(
      "xl/workbook.xml" = paste0(
        "<workbook><sheets>",
        "<sheet name=\"S1\" sheetId=\"1\" r:id=\"rId99\"/>",
        "</sheets></workbook>"
      ),
      "xl/_rels/workbook.xml.rels" = paste0(
        "<Relationships>",
        "<Relationship Id=\"rId1\" Target=\"worksheets/sheet1.xml\"/>",
        "</Relationships>"
      )
    ),
    out_zip = file.path(getwd(), "missing_rel.xlsx")
  )
  expect_error(
    read_xlsx_base(z_missing_rel, sheet = "S1"),
    "Sheet S1 not found"
  )

  z_no_ids <- build_test_xlsx(
    sheets_xml = list(sheet_min),
    extra_xml = list(
      "xl/workbook.xml" = '<workbook><sheets><sheet name="S1"/></sheets></workbook>',
      "xl/_rels/workbook.xml.rels" = '<Relationships><Relationship Target="worksheets/sheet1.xml"/></Relationships>'
    ),
    out_zip = file.path(getwd(), "missing_ids.xlsx")
  )
  expect_error(read_xlsx_base(z_no_ids, sheet = "S1"), "Sheet S1 not found")

  # 8b. Relationship points to nonexistent worksheet XML file
  z_missing_file <- build_test_xlsx(
    sheets_xml = list(sheet_min),
    extra_xml = list(
      "xl/workbook.xml" = paste0(
        "<workbook><sheets>",
        "<sheet name=\"S1\" sheetId=\"1\" r:id=\"rId1\"/>",
        "</sheets></workbook>"
      ),
      "xl/_rels/workbook.xml.rels" = paste0(
        "<Relationships>",
        "<Relationship Id=\"rId1\" Target=\"worksheets/missing.xml\"/>",
        "</Relationships>"
      )
    ),
    out_zip = file.path(getwd(), "missing_file.xlsx")
  )
  expect_error(
    read_xlsx_base(z_missing_file, sheet = "S1"),
    "Sheet S1 not found"
  )

  # 8c. No workbook.xml + character sheet name fails cleanly
  z_no_wb <- build_test_xlsx(
    sheets_xml = list(sheet_min),
    out_zip = file.path(getwd(), "no_wb.xlsx")
  )
  expect_error(
    read_xlsx_base(z_no_wb, sheet = "S1"),
    "Sheet S1 not found"
  )

  # 8d. styles.xml without <cellXfs> falls back without date coercion
  z_no_xfs <- build_test_xlsx(
    sheets_xml = list(sheet_min),
    extra_xml = list(
      "xl/styles.xml" = "<styleSheet/>"
    ),
    out_zip = file.path(getwd(), "no_xfs.xlsx")
  )
  df_no_xfs <- read_xlsx_base(z_no_xfs, sheet = 1L)
  expect_identical(df_no_xfs$val, 42)
})

# 9. select_top_positive_correlations errors when split drops NA id_taste rows
expect_error(
  select_top_positive_correlations(
    corr_sig = data.frame(
      id_ion = 101L,
      id_taste = NA_character_,
      fractions = "32 33 34",
      correlation = 0.9,
      p_adjusted = 0.01,
      stringsAsFactors = FALSE
    ),
    candidates = data.frame(
      feature_id = 101L,
      score_final = 0.8,
      stringsAsFactors = FALSE
    ),
    min_corr = 0.5,
    min_confidence = 0.45
  ),
  "No screened positive correlations passed the filtering thresholds"
)

# 10. Boundary values and exact numerical results
# 10a. sign_test_pvalue handles non-NA positive counts and drops NAs
expect_equal(
  sign_test_pvalue(c(1, 2, 3, 4, 5, NA_real_)),
  0.0625,
  tolerance = 1e-12
)
expect_equal(sign_test_pvalue(c(1, 2, 3, 4, 5, 6)), 0.03125, tolerance = 1e-12)

# 10b. load_consistent_profiles accepts boundary min_jury = 1L
data(profiles, package = "sapid")
res_j1 <- load_consistent_profiles(profiles, min_jury = 1L)
res_j2 <- load_consistent_profiles(profiles, min_jury = 2L)
expect_true(nrow(res_j1) > nrow(res_j2))

# 10c. Untied non-monotone Kendall exact p-value and tie warning for n < 50
wc_mut <- new.env(parent = emptyenv())
lut_mut <- make_kendall_lut_cache()
# The third column has as many concordant as discordant pairs: tau is 0 and
# the two-sided exact p-value is 1, not twice an upper tail above 0.5.
mat_ut <- cbind(c(1, 2, 3, 5, 4), c(4, 5, 3, 2, 1), c(2, 5, 1, 4, 3))
info_ut <- compute_window_info(mat_ut, 1:3, seq_len(5L), FALSE, wc_mut)
kb_ut <- compute_kendall_block(
  info_ut$comp_mat,
  c(1, 2, 3, 4, 5),
  info_ut,
  c(TRUE, TRUE, TRUE),
  5L,
  FALSE,
  lut_mut
)
expect_equal(kb_ut$cor, c(0.8, -0.8, 0), tolerance = 1e-12)
expect_equal(
  kb_ut$pval,
  vapply(
    1:3,
    function(j) {
      stats::cor.test(
        mat_ut[, j],
        1:5,
        method = "kendall",
        exact = TRUE
      )$p.value
    },
    numeric(1)
  ),
  tolerance = 1e-12
)

mat_tie <- matrix(c(1, 1, 2, 3, 4), ncol = 1L)
wc_tie <- new.env(parent = emptyenv())
info_tie <- compute_window_info(mat_tie, 1L, seq_len(5L), FALSE, wc_tie)
tie_res <- capture_warnings(
  compute_kendall_block(
    info_tie$comp_mat,
    c(1, 2, 3, 4, 5),
    info_tie,
    TRUE,
    5L,
    FALSE,
    lut_mut
  )
)
expect_true(any(grepl(
  "cannot compute exact p-value with ties",
  tie_res$warnings
)))

mat_tie_n2 <- matrix(c(1, 1), ncol = 1L)
wc_tie_n2 <- new.env(parent = emptyenv())
info_tie_n2 <- compute_window_info(
  mat_tie_n2,
  1L,
  seq_len(2L),
  FALSE,
  wc_tie_n2
)
tie_n2 <- capture_warnings(
  compute_kendall_block(
    info_tie_n2$comp_mat,
    c(1, 2),
    info_tie_n2,
    TRUE,
    2L,
    FALSE,
    lut_mut
  )
)
expect_true(any(grepl(
  "cannot compute exact p-value with ties",
  tie_n2$warnings
)))
expect_true(is.na(tie_n2$value$cor))
expect_identical(tie_n2$value$pval, 1)

# 10d. read_xlsx_base formats fractional Excel date-time serials accurately
withr::with_tempdir({
  sheet_dt <- paste0(
    "<worksheet><sheetData>",
    "<row r=\"1\"><c r=\"A1\" t=\"inlineStr\"><is><t>dt</t></is></c></row>",
    "<row r=\"2\"><c r=\"A2\" s=\"1\"><v>44298.5</v></c></row>",
    "</sheetData></worksheet>"
  )
  z_dt <- build_test_xlsx(
    sheets_xml = list(sheet_dt),
    extra_xml = list(
      "xl/styles.xml" = paste0(
        "<styleSheet><cellXfs count=\"2\">",
        "<xf numFmtId=\"0\"/><xf numFmtId=\"22\"/>",
        "</cellXfs></styleSheet>"
      )
    ),
    out_zip = file.path(getwd(), "dt.xlsx")
  )
  df_dt <- read_xlsx_base(z_dt, sheet = 1L)
  expect_identical(df_dt$dt, "2021-04-12 12:00:00")
})

# 10e. Validation boundaries: zero-width range, empty indices, and ensure_dir
expect_true(is_finite_range2(c(2.5, 2.5)))
expect_false(is_finite_range2(c(2.6, 2.5)))
expect_error(
  check_file_indices(integer(0), 5L, "idx"),
  "'idx' must be integer index/indices between 1 and 5\\."
)
withr::with_tempdir({
  nested <- file.path(getwd(), "a", "b")
  expect_false(dir.exists(nested))
  expect_identical(ensure_dir(nested), nested)
  expect_true(dir.exists(nested))
})

# 10f. plot_correlations_helpers: exact min_consistency, NA p_adjusted, Greiner apply
gr_df <- data.frame(
  id_ion = 1L,
  correlation = 0.5,
  method = "kendall",
  stringsAsFactors = FALSE
)
gr_out <- apply_greiner_idempotent(gr_df, greiner_kendall = TRUE)
expect_equal(gr_out$correlation, sin(pi / 4), tolerance = 1e-12)
expect_identical(gr_out$method, "kendall_greiner")

top_na_p <- select_top_positive_correlations(
  corr_sig = data.frame(
    id_ion = 101L,
    id_taste = "BITTER",
    fractions = "32 33 34",
    correlation = 0.9,
    p_adjusted = NA_real_,
    stringsAsFactors = FALSE
  ),
  candidates = data.frame(
    feature_id = 101L,
    score_final = 0.8,
    stringsAsFactors = FALSE
  ),
  min_corr = 0.5,
  min_confidence = 0.45
)
expect_identical(nrow(top_na_p), 3L)

irid_boundary <- select_bitter_iridoid_correlations(
  correlations = data.frame(
    id_ion = 101L,
    id_taste = "BITTER",
    fractions = "32 33 34",
    correlation = 0.85,
    p_adjusted = 0.01,
    stringsAsFactors = FALSE
  ),
  candidates = data.frame(
    feature_id = 101L,
    best_candidate_3 = "Iridoids",
    consensus_3 = "Iridoids",
    consistency_3 = 0.9,
    inchikey_2D = "IKONE",
    smiles_2D = "C",
    best_candidate = "Sweroside",
    best_candidate_1 = "Terpenoids",
    best_candidate_2 = "Monoterpenoids",
    consensus_1 = "Terpenoids",
    consistency_1 = 1.0,
    consensus_2 = "Monoterpenoids",
    consistency_2 = 1.0,
    score_final = 0.8,
    stringsAsFactors = FALSE
  ),
  ion_ids_int = 101L,
  filter_overlap = function(df) df,
  min_consistency = 0.9,
  df_ion_intensities = irid_no_ions
)
expect_identical(nrow(irid_boundary), 3L)
expect_identical(irid_boundary$fraction, 32:34)
expect_identical(unique(irid_boundary$id_ion), 101L)

# 10g. Psychometric argument guards, zero-warning fit, and non-symmetric CI bounds
for (m in list("3", c(3, 4), 2.5, Inf, 1L)) {
  expect_error(
    fit_afc_psychometric(c(1, 2), c(1, 2), c(2, 2), m = m),
    "'m' must be a single integer >= 2"
  )
}
expect_error(
  fit_afc_psychometric(c(1, 2), c(1, 2), c(2, 2), n_grid = 2^31),
  "n_grid"
)
expect_error(
  fit_afc_psychometric(c(1, 2), c(1, NA_real_), c(3, 3)),
  "At least two distinct concentrations"
)
afc_clean <- capture_warnings(
  fit_afc_psychometric(
    conc = c(0.1, 1, 10, 100),
    k = c(1, 3, 8, 10),
    n = c(10, 10, 10, 10)
  )
)
expect_identical(length(afc_clean$warnings), 0L)
expect_true(all(afc_clean$value$curve$ymin < afc_clean$value$curve$y))
expect_true(all(afc_clean$value$curve$ymax > afc_clean$value$curve$y))
expect_true(
  afc_clean$value$curve$ymax[1L] - afc_clean$value$curve$ymin[1L] > 0.05
)

# 10h. RMS normalization excludes zeros & NAs and handles all-zero ratings
prof_mixed <- data.frame(
  fraction = c(
    "fraction_1",
    "fraction_2",
    "fraction_3",
    "fraction_1",
    "fraction_2",
    "fraction_3"
  ),
  session = rep("session_1", 6L),
  jury = rep(c("J1", "J2"), each = 3L),
  taste_original = rep("AMER", 6L),
  taste_harmonized = rep("BITTER", 6L),
  value = c(0, 2, 4, NA_real_, 4, 8),
  stringsAsFactors = FALSE
)
res_mixed <- load_consistent_profiles(
  prof_mixed,
  min_jury = 2L,
  normalize_panelists = TRUE
)
j1_vals <- res_mixed$value[res_mixed$jury == "J1"]
expect_identical(j1_vals[1L], 0)
expect_equal(j1_vals[3L] / j1_vals[2L], 2, tolerance = 1e-12)
expect_equal(
  sqrt(mean(j1_vals[2:3]^2)),
  sqrt(mean(c(2, 4, 4, 8)^2)),
  tolerance = 1e-12
)

prof_all_zero <- prof_mixed
prof_all_zero$value <- c(0, 0, 0, 0, 0, 0)
res_all_zero <- load_consistent_profiles(
  prof_all_zero,
  min_jury = 2L,
  normalize_panelists = TRUE
)
expect_true(all(res_all_zero$value == 0))

# 10i. Additional xlsx edge cases: multi-letter col AA, style 0 date, 1-row header, missing rels, empty target
withr::with_tempdir({
  sheet_aa <- paste0(
    "<worksheet><sheetData>",
    "<row r=\"1\">",
    "<c r=\"A1\" t=\"inlineStr\"><is><t>d0</t></is></c>",
    "<c r=\"AA1\" t=\"inlineStr\"><is><t>wide</t></is></c>",
    "</row>",
    "<row r=\"2\">",
    "<c r=\"A2\" s=\"0\"><v>44298</v></c>",
    "<c r=\"AA2\"><v>99</v></c>",
    "</row>",
    "</sheetData></worksheet>"
  )
  z_aa <- build_test_xlsx(
    sheets_xml = list(sheet_aa),
    extra_xml = list(
      "xl/styles.xml" = "<styleSheet><cellXfs count=\"1\"><xf numFmtId=\"14\"/></cellXfs></styleSheet>"
    ),
    out_zip = file.path(getwd(), "aa.xlsx")
  )
  df_aa <- read_xlsx_base(z_aa, sheet = 1L)
  expect_identical(ncol(df_aa), 27L)
  expect_identical(df_aa$d0, "2021-04-12")
  expect_identical(df_aa$wide, 99)

  sheet_hdr <- paste0(
    "<worksheet><sheetData><row r=\"1\">",
    "<c r=\"A1\" t=\"inlineStr\"><is><t>h</t></is></c>",
    "</row></sheetData></worksheet>"
  )
  z_hdr <- build_test_xlsx(
    sheets_xml = list(sheet_hdr),
    out_zip = file.path(getwd(), "hdr.xlsx")
  )
  df_hdr <- read_xlsx_base(z_hdr, sheet = 1L)
  expect_identical(nrow(df_hdr), 0L)
  expect_identical(names(df_hdr), "h")

  z_no_rels <- build_test_xlsx(
    sheets_xml = list(sheet_hdr),
    extra_xml = list(
      "xl/workbook.xml" = "<workbook><sheets><sheet name=\"S1\" sheetId=\"1\" r:id=\"rId1\"/></sheets></workbook>"
    ),
    out_zip = file.path(getwd(), "no_rels.xlsx")
  )
  expect_error(read_xlsx_base(z_no_rels, sheet = "S1"), "Sheet S1 not found")

  z_empty_tgt <- build_test_xlsx(
    sheets_xml = list(sheet_hdr),
    extra_xml = list(
      "xl/workbook.xml" = "<workbook><sheets><sheet name=\"S1\" sheetId=\"1\" r:id=\"rId1\"/></sheets></workbook>",
      "xl/_rels/workbook.xml.rels" = "<Relationships><Relationship Id=\"rId1\" Target=\"\"/></Relationships>"
    ),
    out_zip = file.path(getwd(), "empty_tgt.xlsx")
  )
  expect_error(read_xlsx_base(z_empty_tgt, sheet = "S1"), "Sheet S1 not found")
})

# 10j. mark_utf8 handles already-UTF-8 strings and NA without corruption
u_in <- c("caf\u00e9", NA_character_)
Encoding(u_in[1L]) <- "UTF-8"
u_out <- mark_utf8(u_in)
expect_identical(u_out, u_in)

# 10k. plot_correlations_helpers: Greiner FALSE, rt_window <= 0, overlap boundary, score_mixed competition
gr_false <- apply_greiner_idempotent(
  data.frame(
    id_ion = 1L,
    correlation = 0.5,
    method = "kendall",
    stringsAsFactors = FALSE
  ),
  greiner_kendall = FALSE
)
expect_equal(gr_false$correlation, 0.5, tolerance = 1e-12)
expect_identical(gr_false$method, "kendall")

dedup_0 <- deduplicate_confident_candidates(
  conf_cand = data.frame(
    feature_id = c(1L, 2L),
    inchikey_2D = c("IK1", "IK1"),
    rt = c(1.0, 10.0),
    stringsAsFactors = FALSE
  ),
  df_ion_intensities = data.frame(
    id_ion = c(1L, 2L),
    intensity_ion = c(100, 200)
  ),
  rt_window = 0
)
expect_identical(dedup_0$feature_id, 2L)

# The four most intense fractions of ion 1 are 3 to 6; a window is kept when it
# holds at least 4 * 0.75 = 3 of them.
ov <- build_window_overlap_filter(
  df_ion_intensities = data.frame(
    id_ion = rep(1L, 6L),
    fraction = as.character(1:6),
    intensity_ion = c(1, 2, 30, 40, 50, 20),
    stringsAsFactors = FALSE
  ),
  u_wins = c("1 2 3 4", "2 3 4 5", "3 4 5 6"),
  min_width = 4L,
  min_intense_ions_ratio = 0.75
)
ov_res <- ov$filter(data.frame(
  id_ion = c(1L, 1L, 1L, 2L),
  fractions = c("1 2 3 4", "2 3 4 5", "3 4 5 6", "3 4 5 6"),
  stringsAsFactors = FALSE
))
expect_identical(ov_res$id_ion, c(1L, 1L))
expect_identical(ov_res$fractions, c("2 3 4 5", "3 4 5 6"))

top_comp <- select_top_positive_correlations(
  corr_sig = data.frame(
    id_ion = c(101L, 102L),
    id_taste = c("BITTER", "BITTER"),
    fractions = c("32 33 34 35", "32 33 34 35 36"),
    correlation = c(0.85, 0.85),
    p_adjusted = c(0.01, 0.01),
    stringsAsFactors = FALSE
  ),
  candidates = data.frame(
    feature_id = c(101L, 102L),
    score_final = c(0.5, 0.9),
    stringsAsFactors = FALSE
  ),
  min_corr = 0.5,
  min_confidence = 0.45
)
expect_identical(unique(top_comp$id_ion), 102L)
expect_identical(nrow(top_comp), 5L)

# 10l. Mutation-killing invariants across harmonize, profiles, LUT, xlsx, data, plot_correlations
h_na <- sapid::harmonize_terms(
  dictionary = data.frame(
    original = c("DROPME", "KEEPME"),
    translated = c(NA_character_, "SWEET"),
    stringsAsFactors = FALSE
  ),
  x = c("dropme", "keepme")
)
expect_identical(h_na, c(NA_character_, "SWEET"))

prof_one <- data.frame(
  fraction = "fraction_1",
  session = "session_1",
  jury = "J1",
  taste_original = "AMER",
  taste_harmonized = "BITTER",
  value = 4,
  stringsAsFactors = FALSE
)
res_one <- load_consistent_profiles(
  prof_one,
  min_jury = 1L,
  normalize_panelists = TRUE
)
expect_identical(nrow(res_one), 1L)
expect_equal(res_one$value, 4)
expect_equal(res_one$sum, 4)
expect_equal(res_one$sum_taste, 4)
expect_identical(res_one$group, 1L)

expect_identical(length(pkendall_lut(4L)), 7L)

withr::with_tempdir({
  z_nowb <- build_test_xlsx(
    sheets_xml = list(
      paste0(
        "<worksheet><sheetData><row r=\"1\">",
        "<c r=\"A1\" t=\"inlineStr\"><is><t>x</t></is></c>",
        "</row></sheetData></worksheet>"
      )
    ),
    out_zip = file.path(getwd(), "nowb.xlsx")
  )
  w_nowb <- capture_warnings(
    tryCatch(read_xlsx_base(z_nowb, sheet = "Missing"), error = function(e) e)
  )
  expect_identical(length(w_nowb$warnings), 0L)
  expect_true(inherits(w_nowb$value, "error"))

  z_str_date <- build_test_xlsx(
    sheets_xml = list(
      paste0(
        "<worksheet><sheetData>",
        "<row r=\"1\"><c r=\"A1\" t=\"s\"><v>1</v></c></row>",
        "<row r=\"2\"><c r=\"A2\" t=\"s\" s=\"1\"><v>0</v></c></row>",
        "</sheetData></worksheet>"
      )
    ),
    extra_xml = list(
      "xl/sharedStrings.xml" = paste0(
        "<sst><si><t>100</t></si><si><t>val</t></si></sst>"
      ),
      "xl/styles.xml" = paste0(
        "<styleSheet><cellXfs count=\"2\">",
        "<xf numFmtId=\"0\"/><xf numFmtId=\"14\"/>",
        "</cellXfs></styleSheet>"
      )
    ),
    out_zip = file.path(getwd(), "str_date.xlsx")
  )
  df_sd <- read_xlsx_base(z_str_date, sheet = 1L)
  expect_equal(df_sd$val, 100)

  # Multi-run inlineStr with <rPh> and self-closing <numFmts/> + <cellXfs/>
  z_inline_self <- build_test_xlsx(
    sheets_xml = list(
      paste0(
        "<worksheet><sheetData>",
        "<row r=\"1\"><c r=\"A1\" t=\"inlineStr\"><is>",
        "<r><t>col</t></r><r><t>_a</t></r><rPh><t>ignore</t></rPh>",
        "</is></c></row>",
        "<row r=\"2\"><c r=\"A2\" t=\"inlineStr\"><is>",
        "<r><t>he</t></r><r><t>llo</t></r><rPh><t>ruby</t></rPh>",
        "</is></c></row>",
        "</sheetData></worksheet>"
      )
    ),
    extra_xml = list(
      "xl/styles.xml" = "<styleSheet><numFmts count=\"0\"/><cellXfs count=\"0\"/></styleSheet>"
    ),
    out_zip = file.path(getwd(), "inline_self.xlsx")
  )
  df_inline_self <- read_xlsx_base(z_inline_self, sheet = 1L)
  expect_identical(names(df_inline_self), "col_a")
  expect_identical(df_inline_self$col_a, "hello")
})

lbl1 <- order_numeric_labels("10")
expect_true(is.factor(lbl1))
expect_identical(levels(lbl1), "10")

df_piv <- data.frame(
  id = c("a", "b"),
  x = c(1, 2),
  stringsAsFactors = FALSE
)
rownames(df_piv) <- c("row_a", "row_b")
piv_no_name <- pivot_cols_long(df_piv, "id", "x", include_name = FALSE)
expect_false("name" %in% names(piv_no_name))
piv_num <- pivot_numeric_descriptors_long(df_piv)
expect_identical(rownames(piv_num), c("1", "2"))

dedup_div <- deduplicate_confident_candidates(
  conf_cand = data.frame(
    feature_id = c(1L, 2L),
    inchikey_2D = c("IK1", "IK1"),
    rt = c(1.01, 1.31),
    stringsAsFactors = FALSE
  ),
  df_ion_intensities = data.frame(
    id_ion = c(1L, 2L),
    intensity_ion = c(100, 200)
  ),
  rt_window = 0.2
)
expect_identical(sort(dedup_div$feature_id), c(1L, 2L))

expect_error(
  select_top_positive_correlations(
    corr_sig = data.frame(
      id_ion = 1L,
      id_taste = "BITTER",
      fractions = "1 2 3 4",
      correlation = 0.5,
      p_adjusted = 0.01,
      stringsAsFactors = FALSE
    ),
    candidates = data.frame(feature_id = 1L, score_final = 0.9),
    min_corr = 0.5,
    min_confidence = 0.4
  ),
  "No screened positive correlations"
)

top_fz <- select_top_positive_correlations(
  corr_sig = data.frame(
    id_ion = c(1L, 2L, 3L),
    id_taste = c("BITTER", "BITTER", "BITTER"),
    fractions = c("1 2 3 4 5 6 7 8 9 10", "1 2 3 4", "1 2 3 4"),
    correlation = c(0.85, 0.90, 0.88),
    p_adjusted = c(0.05, 0.01, 0.02),
    stringsAsFactors = FALSE
  ),
  candidates = data.frame(
    feature_id = c(1L, 2L, 3L),
    score_final = c(0.8, 0.8, NA_real_),
    stringsAsFactors = FALSE
  ),
  min_corr = 0.5,
  min_confidence = 0.4
)
expect_identical(nrow(top_fz), 10L)
expect_identical(unique(top_fz$id_ion), 1L)

top_mixed_guard <- select_top_positive_correlations(
  corr_sig = data.frame(
    id_ion = c(1L, 2L),
    id_taste = c("BITTER", "BITTER"),
    fractions = c("1 2 3 4", "1 2 3 4"),
    correlation = c(0.85, 0.85),
    p_adjusted = c(0.05, 0.01),
    stringsAsFactors = FALSE
  ),
  candidates = data.frame(
    feature_id = c(1L, 2L),
    score_final = c(0.8, 0.5),
    stringsAsFactors = FALSE
  ),
  min_corr = 0.5,
  min_confidence = 0.4
)
expect_identical(unique(top_mixed_guard$id_ion), 1L)

top_pa <- select_top_positive_correlations(
  corr_sig = data.frame(
    id_ion = c(1L, 2L),
    id_taste = c("BITTER", "BITTER"),
    fractions = c("1 2 3", "1 2 3 4"),
    correlation = c(0.85, 0.85),
    p_adjusted = c(0.01, 0.05),
    stringsAsFactors = FALSE
  ),
  candidates = data.frame(
    feature_id = c(1L, 2L),
    score_final = c(0.8, 0.8),
    stringsAsFactors = FALSE
  ),
  min_corr = 0.5,
  min_confidence = 0.4
)
expect_identical(nrow(top_pa), 3L)
expect_identical(unique(top_pa$id_ion), 1L)

prof_other <- build_correlation_profile_data(
  df_merged_pos = data.frame(
    fraction = c(1, 2),
    intensity_taste = c(2, 3),
    intensity_ion = c(10, 20),
    id_taste = c("BITTER", "BITTER"),
    id_ion = c(1L, 1L),
    stringsAsFactors = FALSE
  ),
  df_taste_intensities = data.frame(
    fraction = c(1, 2, 1),
    intensity_taste = c(2, 3, 1),
    id_taste = c("BITTER", "BITTER", "SWEET"),
    stringsAsFactors = FALSE
  ),
  df_ion_intensities = data.frame(
    fraction = c(1, 2),
    id_ion = c(1L, 1L),
    intensity_ion = c(10, 20),
    stringsAsFactors = FALSE
  )
)
expect_identical(levels(prof_other$taste), c("OTHER", "BITTER"))

# 11. All inst/scripts/*.R parse cleanly and reference exported sapid functions
scripts_dir <- system.file("scripts", package = "sapid")
if (nzchar(scripts_dir)) {
  script_files <- list.files(
    scripts_dir,
    pattern = "\\.R$",
    recursive = TRUE,
    full.names = TRUE
  )
  expect_identical(length(script_files), 18L)
  exported <- getNamespaceExports("sapid")
  for (sf in script_files) {
    parsed <- parse(file = sf, keep.source = FALSE)
    expect_true(length(parsed) > 0L, info = basename(sf))
    txt <- paste(readLines(sf, warn = FALSE), collapse = "\n")
    m <- regmatches(txt, regexec("sapid::([A-Za-z0-9_.]+)\\s*\\(", txt))[[1L]]
    expect_true(length(m) == 2L, info = basename(sf))
    expect_true(m[2L] %in% exported, info = paste(basename(sf), m[2L]))
  }
}
