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
check_required_cols <- get("check_required_cols", envir = ns)
correlate_ion_taste_intensities <- get(
  "correlate_ion_taste_intensities",
  envir = ns
)
fit_afc_psychometric <- get("fit_afc_psychometric", envir = ns)
load_consistent_profiles <- get("load_consistent_profiles", envir = ns)
plot_chasselas_variation <- get("plot_chasselas_variation", envir = ns)
plot_napping <- get("plot_napping", envir = ns)
prepare_informed_tasting_plot_data <- get(
  "prepare_informed_tasting_plot_data",
  envir = ns
)
read_xlsx_base <- get("read_xlsx_base", envir = ns)
select_top_positive_correlations <- get(
  "select_top_positive_correlations",
  envir = ns
)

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
expect_error(
  suppressWarnings(
    prepare_informed_tasting_plot_data(
      file_fractions_mass = data.frame(label = "M_99", mass = 1.0),
      file_taste_informed = prof_it,
      min_panelists = 2L
    )
  ),
  "plot_informed_tasting\\(\\): no fractions matched mass table\\."
)
expect_error(
  prepare_informed_tasting_plot_data(
    file_fractions_mass = data.frame(
      label = c("M_1", "M_2"),
      mass = c(0, 0)
    ),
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
      fractions.x = "32 33 34",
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
  "No significant positive correlations passed the filtering thresholds"
)

# 10. All inst/scripts/*.R parse cleanly and reference exported sapid functions
scripts_dir <- system.file("scripts", package = "sapid")
if (nzchar(scripts_dir)) {
  script_files <- list.files(
    scripts_dir,
    pattern = "\\.R$",
    recursive = TRUE,
    full.names = TRUE
  )
  expect_identical(length(script_files), 17L)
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
