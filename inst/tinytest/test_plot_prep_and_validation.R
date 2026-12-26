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
load_session <- get("load_session", envir = ns)
load_consistent_profiles <- get("load_consistent_profiles", envir = ns)
plot_chromatograms <- get("plot_chromatograms", envir = ns)
prepare_chemical_profiles <- get("prepare_chemical_profiles", envir = ns)
plot_profiles <- get("plot_profiles", envir = ns)
plot_concentration <- get("plot_concentration", envir = ns)
plot_descriptors_network <- get("plot_descriptors_network", envir = ns)
plot_informed_tasting <- get("plot_informed_tasting", envir = ns)
plot_matrices <- get("plot_matrices", envir = ns)
plot_chasselas_modulation <- get("plot_chasselas_modulation", envir = ns)
plot_chasselas_variation <- get("plot_chasselas_variation", envir = ns)

prep_profiles_sensory <- get("prepare_profiles_sensory_data", envir = ns)
prep_profiles <- get("prepare_profiles_plot_data", envir = ns)
prep_conc <- get("prepare_concentration_plot_data", envir = ns)
prep_informed <- get("prepare_informed_tasting_plot_data", envir = ns)
prep_network <- get("prepare_descriptors_network_plot_data", envir = ns)
prep_modulation <- get("prepare_chasselas_modulation_plot_data", envir = ns)
sign_test_pvalue <- get("sign_test_pvalue", envir = ns)

# 1. Upfront validation: load_session()
expect_error(
  load_session(".", list(date = 20210412, cluster = 6), "bogus"),
  "should be one of"
)
expect_error(
  load_session(".", list(date = 20210412), "profiles"),
  "session_info"
)
expect_error(
  load_session(".", "not_a_list", "profiles"),
  "session_info"
)
expect_error(
  load_session(
    ".",
    list(date = 20210412, cluster = 6, product_name = ""),
    "chasselas"
  ),
  "product_name"
)

# 2. Upfront validation: load_consistent_profiles()
data(profiles, package = "sapid")
expect_error(
  load_consistent_profiles(profiles, min_jury = 0),
  "min_jury"
)
expect_error(
  load_consistent_profiles(profiles, min_jury = NA_real_),
  "min_jury"
)
expect_error(
  load_consistent_profiles(data.frame(fraction = "f1", value = 1)),
  "missing required column\\(s\\): session, jury, taste_original, taste_harmonized"
)

# 3. Upfront validation: plot_chromatograms() & prepare_chemical_profiles()
expect_error(
  plot_chromatograms(input_groups = data.frame(rowname = "1")),
  "missing required column\\(s\\): group"
)
withr::with_tempdir({
  mz_dir <- file.path(getwd(), "mz")
  dir.create(mz_dir)
  writeLines("<mzML/>", file.path(mz_dir, "a.mzML"))
  writeLines("<mzML/>", file.path(mz_dir, "b.mzML"))

  expect_error(
    plot_chromatograms(
      input_dir = mz_dir,
      raw_index = 5L,
      fractions_indices = 1L,
      output = file.path(getwd(), "c.pdf")
    ),
    "raw_index"
  )
  expect_error(
    plot_chromatograms(
      input_dir = mz_dir,
      raw_index = 1L,
      fractions_indices = c(1L, 9L),
      output = file.path(getwd(), "c.pdf")
    ),
    "fractions_indices"
  )
  expect_error(
    prepare_chemical_profiles(
      mzmls_dir = mz_dir,
      start_extract = 0L,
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
      end_extract = 1L,
      start_fractions = 1L,
      end_fractions = 10L
    ),
    "end_fractions"
  )
})

# 4. Upfront validation: plot_* functions
expect_error(
  plot_concentration(
    input = data.frame(concentration = 1, jury = "j1"),
    output = tempfile(fileext = ".pdf")
  ),
  "missing required column"
)
expect_error(
  plot_concentration(
    input = data.frame(
      concentration = numeric(0),
      jury = character(0),
      taste = character(0),
      value = numeric(0),
      afc_correct = numeric(0),
      afc_total = numeric(0)
    ),
    output = tempfile(fileext = ".pdf")
  ),
  "empty"
)
expect_error(
  plot_concentration(
    input = data.frame(
      concentration = c(1, 2),
      jury = c("j1", "j2"),
      taste = c("BITTER", "BITTER"),
      value = c(NA_real_, NA_real_),
      afc_correct = c(2, 3),
      afc_total = c(5, 5),
      stringsAsFactors = FALSE
    ),
    output = tempfile(fileext = ".pdf")
  ),
  "no non-missing panel intensity ratings"
)

expect_error(
  plot_descriptors_network(
    input = data.frame(fraction = "f1", jury = "j1"),
    output = tempfile(fileext = ".pdf")
  ),
  "missing required column"
)
expect_error(
  plot_descriptors_network(
    input = data.frame(
      fraction = "f1",
      jury = "j1",
      taste_original = "amer",
      taste_harmonized = "BITTER",
      stringsAsFactors = FALSE
    ),
    output = tempfile(fileext = ".pdf")
  ),
  "at least 2 panelists"
)
expect_error(
  plot_descriptors_network(
    input = data.frame(
      fraction = character(0),
      jury = character(0),
      taste_original = character(0),
      taste_harmonized = character(0)
    ),
    output = tempfile(fileext = ".pdf")
  ),
  "empty"
)
expect_error(
  plot_descriptors_network(
    input = data.frame(
      fraction = "f1",
      jury = "j1",
      taste_original = "amer",
      taste_harmonized = "",
      stringsAsFactors = FALSE
    ),
    output = tempfile(fileext = ".pdf")
  ),
  "no harmonized descriptors"
)

expect_error(
  plot_informed_tasting(
    file_fractions_mass = data.frame(label = character(0), mass = numeric(0)),
    mass_weighted = TRUE,
    output = tempfile(fileext = ".pdf")
  ),
  "fraction mass table is empty"
)
expect_error(
  plot_informed_tasting(
    file_fractions_mass = data.frame(label = "M_17", mass = 1),
    file_taste_raw = data.frame(
      concentration = 3.10,
      jury = "jury_01",
      taste = "amer",
      value = 0,
      stringsAsFactors = FALSE
    ),
    output = tempfile(fileext = ".pdf")
  ),
  "total raw tasting intensity must be positive"
)
expect_error(
  plot_informed_tasting(
    file_fractions_mass = data.frame(label = "M_17", mass = 1),
    file_taste_informed = data.frame(
      fraction = "fraction_17",
      session = "session_01",
      jury = "jury_01",
      taste_original = "AMER",
      taste_harmonized = "BITTER",
      value = 1,
      stringsAsFactors = FALSE
    ),
    min_panelists = 2,
    output = tempfile(fileext = ".pdf")
  ),
  "no consistent sensory profiles remain"
)

expect_error(
  plot_matrices(
    input = data.frame(fraction = "f1", jury = "j1"),
    output = tempfile(fileext = ".pdf")
  ),
  "missing required column"
)
expect_error(
  plot_matrices(
    input = profiles[0L, , drop = FALSE],
    output = tempfile(fileext = ".pdf")
  ),
  "empty"
)
expect_error(
  plot_matrices(
    input = data.frame(
      fraction = "fraction_17",
      jury = "jury_01",
      taste_original = "SALTY",
      taste_harmonized = "SALTY",
      value = 2,
      stringsAsFactors = FALSE
    ),
    output = tempfile(fileext = ".pdf")
  ),
  "no rows found for taste_original == 'AMER'"
)
expect_error(
  plot_matrices(
    input = data.frame(
      fraction = "fraction_abc",
      jury = "jury_01",
      taste_original = "AMER",
      taste_harmonized = "BITTER",
      value = 2,
      stringsAsFactors = FALSE
    ),
    output = tempfile(fileext = ".pdf")
  ),
  "non-numeric fraction or jury identifier"
)
expect_error(
  plot_matrices(
    input = data.frame(
      fraction = "fraction_17",
      jury = "jury_01",
      taste_original = "AMER",
      taste_harmonized = "BITTER",
      value = "abc",
      stringsAsFactors = FALSE
    ),
    output = tempfile(fileext = ".pdf")
  ),
  "non-numeric rating value"
)

expect_error(
  plot_chasselas_modulation(
    input = data.frame(
      date = character(0),
      jury = character(0),
      session = character(0),
      taste = character(0),
      product = character(0),
      value = numeric(0)
    ),
    output = tempfile(fileext = ".pdf")
  ),
  "empty"
)
expect_error(
  plot_chasselas_modulation(
    input = data.frame(
      date = c("d1", "d1"),
      jury = c("j1", "j1"),
      session = c("session_01", "session_01"),
      taste = c("unknown_taste", "unknown_taste"),
      product = c("product_1before", "product_2after"),
      value = c(2, 4),
      stringsAsFactors = FALSE
    ),
    output = tempfile(fileext = ".pdf")
  ),
  "no rows match Chasselas taste"
)
expect_error(
  plot_chasselas_modulation(
    input = data.frame(date = "d1", jury = "j1"),
    output = tempfile(fileext = ".pdf")
  ),
  "missing required column"
)
expect_error(
  plot_chasselas_modulation(
    input = data.frame(
      date = "d1",
      jury = "j1",
      session = "session_01",
      taste = "bitterness",
      product = "product_1before",
      value = 2,
      stringsAsFactors = FALSE
    ),
    output = tempfile(fileext = ".pdf")
  ),
  "product_1before"
)
expect_error(
  plot_chasselas_modulation(
    input = data.frame(
      date = c("d1", "d1"),
      jury = c("j1", "j1"),
      session = c("session_99", "session_99"),
      taste = c("bitterness", "bitterness"),
      product = c("product_1before", "product_2after"),
      value = c(2, 4),
      stringsAsFactors = FALSE
    ),
    output = tempfile(fileext = ".pdf")
  ),
  "unrecognized session"
)

expect_error(
  plot_chasselas_variation(
    input = data.frame(jury = "j1"),
    output_jury = tempfile(fileext = ".pdf"),
    output_session = tempfile(fileext = ".pdf")
  ),
  "missing required column"
)
expect_error(
  plot_chasselas_variation(
    input = data.frame(
      jury = "j1",
      session = "s1",
      taste = "bitterness",
      product = "product_1before",
      value = 2,
      stringsAsFactors = FALSE
    ),
    output_jury = tempfile(fileext = ".pdf"),
    output_session = tempfile(fileext = ".pdf")
  ),
  ">= 3 baseline ratings"
)

# 5. Pure prepare_*_plot_data() numerical unit tests
# 5a. prepare_profiles_sensory_data() & prepare_profiles_plot_data()
sens_res <- prep_profiles_sensory()
expect_true(is.factor(sens_res$sens_distinct$fraction))
expect_identical(
  levels(sens_res$sens_distinct$fraction)[1:3],
  c("17", "18", "19")
)
# Per-taster means of 0-10 ratings stay on the rating scale
expect_true(all(sens_res$sens_distinct$intensity >= 0))
expect_true(any(sens_res$sens_distinct$intensity > 0))
expect_true(all(sens_res$sens_distinct$intensity <= 10))
expect_error(
  prep_profiles_sensory(
    data.frame(
      fraction = "fraction_17",
      session = "session_01",
      jury = "jury_01",
      taste_original = "AMER",
      taste_harmonized = "BITTER",
      value = 1,
      stringsAsFactors = FALSE
    )
  ),
  "no consistent sensory profiles"
)

withr::with_tempdir({
  data("cascade_annotations", package = "cascade")
  data("cascade_features", package = "cascade")
  data("cascade_features_informed", package = "cascade")
  data("cascade_features_not_informed", package = "cascade")

  fids <- unique(cascade_features_informed$feature_id)[1:5]
  feat_sub <- subset(cascade_features, id %in% fids)
  ann_sub <- subset(cascade_annotations, feature_id %in% fids)
  feat_path <- file.path(getwd(), "features.csv")
  ann_path <- file.path(getwd(), "annotations.tsv")
  peaks_dir <- file.path(getwd(), "peaks")
  dir.create(peaks_dir)
  data.table::fwrite(feat_sub, feat_path)
  data.table::fwrite(ann_sub, ann_path, sep = "\t")
  expect_error(
    prep_profiles(
      annotation_path_fractions = ann_path,
      features_path_fractions = feat_path,
      peaks_dir_fractions = peaks_dir
    ),
    "expected matching non-empty CAD"
  )
})

# 5b. prepare_concentration_plot_data()
conc_toy <- data.frame(
  concentration = c(0.1, 0.1, 0.1, 1.0, 1.0, 1.0),
  jury = c("j1", "j1", "j2", "j1", "j2", "j2"),
  taste = c("BITTER", "SOUR", "BITTER", "BITTER", "BITTER", "SOUR"),
  value = c(2, 2, 4, 6, 8, 4),
  afc_correct = c(2, 2, 2, 9, 9, 9),
  afc_total = c(10, 10, 10, 10, 10, 10),
  stringsAsFactors = FALSE
)
conc_res <- prep_conc(conc_toy, afc_m = 3L)
# panel_ratings deduplicates by (concentration, jury, value):
# (0.1, j1, 2) appears twice -> 6 rows collapse to 5
expect_identical(nrow(conc_res$panel_ratings), 5L)
# Proportion of correct 3-AFC answers on the bundled data: 5 and 9 of 12
conc_afc <- prep_conc()$afc_unique
expect_equal(
  conc_afc$correct_percent[conc_afc$concentration %in% c(0.01, 0.62)],
  c(5, 9) / 12
)
# Counts within a concentration must agree: they are panel totals
conc_mixed <- conc_toy
conc_mixed$afc_correct[2L] <- 1
expect_error(prep_conc(conc_mixed), "panel totals")
# A juror never correct has no row, and still counts in the panel of 10
expect_identical(conc_res$panel_n$label, c("2/10", "2/10"))
# Ratings exist for correct answers only: panel A states how many there are
expect_identical(
  as.integer(sub("/.*", "", prep_conc()$panel_n$label)),
  prep_conc()$afc_unique$afc_correct
)
conc_n <- prep_conc()$panel_n
expect_identical(conc_n$label[conc_n$concentration == 0.01], "5/12")
expect_identical(conc_n$label[conc_n$concentration == 6.21], "12/12")
b1 <- conc_res$counted[
  conc_res$counted$concentration == 1.0 & conc_res$counted$taste == "BITTER",
]
expect_identical(b1$n, 2)
expect_equal(b1$value, 7, tolerance = 1e-12)
expect_equal(b1$m, 14, tolerance = 1e-12)
expect_equal(conc_res$afc_fit$gamma, 1 / 3, tolerance = 1e-12)
expect_equal(conc_res$afc_fit$p_threshold, 2 / 3, tolerance = 1e-12)

# 5c. prepare_informed_tasting_plot_data(): exact reconstitution
masses_toy <- data.frame(
  label = c("M_17", "M_18"),
  mass = c(10, 30),
  stringsAsFactors = FALSE
)
raw_toy <- data.frame(
  concentration = c(3.10, 3.10, 1.00),
  jury = c("jury_01", "jury_02", "jury_01"),
  taste = c("amer", "astringence moyenne", "amer"),
  value = c(3, 1, 5),
  stringsAsFactors = FALSE
)
prof_toy <- data.frame(
  fraction = c(
    "fraction_17",
    "fraction_17",
    "fraction_18",
    "fraction_18",
    "fraction_19",
    "fraction_19"
  ),
  session = rep("session_01", 6L),
  jury = rep(c("jury_01", "jury_02"), 3L),
  taste_original = c(
    "AMER",
    "AMER",
    "ASTRINGENT",
    "ASTRINGENT",
    "AMER",
    "AMER"
  ),
  taste_harmonized = c(
    "BITTER",
    "BITTER",
    "ASTRINGENT",
    "ASTRINGENT",
    "BITTER",
    "BITTER"
  ),
  value = c(2, 2, 1, 1, 5, 5),
  stringsAsFactors = FALSE
)
# Unweighted by default: BITTER 2 + 5, ASTRINGENT 1, masses not used
inf_plain <- prep_informed(
  file_taste_raw = raw_toy,
  file_taste_informed = prof_toy,
  normalize_panelists = FALSE
)$taste_informed
expect_identical(inf_plain$taste, c("BITTER", "ASTRINGENT"))
expect_equal(inf_plain$value, c(7, 1) / 8, tolerance = 1e-12)
inf_warn <- capture_warnings(
  prep_informed(
    file_fractions_mass = masses_toy,
    mass_weighted = TRUE,
    file_taste_raw = raw_toy,
    file_taste_informed = prof_toy,
    min_panelists = 2L,
    normalize_panelists = FALSE,
    raw_concentration = 3.10
  )
)
expect_true(any(grepl("fraction_19", inf_warn$warnings)))
inf_res <- inf_warn$value

# Dictionary harmonization works across concentrations and palette/legend cover
# descriptors present only in taste_raw
inf_621 <- prep_informed(
  file_taste_informed = prof_toy,
  raw_concentration = 6.21,
  normalize_panelists = FALSE
)
expect_identical(sort(inf_621$taste_raw$taste), c("BITTER", "METALLIC"))
expect_true(all(c("BITTER", "METALLIC") %in% names(inf_621$colors)))

inf_062 <- prep_informed(
  file_taste_informed = prof_toy,
  raw_concentration = 0.62,
  normalize_panelists = FALSE
)
expect_identical(sort(inf_062$taste_raw$taste), c("ACID", "BITTER", "VOLUME"))
c062 <- concentration_afc[
  abs(concentration_afc$concentration - 0.62) < 1e-9,
  ,
  drop = FALSE
]
j6_062 <- c062$value[c062$jury == "jury_06"][1L]
j11_062 <- c062$value[c062$jury == "jury_11"][1L]
other_bitter <- sum(c062$value[
  !(c062$jury %in% c("jury_06", "jury_11")) & c062$taste == "amer"
])
tot_062 <- other_bitter + j6_062 + j11_062
expect_equal(
  inf_062$taste_raw$value[inf_062$taste_raw$taste == "VOLUME"],
  (j6_062 / 2) / tot_062,
  tolerance = 1e-12
)
expect_equal(
  inf_062$taste_raw$value[inf_062$taste_raw$taste == "BITTER"],
  (other_bitter + j6_062 / 2 + j11_062 / 2) / tot_062,
  tolerance = 1e-12
)

raw_extra <- data.frame(
  concentration = c(3.10, 3.10),
  jury = c("jury_01", "jury_02"),
  taste = c("amer", "salé"),
  value = c(2, 2),
  stringsAsFactors = FALSE
)
prof_bitter_only <- prof_toy[
  prof_toy$taste_harmonized == "BITTER",
  ,
  drop = FALSE
]
inf_extra <- prep_informed(
  file_taste_raw = raw_extra,
  file_taste_informed = prof_bitter_only,
  normalize_panelists = FALSE
)
expect_identical(names(inf_extra$colors)[1L], "BITTER")
expect_true("SALTY" %in% names(inf_extra$colors))
expect_false(is.na(inf_extra$colors[["SALTY"]]))
out_extra_pdf <- tempfile(fileext = ".pdf")
on.exit(unlink(out_extra_pdf), add = TRUE)
expect_identical(
  plot_informed_tasting(
    file_taste_raw = raw_extra,
    file_taste_informed = prof_bitter_only,
    output = out_extra_pdf,
    normalize_panelists = FALSE
  ),
  out_extra_pdf
)
expect_true(file.exists(out_extra_pdf) && file.info(out_extra_pdf)$size > 0)

# Custom unmapped descriptor is kept, blanked terms are dropped, and dropping
# all raw descriptors errors loudly
raw_custom <- data.frame(
  concentration = c(3.10, 3.10, 3.10),
  jury = c("jury_01", "jury_02", "jury_03"),
  taste = c("MYCUSTOMTASTE", "aqueux", "acqueux"),
  value = c(2, 2, 2),
  stringsAsFactors = FALSE
)
inf_custom <- prep_informed(
  file_taste_raw = raw_custom,
  file_taste_informed = prof_bitter_only,
  normalize_panelists = FALSE
)
expect_identical(inf_custom$taste_raw$taste, "MYCUSTOMTASTE")
expect_true("MYCUSTOMTASTE" %in% names(inf_custom$colors))
expect_error(
  prep_informed(
    file_taste_raw = raw_custom[2:3, , drop = FALSE],
    file_taste_informed = prof_bitter_only,
    normalize_panelists = FALSE
  ),
  "no harmonized raw tasting descriptors remain"
)

# Negated phrases drop their negated term rather than flipping polarity;
# accent folding works both ways and custom fallback uppercases case variants
inf_012 <- prep_informed(
  file_taste_informed = prof_toy,
  raw_concentration = 0.12,
  normalize_panelists = FALSE
)
expect_identical(sort(inf_012$taste_raw$taste), c("ACID", "BITTER", "VOLUME"))
expect_false("FATTY" %in% inf_012$taste_raw$taste)

raw_neg_acc <- data.frame(
  concentration = rep(3.10, 7L),
  jury = paste0("jury_0", 1:7),
  taste = c(
    "pas amer",
    "pas de gras",
    "papier mouille",
    "metalique",
    "volupte",
    "custom",
    "Custom"
  ),
  value = rep(2, 7L),
  stringsAsFactors = FALSE
)
inf_na <- prep_informed(
  file_taste_raw = raw_neg_acc,
  file_taste_informed = prof_bitter_only,
  normalize_panelists = FALSE
)
expect_identical(
  sort(inf_na$taste_raw$taste),
  c("CARTON", "CUSTOM", "METALLIC", "MOUTHFILLING")
)
expect_false("BITTER" %in% inf_na$taste_raw$taste)
expect_equal(
  inf_na$taste_raw$value[inf_na$taste_raw$taste == "CUSTOM"],
  4 / 10,
  tolerance = 1e-12
)

# Lowercase accented specific terms, unmarked UTF-8, whitespace/partial
# specific matches, punctuation delimiters, and clause-scoped negations
harm_cls <- get("harmonize_classical_tastes", envir = asNamespace("sapid"))
unmarked_spec <- c("PAPIER_MOUILL\u00c9", "tr\u00e8s_amer")
Encoding(unmarked_spec) <- "unknown"
pos_cases <- list(
  list("l\u00e9g\u00e8re_amertume", "BITTER"),
  list("tr\u00e8s_amer", "BITTER"),
  list("papier_mouill\u00e9", "CARTON"),
  list("go\u00fbt_citronn\u00e9", "LEMON"),
  list(unmarked_spec[[1L]], "CARTON"),
  list(unmarked_spec[[2L]], "BITTER"),
  list("  papier mouille  ", "CARTON"),
  list("tanin et papier mouille", c("ASTRINGENT", "CARTON")),
  list("amer, astringent", c("BITTER", "ASTRINGENT")),
  list("amer; acide", c("BITTER", "ACID")),
  list("amer.", "BITTER"),
  list("amer/acide", c("BITTER", "ACID")),
  list("(amer)", "BITTER"),
  list("amer, pas de gras", "BITTER"),
  list("pas de gras, amer", "BITTER"),
  list("amer sans acidite", "BITTER"),
  list("pas amer/acide", "ACID"),
  list("pas amer - acide", "ACID"),
  list("pas de gras : amer", "BITTER"),
  list("pas_amer_mais_acide", "ACID"),
  list("pas_amer_et_acide", "ACID"),
  list("pas_amer_puis_acide", "ACID"),
  list("pas_de_gras_et_amer", "BITTER"),
  list("sans_amer_et_acide", "ACID"),
  list("moins_amer_mais_acide", "ACID"),
  list("amer, non-sucr\u00e9", "BITTER"),
  list("amer (non-sucr\u00e9)", "BITTER"),
  list("amer-acide", c("BITTER", "ACID")),
  list("amer-non sucr\u00e9", "BITTER"),
  list("amer, , astringent", c("BITTER", "ASTRINGENT")),
  list("amer, pas (acide)", "BITTER"),
  list("amer, moins (acide et sucre)", "BITTER"),
  list("pas (acide) mais sucre", "SWEET"),
  list("amer (pas (du tout) acide)", "BITTER"),
  list("amer (sans (aucun) acide)", "BITTER"),
  list("amer (pas (tr\u00e8s) acide)", "BITTER"),
  list("amer (acidite aucune (note))", "BITTER"),
  list("acide-pas (ou peu)-amer", "ACID"),
  list("acide-pas (ou peu) - amer", "ACID"),
  list("acide (pas amer)-sucre", c("ACID", "SWEET")),
  list("acide (pas amer) - sucre", c("ACID", "SWEET")),
  list("pas (amer) - acide", "ACID"),
  list("pas - amer - acide", "ACID"),
  list("amertume-aucune - acide", "ACID"),
  list("amertume - aucune - acide", "ACID"),
  list("amertume / aucune / acide", "ACID"),
  list("amer, acidite-aucune", "BITTER"),
  list("amer, acidite: aucune", "BITTER"),
  list("amer, gras (aucun)", "BITTER"),
  list("amer, aucun (acide)", "BITTER"),
  list("amer (aucun) acide", "ACID"),
  list("amer / (aucun) acide", "ACID"),
  list("amer, acide ((aucun))", "BITTER"),
  list("amer, acidite (en bouche) (aucun)", "BITTER"),
  list("amer, pas - (pas d'acide) - sucre", "BITTER"),
  list("pas vraiment (amer) - acide", "ACID"),
  list("note aucune - amer", "BITTER"),
  list("amer sucre (aucun)", "BITTER"),
  list("amer, pas - aucun - sucre", "BITTER"),
  list("amer, acide - pas - aucun - sucre", c("BITTER", "ACID")),
  list("amer, aucun (pas d'acide) - sucre", "BITTER"),
  list("amer, aucun - (pas d'acide) - sucre", "BITTER"),
  list("amer, (aucun) (pas d'acide) - sucre", "BITTER"),
  list("amer, (aucun) note pas d'acide - sucre", c("BITTER", "SWEET")),
  list("amer, (aucun) note pas de - sucre", "BITTER"),
  list("amer, pas d'acide - aucun - sucre", "BITTER"),
  list("amer, (pas d'acide) (aucun)", "BITTER"),
  list("amer, (pas d'acide) aucun - sucre", "BITTER"),
  list("amer, acide, pas d'amertume - aucun", c("BITTER", "ACID")),
  list("amer, note(s) (aucune)", "BITTER"),
  list("amer, (en bouche), (aucun)", "BITTER"),
  list("amer, (pas) - acide", "BITTER"),
  list("amer, (pas de) sucre", "BITTER"),
  list("amer, (pas d') acide", "BITTER"),
  list("amer (acide et pas) sucre", c("BITTER", "ACID")),
  list("amer (pas d'acide) sucre", c("BITTER", "SWEET")),
  list("amer, acide ((aucun) (en bouche))", "BITTER"),
  list("amer, acide (aucun - (en bouche))", "BITTER"),
  list("amer, pas de gras pas de - sucre", "BITTER"),
  list("amer, pas acide pas - sucre", "BITTER"),
  list("amer, pas d'acide (pas) - sucre", "BITTER"),
  list("amer, pas - acide pas - sucre", "BITTER"),
  list("amer, pas - acide (pas) - sucre", "BITTER"),
  list("amer, (pas) acide (pas) - sucre", "BITTER"),
  list("amer, (pas) acide pas - sucre", "BITTER"),
  list("amer, (pas acide pas) - sucre", "BITTER"),
  list("amer, (pas acide (pas)) - sucre", "BITTER"),
  list("amer, pas (acide, pas) - sucre", "BITTER"),
  list("amer, pas (acide) (pas) - sucre", "BITTER"),
  list("amer, pas d'acide (aucun) - sucre", "BITTER"),
  list("amer, pas d'acide (sans) - sucre", "BITTER"),
  list("amer, pas acide sans - sucre", "BITTER"),
  list("amer (pas de volume) (aucun)", "BITTER"),
  list("note(s) (aucune) - amer", "BITTER"),
  list("((aucun) acide) - sucre", "SWEET"),
  list("pas (sans acide) amer - sucre", "SWEET"),
  list("terre de silice", "MOUTHFILLING")
)
for (tc in pos_cases) {
  df_tc <- data.frame(
    concentration = 3.10,
    jury = "jury_01",
    taste = tc[[1L]],
    value = 2,
    stringsAsFactors = FALSE
  )
  expect_identical(sort(harm_cls(df_tc)$taste), sort(tc[[2L]]))
}
drop_cases <- c(
  "sans gout amer",
  "pas de gout amer",
  "aucun gout amer",
  "pas vraiment amer",
  "ne pas sentir amer",
  "pas beaucoup de volume",
  "pas assez amer",
  "pas un peu amer",
  "pas amer ni acide",
  "gras aucun",
  "leger, pas amer",
  "inconnu pas amer",
  "non-amer",
  "sans-amertume",
  "pas-sal\u00e9",
  "non/amer",
  "aucun(e) amertume",
  "pas (ou peu) amer",
  "pas (vraiment) amer",
  "sans arri\u00e8re-go\u00fbt amer",
  "sans (amer)",
  "pas (amer)",
  "moins (amer)",
  "aucun (amer)",
  "non (amer)",
  "pas de volume, un peu leger",
  "pas_amer, leger",
  "gras_aucun, leger",
  "gras-aucun, leger",
  "amertume_aucune, leger",
  "pas de vol, leger",
  "gras aucun (ou presque)",
  "acidite aucune (note)",
  "non-(tres)-amer",
  "pas (vraiment)-amer",
  "pas (ou peu)-amer",
  "sans-(vraiment)-amertume",
  "aucun(e)(s)-amer",
  "non-(tres) - amer",
  "pas (vraiment) - amer",
  "pas (ou peu) - amer",
  "pas (ou peu) / amer",
  "sans-(vraiment) - amertume",
  "pas - de - sucre",
  "pas de - sucre",
  "pas de / sucre",
  "pas vraiment - amer",
  "aucun - amer",
  "amertume-aucune",
  "amertume: aucune",
  "amertume, aucune",
  "amertume; aucune",
  "amertume (aucune)",
  "gras (aucun)",
  "amer ((aucun))",
  "amer (((aucun)))",
  "amer (en bouche) (aucun)",
  "amer (en bouche) - aucun",
  "aucun (pas d'acide) - amer",
  "pas (sans acide) - amer",
  "(aucun) acide",
  "(aucun) - amer",
  "(pas) amer",
  "((pas)) amer",
  "(pas, ) amer",
  "(sans) amertume",
  "(non) sucr\u00e9",
  "amer, ((aucun) (note))",
  "amer, ((aucun) (en bouche))",
  "pas de volume amer",
  "pas de vol amer"
)
df_drop <- data.frame(
  concentration = 3.10,
  jury = paste0("j", seq_along(c("amer", drop_cases))),
  taste = c("amer", drop_cases),
  value = 2,
  stringsAsFactors = FALSE
)
expect_identical(harm_cls(df_drop)$taste, "BITTER")

# Mixed UTF-8 and unknown-encoding padded byte strings do not crash trimws()
b_sp <- rawToChar(charToRaw("  pas-sucr\u00e9  "))
Encoding(b_sp) <- "unknown"
df_mix <- data.frame(
  concentration = 1,
  jury = c("j1", "j2"),
  taste = c("sal\u00e9", b_sp),
  value = 1,
  stringsAsFactors = FALSE
)
expect_identical(harm_cls(df_mix)$taste, "SALTY")

# Factor concentration and value columns match by label, not factor code
raw_fac <- data.frame(
  concentration = factor(c("0.1", "1.0", "10.0")),
  jury = factor(c("jury_01", "jury_02", "jury_03")),
  taste = factor(c("acide", "amer", "sucre")),
  value = factor(c("2", "5", "8")),
  stringsAsFactors = TRUE
)
inf_fac <- prep_informed(
  file_taste_raw = raw_fac,
  file_taste_informed = prof_bitter_only,
  raw_concentration = 1.0,
  normalize_panelists = FALSE
)
expect_identical(inf_fac$taste_raw$taste, "BITTER")
expect_equal(
  inf_res$taste_raw$value[inf_res$taste_raw$taste == "BITTER"],
  0.75,
  tolerance = 1e-12
)
expect_equal(
  inf_res$taste_raw$value[inf_res$taste_raw$taste == "ASTRINGENT"],
  0.25,
  tolerance = 1e-12
)
# f17 BITTER mean = 2 * mass 10 = 20; f18 ASTRINGENT mean = 1 * mass 30 = 30
expect_equal(
  inf_res$taste_informed$value[inf_res$taste_informed$taste == "ASTRINGENT"],
  0.6,
  tolerance = 1e-12
)
expect_equal(
  inf_res$taste_informed$value[inf_res$taste_informed$taste == "BITTER"],
  0.4,
  tolerance = 1e-12
)
# A larger panel on one fraction does not change the reconstitution
prof_toy_18 <- prof_toy[prof_toy$fraction == "fraction_18", ]
prof_toy_18$jury <- c("jury_03", "jury_04")
inf_large <- suppressWarnings(prep_informed(
  file_fractions_mass = masses_toy,
  mass_weighted = TRUE,
  file_taste_raw = raw_toy,
  file_taste_informed = rbind(prof_toy, prof_toy_18),
  min_panelists = 2L,
  normalize_panelists = FALSE,
  raw_concentration = 3.10
))
expect_equal(inf_large$taste_informed$value, inf_res$taste_informed$value)
# A juror's single rating is shared between the descriptors that juror gave
inf_split <- prep_informed(
  file_taste_raw = data.frame(
    concentration = 3.10,
    jury = c("jury_01", "jury_01", "jury_02"),
    taste = c("amer", "astringence moyenne", "amer"),
    value = c(4, 4, 4),
    stringsAsFactors = FALSE
  ),
  file_taste_informed = prof_toy,
  min_panelists = 2L,
  raw_concentration = 3.10
)
expect_equal(
  inf_split$taste_raw$value[inf_split$taste_raw$taste == "BITTER"],
  0.75,
  tolerance = 1e-12
)

# 5d. prepare_descriptors_network_plot_data(): edge weight & vertex in-strength
net_toy <- data.frame(
  fraction = c("fraction_1", "fraction_1", "fraction_2", "fraction_1"),
  jury = c("j1", "j2", "j1", "j2"),
  taste_original = c("amer", "amer", "amer", "idiosyncratic"),
  taste_harmonized = c("BITTER", "BITTER", "BITTER", "OTHER"),
  stringsAsFactors = FALSE
)
net_res <- prep_network(net_toy)
# "idiosyncratic" used by only 1 juror -> excluded
expect_false("idiosyncratic" %in% net_res$vertices$name)
e_f1_amer <- net_res$edges[
  net_res$edges$from == "fraction_1" & net_res$edges$to == "amer",
]
expect_identical(e_f1_amer$weight, 2)
v_amer <- net_res$vertices[net_res$vertices$name == "amer", ]
expect_identical(v_amer$size, 3)
# A term already equal to its harmonized descriptor is one citation, not two
net_same <- net_toy
net_same$taste_original[net_same$taste_original == "amer"] <- "BITTER"
net_same_v <- prep_network(net_same)$vertices
expect_identical(net_same_v$size[net_same_v$name == "BITTER"], 3)

# 5e. prepare_chasselas_modulation_plot_data(): Pratt & BH vs none
mod_none <- prep_modulation(test_method = "pratt", p_adjust = "none")
mod_bh <- prep_modulation(test_method = "pratt", p_adjust = "BH")
expect_identical(
  mod_bh$tests$p_adj,
  stats::p.adjust(mod_none$tests$p_raw, method = "BH")
)
expect_true(all(mod_bh$tests$stars == ""))

mod_sign <- prep_modulation(test_method = "sign", p_adjust = "BH")
expect_true(grepl("Pratt signed-rank test", mod_bh$caption, fixed = TRUE))
expect_true(grepl("sign test", mod_sign$caption, fixed = TRUE))
expect_identical(
  mod_sign$tests$p_adj,
  stats::p.adjust(mod_sign$tests$p_raw, method = "BH")
)
first_row <- mod_sign$tests[1L, ]
first_deltas <- mod_sign$data$delta[
  mod_sign$data$taste == first_row$taste &
    mod_sign$data$group == first_row$group
]
expect_equal(
  first_row$p_raw,
  sign_test_pvalue(first_deltas),
  tolerance = 1e-12
)

# Stars follow the exact sign-test p-values 2 * 0.5^n of n unanimous jurors
mod_n <- c(session_01 = 5L, session_02 = 6L, session_03 = 8L, session_04 = 11L)
mod_stars_in <- do.call(
  rbind,
  lapply(names(mod_n), function(sess) {
    jurors <- sprintf("jury_%02d", seq_len(mod_n[[sess]]))
    data.frame(
      date = as.Date("2021-04-12"),
      jury = rep(jurors, each = 2L),
      session = sess,
      taste = "bitterness",
      product = rep(c("product_1before", "product_2after"), mod_n[[sess]]),
      value = rep(c(3, 4), mod_n[[sess]]),
      stringsAsFactors = FALSE
    )
  })
)
mod_stars <- prep_modulation(
  mod_stars_in,
  test_method = "sign",
  p_adjust = "none"
)$tests
expect_equal(mod_stars$p_raw, 2 * 0.5^unname(mod_n))
expect_identical(mod_stars$stars, c("", "*", "**", "***"))

# Palette overflow (> 15 groups/tastes) clamps to #777777 without NA colors
tastes_16 <- paste0("TASTE_", sprintf("%02d", seq_len(16L)))
prof_16 <- data.frame(
  fraction = rep("fraction_17", 32L),
  session = rep("session_01", 32L),
  jury = rep(c("jury_01", "jury_02"), times = 16L),
  taste_original = rep(tastes_16, each = 2L),
  taste_harmonized = rep(tastes_16, each = 2L),
  value = rep(seq_len(16L), each = 2L),
  stringsAsFactors = FALSE
)
sens_16 <- prep_profiles_sensory(prof_16)
expect_identical(length(sens_16$sens_colors), 16L)
expect_false(anyNA(sens_16$sens_colors))
expect_identical(unname(sens_16$sens_colors["TASTE_01"]), "#777777")

inf_16 <- prep_informed(
  file_taste_raw = raw_toy,
  file_taste_informed = prof_16,
  min_panelists = 2L,
  normalize_panelists = FALSE,
  raw_concentration = 3.10
)
expect_identical(length(inf_16$colors), 18L)
expect_false(anyNA(inf_16$colors))
expect_identical(unname(inf_16$colors["TASTE_01"]), "#777777")
