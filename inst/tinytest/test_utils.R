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
fct_rev_base <- get("fct_rev_base", envir = ns)
fct_reorder_base <- get("fct_reorder_base", envir = ns)
sign_test_pvalue <- get("sign_test_pvalue", envir = ns)
pratt_wilcox_pvalue <- get("pratt_wilcox_pvalue", envir = ns)
fit_afc_psychometric <- get("fit_afc_psychometric", envir = ns)
unescape_xml <- get("unescape_xml", envir = ns)
read_xlsx_base <- get("read_xlsx_base", envir = ns)
load_dataset_or_file <- get("load_dataset_or_file", envir = ns)
prepare_ion_intensities_df <- get("prepare_ion_intensities_df", envir = ns)
prepare_taste_intensities_df <- get("prepare_taste_intensities_df", envir = ns)
cascade_keep_best <- get(".cascade_keep_best_candidates", envir = ns)
label_si_number <- get("label_si_number", envir = ns)
label_short_scale <- get("label_short_scale", envir = ns)
scale_fill_batlow <- get("scale_fill_batlow", envir = ns)
scale_color_batlow <- get("scale_color_batlow", envir = ns)
sigmoid <- get("sigmoid", envir = ns)

# 1. fct_rev_base: reverses factor levels for character and factor inputs
rev_chr <- fct_rev_base(c("b", "a", "c", "a"))
expect_true(is.factor(rev_chr))
expect_identical(levels(rev_chr), c("c", "b", "a"))
expect_identical(as.character(rev_chr), c("b", "a", "c", "a"))

f_custom <- factor(c("x", "y"), levels = c("first", "x", "y", "last"))
rev_fac <- fct_rev_base(f_custom)
expect_identical(levels(rev_fac), c("last", "y", "x", "first"))
expect_identical(as.character(rev_fac), c("x", "y"))

# 2. fct_reorder_base: orders levels by fun(x), handles desc and NA scores
f_in <- c("low", "low", "high", "high", "mid", "mid", "na_grp")
x_in <- c(1, 3, 100, 200, 10, 20, NA_real_)
ord_asc <- fct_reorder_base(f_in, x_in, fun = stats::median, desc = FALSE)
expect_identical(levels(ord_asc), c("low", "mid", "high", "na_grp"))

ord_desc <- fct_reorder_base(f_in, x_in, fun = stats::median, desc = TRUE)
expect_identical(levels(ord_desc), c("high", "mid", "low", "na_grp"))

ord_max <- fct_reorder_base(
  c("a", "a", "b", "b"),
  c(1, 50, 10, 12),
  fun = max,
  desc = FALSE
)
expect_identical(levels(ord_max), c("b", "a"))

# 3. sign_test_pvalue: exact two-sided binomial sign test and edge cases
expect_identical(sign_test_pvalue(c(NA_real_, NA_real_)), 1)
expect_identical(sign_test_pvalue(numeric(0)), 1)
expect_identical(sign_test_pvalue(c(5, 5, 5), md = 5), 1)
expect_identical(sign_test_pvalue(c(0, 0, NA_real_), md = 0), 1)

# 6 positive diffs, 1 zero diff (ignored), 0 negative diffs -> binom.test(6, 6)
x_pos <- c(6, 7, 8, 9, 10, 11, 5)
expect_equal(
  sign_test_pvalue(x_pos, md = 5),
  stats::binom.test(6L, 6L, p = 0.5)$p.value,
  tolerance = 1e-12
)
expect_equal(sign_test_pvalue(x_pos, md = 5), 0.03125, tolerance = 1e-12)

# Asymmetric positive and negative diffs around non-zero md
x_mix <- c(1, 2, 3, 10, 20)
expect_equal(
  sign_test_pvalue(x_mix, md = 5),
  stats::binom.test(2L, 5L, p = 0.5)$p.value,
  tolerance = 1e-12
)

# 4. unescape_xml: unescapes XML entities in correct order (&amp; last)
raw_xml_str <- "&lt;node a=&quot;1&quot; b=&apos;2&apos;&gt;x &amp; &amp;lt;y&amp;gt;"
expect_identical(
  unescape_xml(raw_xml_str),
  "<node a=\"1\" b='2'>x & &lt;y&gt;"
)

# 5. label_si_number & label_short_scale: exact threshold boundaries and signs
nums <- c(
  NA_real_,
  0,
  -0.456,
  999,
  999.99,
  1000,
  -1000,
  1540,
  999999,
  1e6,
  -2.5e6,
  999999999,
  1e9,
  -1.234e9
)
expect_identical(
  label_si_number(nums),
  c(
    NA_character_,
    "0",
    "-0.46",
    "999",
    "999.99",
    "1k",
    "-1k",
    "1.54k",
    "1000k",
    "1M",
    "-2.5M",
    "1000M",
    "1G",
    "-1.23G"
  )
)
expect_identical(
  label_short_scale(nums),
  c(
    NA_character_,
    "0",
    "-0.46",
    "999",
    "999.99",
    "1K",
    "-1K",
    "1.54K",
    "1000K",
    "1M",
    "-2.5M",
    "1000M",
    "1B",
    "-1.23B"
  )
)

# 6. scale_fill_batlow & scale_color_batlow
sf <- scale_fill_batlow()
sc <- scale_color_batlow()
expect_true(inherits(sf, "ScaleContinuous"))
expect_true(inherits(sc, "ScaleContinuous"))
expect_identical(sf$aesthetics, "fill")
expect_identical(sc$aesthetics, "colour")
expect_identical(sf$palette(0), "#011959")
expect_identical(sf$palette(1), "#FACCFA")
expect_identical(sc$palette(0), "#011959")
expect_identical(sc$palette(1), "#FACCFA")

# 7. sigmoid: exact endpoints, midpoint symmetry, direction x vs y, and error
sig_x <- sigmoid(
  x_from = 2,
  x_to = 12,
  y_from = -4,
  y_to = 6,
  smooth = 5,
  n = 101,
  direction = "x"
)
expect_identical(nrow(sig_x), 101L)
expect_identical(names(sig_x), c("x", "y"))
expect_equal(sig_x$x[1L], 2, tolerance = 1e-12)
expect_equal(sig_x$x[51L], 7, tolerance = 1e-12)
expect_equal(sig_x$x[101L], 12, tolerance = 1e-12)
expect_equal(sig_x$y[51L], 1, tolerance = 1e-12)
expect_equal(sig_x$y[1L], -4, tolerance = 1e-12)
expect_equal(sig_x$y[101L], 6, tolerance = 1e-12)
expect_true(all(diff(sig_x$x) > 0))
expect_true(all(diff(sig_x$y) > 0))

sig_y <- sigmoid(
  x_from = 2,
  x_to = 12,
  y_from = -4,
  y_to = 6,
  smooth = 5,
  n = 101,
  direction = "y"
)
expect_identical(nrow(sig_y), 101L)
expect_identical(names(sig_y), c("y", "x"))
expect_equal(sig_y$y[1L], -4, tolerance = 1e-12)
expect_equal(sig_y$y[51L], 1, tolerance = 1e-12)
expect_equal(sig_y$y[101L], 6, tolerance = 1e-12)
expect_equal(sig_y$x[51L], 7, tolerance = 1e-12)
expect_equal(sig_y$x[1L], 2, tolerance = 1e-12)
expect_equal(sig_y$x[101L], 12, tolerance = 1e-12)

expect_error(
  sigmoid(0, 1, 0, 1, direction = "z"),
  pattern = "Only the directions x or y is allowed\\."
)

# 8. read_xlsx_base: XML/ZIP parsing and edge cases
expect_error(
  read_xlsx_base(tempfile(fileext = ".xlsx")),
  pattern = "File does not exist:"
)

# Sheet 1: normal with sharedStrings, inlineStr, booleans (1 and 0), numbers,
# empty cells, empty row, and multi-letter column D (col 4)
sheet1_xml <- paste0(
  "<worksheet><sheetData>",
  "<row r=\"1\">",
  "<c r=\"A1\" t=\"s\"><v>0</v></c>",
  "<c r=\"B1\" t=\"inlineStr\"><is><t>col_b</t></is></c>",
  "<c r=\"C1\" t=\"inlineStr\"><is><t>col_bool</t></is></c>",
  "<c r=\"D1\" t=\"s\"><v>2</v></c>",
  "</row>",
  "<row r=\"2\"></row>",
  "<row r=\"3\">",
  "<c r=\"A3\" t=\"s\"><v>1</v></c>",
  "<c r=\"B3\"><v>42</v></c>",
  "<c r=\"C3\" t=\"b\"><v>1</v></c>",
  "<c r=\"D3\"><v>3.5</v></c>",
  "</row>",
  "<row r=\"4\">",
  "<c r=\"A4\" t=\"inlineStr\"><is><t>plain &lt;text&gt;</t></is></c>",
  "<c r=\"B4\" t=\"e\"><v>#N/A</v></c>",
  "<c r=\"C4\" t=\"b\"><v>0</v></c>",
  "</row>",
  "</sheetData></worksheet>"
)

# Sheet 2: empty sheet (no rows)
sheet2_xml <- "<worksheet><sheetData/></worksheet>"

# Sheet 3: header-only sheet (1 row)
sheet3_xml <- paste0(
  "<worksheet><sheetData>",
  "<row r=\"1\">",
  "<c r=\"A1\" t=\"inlineStr\"><is><t>h1</t></is></c>",
  "<c r=\"B1\" t=\"inlineStr\"><is><t>h2</t></is></c>",
  "</row>",
  "</sheetData></worksheet>"
)

ss_xml <- paste0(
  "<?xml version=\"1.0\" encoding=\"UTF-8\"?>",
  "<sst><si><t>col_a</t></si>",
  "<si><r><t xml:space=\"preserve\">multi </t></r><r><t>&amp; part</t></r></si>",
  "<si><t>col_aa</t></si></sst>"
)

xlsx_test_file <- build_test_xlsx(
  list(sheet1_xml, sheet2_xml, sheet3_xml),
  extra_xml = list("xl/sharedStrings.xml" = ss_xml)
)

parsed_s1 <- read_xlsx_base(xlsx_test_file, sheet = 1L)
expect_identical(names(parsed_s1), c("col_a", "col_b", "col_bool", "col_aa"))
expect_identical(nrow(parsed_s1), 3L)
expect_identical(
  parsed_s1$col_a,
  c(NA_character_, "multi & part", "plain <text>")
)
expect_identical(parsed_s1$col_b, c(NA_real_, 42, NA_real_))
expect_identical(typeof(parsed_s1$col_b), "double")
expect_identical(parsed_s1$col_bool, c(NA, TRUE, FALSE))
expect_identical(parsed_s1$col_aa, c(NA_real_, 3.5, NA_real_))

parsed_s2 <- read_xlsx_base(xlsx_test_file, sheet = 2L)
expect_identical(parsed_s2, data.frame())

parsed_s3 <- read_xlsx_base(xlsx_test_file, sheet = 3L)
expect_identical(names(parsed_s3), c("h1", "h2"))
expect_identical(nrow(parsed_s3), 0L)

expect_error(
  read_xlsx_base(xlsx_test_file, sheet = 99L),
  pattern = "Sheet 99 not found in"
)
unlink(xlsx_test_file)

# 9. load_dataset_or_file: data.frame, NULL, empty string, existing file, missing file
df_direct <- data.frame(a = 1:2, b = c("x", "y"), stringsAsFactors = FALSE)
expect_identical(load_dataset_or_file(df_direct, "groups"), df_direct)

loaded_null <- load_dataset_or_file(NULL, "groups")
expect_true(is.data.frame(loaded_null))
expect_true(nrow(loaded_null) > 0L)

loaded_empty <- load_dataset_or_file("", "groups")
expect_identical(loaded_empty, loaded_null)

tmp_tsv <- tempfile(fileext = ".tsv")
utils::write.table(df_direct, tmp_tsv, sep = "\t", row.names = FALSE)
expect_identical(load_dataset_or_file(tmp_tsv, "groups"), df_direct)
unlink(tmp_tsv)

expect_error(load_dataset_or_file(tempfile(fileext = ".tsv"), "groups"))

# 10. prepare_ion_intensities_df: boundaries for min_width, min_area_ion, duplicates
no_area_df <- data.frame(id = 1:2, rt = c(1.1, 2.2), mz = c(100, 200))
res_no_area <- prepare_ion_intensities_df(
  no_area_df,
  min_width = 2L,
  min_area_ion = 100
)
expect_identical(
  res_no_area,
  data.frame(
    fraction = integer(0),
    id_ion = integer(0),
    intensity_ion = numeric(0),
    stringsAsFactors = FALSE
  )
)

ions_df <- data.frame(
  id = c(10L, 20L, 30L, 10L), # row 4 is duplicate of row 1
  rt = c(1.0, 2.0, 3.0, 1.0),
  mz = c(100.0, 200.0, 300.0, 100.0),
  `datafile:210619_AR_01_M_03_01.mzML:area` = c(1000, 5000, 2000, 1000),
  `datafile:210619_AR_01_M_01_01.mzML:area` = c(999, 6000, NA_real_, 999),
  `datafile:210619_AR_01_M_02_01.mzML:area` = c(1500, NA_real_, 2500, 1500),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
# Columns are deliberately out of fraction order (3, 1, 2), as in MZmine
# exports. Runs are counted over fractions 1, 2, 3:
# Ion 10: 999, 1500, 1000 -> fraction 1 fails min_area_ion = 1000, so run is 2.
# Ion 20: 6000, NA, 5000 -> runs of 1; never passes min_width >= 2.
# Ion 30: NA, 2500, 2000 -> run 2; passes min_width = 2 only.
res_w3 <- prepare_ion_intensities_df(
  ions_df,
  min_width = 3L,
  min_area_ion = 1000
)
expect_identical(nrow(res_w3), 0L)

res_w2 <- prepare_ion_intensities_df(
  ions_df,
  min_width = 2L,
  min_area_ion = 1000
)
expect_identical(res_w2$fraction, c(2L, 2L, 3L, 3L))
expect_identical(res_w2$id_ion, c(10L, 30L, 10L, 30L))
expect_identical(res_w2$intensity_ion, c(1500, 2500, 1000, 2000))

# Area columns without an "_M_<n>" fraction tag are rejected.
ions_untagged <- data.frame(
  id = 1L,
  `datafile:sample2_fr10.mzML:area` = 5,
  check.names = FALSE
)
expect_error(
  prepare_ion_intensities_df(ions_untagged, min_width = 1L, min_area_ion = 1),
  "Cannot read a fraction number"
)

# Permutation invariance: column order must not change the result.
ions_sorted <- ions_df[, c(1:3, 5L, 6L, 4L)]
expect_identical(
  prepare_ion_intensities_df(ions_sorted, min_width = 2L, min_area_ion = 1000),
  res_w2
)

# Empty result when min_area_ion filters out everything
res_empty_ions <- prepare_ion_intensities_df(
  ions_df,
  min_width = 2L,
  min_area_ion = 99999
)
expect_identical(nrow(res_empty_ions), 0L)
expect_identical(
  names(res_empty_ions),
  c("fraction", "id_ion", "intensity_ion")
)

# 11. prepare_taste_intensities_df: 0-value imputation, aggregation, and empty case
tastes_in <- data.frame(
  fraction = c("fraction_02", "fraction_02", "fraction_01", "fraction_01"),
  session = rep("session_01", 4),
  jury = c("jury_01", "jury_02", "jury_01", "jury_02"),
  taste_original = rep("AMER", 4),
  taste_harmonized = rep("BITTER", 4),
  value = c(0, 4, 2, 6),
  stringsAsFactors = FALSE
)
# Non-zero values are 4, 2, 6 -> min_v = 2.
# value == 0 in fraction_02 is imputed to imputation_factor * 2 = 0.25 * 2 = 0.5.
# Mean in fraction_01 = (2 + 6) / 2; mean in fraction_02 = (0.5 + 4) / 2.
res_tastes <- prepare_taste_intensities_df(
  tastes_in,
  min_jury = 2L,
  imputation_factor = 0.25
)
expect_identical(res_tastes$fraction, c(1L, 2L))
expect_identical(res_tastes$id_taste, c("BITTER", "BITTER"))
expect_equal(res_tastes$intensity_taste, c(4, 2.25), tolerance = 1e-12)

# A rating between 0 and 1 is a rating, not a zero to impute.
tastes_low <- tastes_in
tastes_low$value <- c(0.5, 4, 2, 6)
expect_equal(
  prepare_taste_intensities_df(
    tastes_low,
    min_jury = 2L,
    imputation_factor = 0.25
  )$intensity_taste,
  c(4, 2.25),
  tolerance = 1e-12
)

res_tastes_empty <- prepare_taste_intensities_df(
  tastes_in,
  min_jury = 5L,
  imputation_factor = 0.25
)
expect_identical(
  res_tastes_empty,
  data.frame(
    fraction = integer(0),
    id_taste = character(0),
    intensity_taste = numeric(0),
    stringsAsFactors = FALSE
  )
)

# 12. .cascade_keep_best_candidates: maps candidate_structure_inchikey_no_stereo
data("cascade_annotations", package = "cascade")
ann_sub <- utils::head(as.data.frame(cascade_annotations), 5L)
if ("candidate_structure_inchikey_connectivity_layer" %in% names(ann_sub)) {
  ann_sub$candidate_structure_inchikey_no_stereo <-
    ann_sub$candidate_structure_inchikey_connectivity_layer
  ann_sub$candidate_structure_inchikey_connectivity_layer <- NULL
}
kept <- cascade_keep_best(ann_sub)
expect_true(is.data.frame(kept))
expect_true(nrow(kept) >= 1L)

# 13. pratt_wilcox_pvalue: Pratt (1959) zero-preserving signed-rank test
expect_identical(pratt_wilcox_pvalue(c(NA_real_, NA_real_)), 1)
expect_identical(pratt_wilcox_pvalue(numeric(0)), 1)
expect_identical(pratt_wilcox_pvalue(c(5, 5, 5), md = 5), 1)
expect_identical(pratt_wilcox_pvalue(c(0, 0, NA_real_), md = 0), 1)

# Hand-calculated Pratt test with n0 = 2 zeros and 4 non-zero diffs:
# |d| ranks of c(0, 0, 1, 2, 2, -4) are (1.5, 1.5, 3, 4.5, 4.5, 6); 10 of the
# 16 sign assignments give a positive rank sum as far from 9 as the observed 12.
expect_equal(
  pratt_wilcox_pvalue(c(0, 0, 1, 2, 2, -4)),
  10 / 16,
  tolerance = 1e-12
)
# Five positive differences cannot give less than 2 / 2^5, whatever the number
# of zeros.
expect_equal(
  pratt_wilcox_pvalue(c(rep(0, 20L), 1:5)),
  2 / 2^5,
  tolerance = 1e-12
)

# Independent oracles: enumeration of all sign assignments of the non-zero
# ranks for small panels, and the normal approximation (Pratt 1959) with mean
# sum(r) / 2 and variance sum(r^2) / 4 for large ones.
pratt_oracle <- function(d) {
  r <- rank(abs(d), ties.method = "average")[d != 0]
  dev <- sum(r[d[d != 0] > 0]) - sum(r) / 2
  if (length(d) >= 50L) {
    return(min(1, 2 * stats::pnorm(-(abs(dev) - 0.5) / sqrt(sum(r^2) / 4))))
  }
  signs <- as.matrix(expand.grid(rep(list(0:1), length(r))))
  mean(abs(signs %*% r - sum(r) / 2) >= abs(dev) - 1e-9)
}
set.seed(20261126L)
for (i in 1:50) {
  d_rand <- round(stats::rnorm(sample(c(5:12, 60L), 1L), mean = 0.3), 0)
  if (any(d_rand != 0)) {
    expect_equal(
      pratt_wilcox_pvalue(d_rand),
      pratt_oracle(d_rand),
      tolerance = 1e-12
    )
  }
}

# 14. fit_afc_psychometric: 3-AFC binomial psychometric MLE with guessing asymptote 1/3
afc_fit <- fit_afc_psychometric(
  conc = c(0.16, 0.40, 1.00, 2.50, 6.25),
  k = c(4, 5, 9, 10, 10),
  n = c(11, 11, 11, 10, 10),
  m = 3L,
  lambda = 0.05,
  n_grid = 50L
)
expect_identical(afc_fit$gamma, 1 / 3)
expect_true(
  is.finite(afc_fit$ec50) && afc_fit$ec50 > 0.16 && afc_fit$ec50 < 2.50
)
expect_true(is.finite(afc_fit$slope) && afc_fit$slope > 0)
expect_identical(nrow(afc_fit$curve), 50L)
expect_true(all(afc_fit$curve$y >= 1 / 3 & afc_fit$curve$y <= 1))
expect_true(all(afc_fit$curve$ymin >= 1 / 3 & afc_fit$curve$ymax <= 1))
expect_true(all(diff(afc_fit$curve$y) > 0))
# At x = ec50, psychometric curve prob = (1 + gamma)/2 = 2/3
p_at_ec50 <- stats::approx(
  afc_fit$curve$x,
  afc_fit$curve$y,
  xout = afc_fit$ec50
)$y
expect_equal(p_at_ec50, 2 / 3, tolerance = 1e-3)
expect_true(all(afc_fit$curve$ymin <= afc_fit$curve$y + 1e-12))
expect_true(all(afc_fit$curve$y <= afc_fit$curve$ymax + 1e-12))

# The estimate minimizes the documented penalized likelihood, and the band is
# the delta-method interval from its Hessian; both are recomputed here with a
# different optimizer. The first data set (the counts of `concentration_afc`)
# has a steep curve, where the penalty matters; the second a shallow one, where
# the band is informative.
afc_reference <- function(conc, k, n, n_grid) {
  x <- log10(conc)
  objective <- function(par) {
    p <- 1 / 3 + 2 / 3 * stats::plogis(exp(par[2L]) * (x - par[1L]))
    -sum(stats::dbinom(k, n, p, log = TRUE)) + 0.025 * par[2L]^2
  }
  par <- stats::optim(
    c(0, 0),
    objective,
    control = list(reltol = 1e-14, maxit = 5000L)
  )$par
  cov_par <- solve(stats::optimHess(par, objective))
  eta <- exp(par[2L]) * (seq(min(x), max(x), length.out = n_grid) - par[1L])
  grad <- rbind(-exp(par[2L]), eta)
  half <- stats::qnorm(0.975) * sqrt(colSums(grad * (cov_par %*% grad)))
  list(
    mu = par[1L],
    slope = exp(par[2L]),
    ymin = 1 / 3 + 2 / 3 * stats::plogis(eta - half),
    ymax = 1 / 3 + 2 / 3 * stats::plogis(eta + half)
  )
}
afc_steep <- list(
  conc = c(0.01, 0.03, 0.12, 0.62, 1.55, 3.10, 6.21),
  k = c(5, 6, 5, 9, 12, 12, 12),
  n = rep(12, 7L)
)
afc_shallow <- list(
  conc = 10^(-2:3),
  k = c(17, 20, 26, 33, 37, 39),
  n = rep(40, 6L)
)
for (afc_data in list(afc_steep, afc_shallow)) {
  afc_got <- fit_afc_psychometric(
    afc_data$conc,
    afc_data$k,
    afc_data$n,
    n_grid = 5L
  )
  afc_ref <- afc_reference(afc_data$conc, afc_data$k, afc_data$n, 5L)
  expect_equal(afc_got$mu, afc_ref$mu, tolerance = 1e-4)
  expect_equal(afc_got$slope, afc_ref$slope, tolerance = 1e-4)
  expect_equal(afc_got$curve$ymin, afc_ref$ymin, tolerance = 1e-4)
  expect_equal(afc_got$curve$ymax, afc_ref$ymax, tolerance = 1e-4)
}

# 15. prepare_taste_intensities_df: complete_grid = TRUE
# Every juror who tasted a fraction contributes to every descriptor sum; an
# unrated descriptor counts as the baseline 0.25 * min(2, 4, 6, 8) = 0.5.
tastes_grid_in <- data.frame(
  fraction = c(
    "fraction_01",
    "fraction_01",
    "fraction_02",
    "fraction_02",
    "fraction_03",
    "fraction_03"
  ),
  session = rep("session_01", 6),
  jury = rep(c("jury_01", "jury_02"), 3),
  taste_original = c("AMER", "AMER", "ACIDE", "ACIDE", "AMER", "ACIDE"),
  taste_harmonized = c("BITTER", "BITTER", "ACID", "ACID", "BITTER", "ACID"),
  value = c(2, 6, 4, 8, 4, 2),
  stringsAsFactors = FALSE
)
res_grid <- prepare_taste_intensities_df(
  tastes_grid_in,
  min_jury = 2L,
  imputation_factor = 0.25,
  complete_grid = TRUE
)
grid_val <- function(f, t) {
  res_grid$intensity_taste[res_grid$fraction == f & res_grid$id_taste == t]
}
expect_identical(nrow(res_grid), 6L)
expect_equal(grid_val(1L, "BITTER"), (2 + 6) / 2, tolerance = 1e-12)
expect_equal(grid_val(2L, "BITTER"), 0.5, tolerance = 1e-12)
expect_equal(grid_val(1L, "ACID"), 0.5, tolerance = 1e-12)
expect_equal(grid_val(3L, "BITTER"), (4 + 0.5) / 2, tolerance = 1e-12)
expect_equal(grid_val(3L, "ACID"), (2 + 0.5) / 2, tolerance = 1e-12)
# A tasted fraction without any consistent descriptor is at the baseline
res_grid_none <- prepare_taste_intensities_df(
  rbind(
    tastes_grid_in,
    transform(
      tastes_grid_in[1:2, ],
      fraction = "fraction_04",
      taste_original = "RIEN",
      taste_harmonized = "",
      value = 0
    )
  ),
  min_jury = 2L,
  imputation_factor = 0.25,
  complete_grid = TRUE
)
expect_equal(
  res_grid_none$intensity_taste[res_grid_none$fraction == 4L],
  c(0.5, 0.5),
  tolerance = 1e-12
)
# The intensity of a fraction does not depend on how many jurors tasted it
tastes_grid_large <- tastes_grid_in
tastes_grid_large$jury <- sub("jury_0", "jury_1", tastes_grid_large$jury)
res_grid_large <- prepare_taste_intensities_df(
  rbind(tastes_grid_in, tastes_grid_large[1:2, ]),
  min_jury = 2L,
  imputation_factor = 0.25,
  complete_grid = TRUE
)
expect_equal(
  res_grid_large$intensity_taste[
    res_grid_large$fraction == 1L & res_grid_large$id_taste == "BITTER"
  ],
  grid_val(1L, "BITTER"),
  tolerance = 1e-12
)

# Without complete_grid only observed ratings are averaged.
res_nogrid <- prepare_taste_intensities_df(
  tastes_grid_in,
  min_jury = 2L,
  imputation_factor = 0.25,
  complete_grid = FALSE
)
expect_identical(nrow(res_nogrid), 4L)
expect_equal(
  res_nogrid$intensity_taste[
    res_nogrid$fraction == 3L & res_nogrid$id_taste == "BITTER"
  ],
  4,
  tolerance = 1e-12
)

# 16. read_xlsx_base hardening: workbook sheet resolution, styles dates, <rPh>, missing r=, zero-cell rows
xlsx_adv_file <- build_test_xlsx(
  sheets_xml = list(
    paste0(
      "<worksheet><sheetData>",
      paste0(
        "<row r=\"1\"><c t=\"s\"><v>0</v></c>",
        "<c t=\"inlineStr\"><is><t>dt_builtin</t></is></c>",
        "<c t=\"inlineStr\"><is><t>dt_custom</t></is></c>",
        "<c t=\"inlineStr\"><is><t>val</t></is></c></row>"
      ),
      paste0(
        "<row r=\"2\"><c t=\"inlineStr\"><is><t>row1</t></is></c>",
        "<c s=\"1\"><v>45292</v></c><c s=\"2\"><v>45293.5</v></c>",
        "<c s=\"0\"><v>12.5</v></c></row>"
      ),
      "</sheetData></worksheet>"
    ),
    "<worksheet><sheetData><row r=\"1\"/><row r=\"2\"></row></sheetData></worksheet>"
  ),
  extra_xml = list(
    "xl/workbook.xml" = paste0(
      "<workbook><sheets>",
      "<sheet name=\"Summary\" sheetId=\"1\" r:id=\"rId1\"/>",
      "<sheet name=\"Sensory\" sheetId=\"2\" r:id=\"rId2\"/>",
      "</sheets></workbook>"
    ),
    "xl/_rels/workbook.xml.rels" = paste0(
      "<Relationships>",
      "<Relationship Id=\"rId1\" Target=\"worksheets/sheet2.xml\"/>",
      "<Relationship Id=\"rId2\" Target=\"/xl/worksheets/sheet1.xml\"/>",
      "</Relationships>"
    ),
    "xl/sharedStrings.xml" = paste0(
      "<sst>",
      "<si xml:space=\"preserve\"><t>label</t><rPh sb=\"0\" eb=\"2\"><t>PHON</t></rPh></si>",
      "</sst>"
    ),
    "xl/styles.xml" = paste0(
      "<styleSheet>",
      "<numFmts count=\"1\"><numFmt numFmtId=\"164\" formatCode=\"yyyy-mm-dd\"/></numFmts>",
      "<cellXfs count=\"3\">",
      "<xf numFmtId=\"0\"/>",
      "<xf numFmtId=\"14\"/>",
      "<xf numFmtId=\"164\"/>",
      "</cellXfs>",
      "</styleSheet>"
    )
  )
)

by_name <- read_xlsx_base(xlsx_adv_file, sheet = "Sensory")
expect_identical(names(by_name), c("label", "dt_builtin", "dt_custom", "val"))
expect_identical(by_name$label, "row1")
expect_identical(by_name$dt_builtin, "2024-01-01")
expect_identical(by_name$dt_custom, "2024-01-02 12:00:00")
expect_identical(by_name$val, 12.5)
expect_identical(read_xlsx_base(xlsx_adv_file, sheet = 1L), data.frame())
expect_error(read_xlsx_base(xlsx_adv_file, sheet = "Missing"), "not found")
expect_error(read_xlsx_base(xlsx_adv_file, sheet = 1.5), "not found")
unlink(xlsx_adv_file)

local({
  read_serials <- function(serials, flag) {
    sheet <- paste0(
      "<worksheet><sheetData><row><c><v>date</v></c></row>",
      paste0('<row><c s="1"><v>', serials, "</v></c></row>", collapse = ""),
      "</sheetData></worksheet>"
    )
    path <- build_test_xlsx(
      sheets_xml = list(sheet),
      extra_xml = list(
        "xl/workbook.xml" = paste0(
          '<workbook><workbookPr date1904="',
          flag,
          '"/></workbook>'
        ),
        "xl/styles.xml" = paste0(
          '<styleSheet><cellXfs><xf numFmtId="0"/><xf numFmtId="14"/>',
          "</cellXfs></styleSheet>"
        )
      )
    )
    on.exit(unlink(path))
    read_xlsx_base(path)$date
  }
  expect_identical(
    read_serials(c(0, 43830.5), "1"),
    c("1904-01-01", "2024-01-01 12:00:00")
  )
  expect_identical(read_serials(1, "true"), "1904-01-02")
  expect_identical(
    read_serials(c(1, 59, 61), "false"),
    c("1900-01-01", "1900-02-28", "1900-03-01")
  )
  expect_identical(
    read_serials("45292.0006944444", "0"),
    "2024-01-01 00:01:00"
  )
  expect_error(read_serials(60.5, "0"), "1900-02-29")
})

# 17. fit_afc_psychometric and sigmoid validation + generic _M_ ion column parsing
expect_error(
  fit_afc_psychometric(c(1, 2), c(1), c(2, 2)),
  "same length"
)
expect_error(
  fit_afc_psychometric(c(1, 2), c(6, 2), c(5, 5), m = 3L),
  "0 <= k <= n"
)
expect_error(
  fit_afc_psychometric(c(0, -1), c(0, 0), c(5, 5), m = 3L),
  "At least one valid positive concentration"
)
# A threshold is not identifiable from a single concentration.
expect_error(
  fit_afc_psychometric(c(1, 1), c(5, 6), c(10, 10)),
  "two distinct concentrations"
)
# All-correct or all-wrong series place the threshold outside the tested
# range; the estimate is an extrapolation and must be flagged.
expect_warning(
  fit_afc_psychometric(c(1, 2), c(10, 10), c(10, 10)),
  "outside the tested concentration range"
)
expect_warning(
  fit_afc_psychometric(c(0.1, 1, 10), c(0, 0, 0), c(10, 10, 10)),
  "outside the tested concentration range"
)

expect_error(sigmoid(0, 10, 0, 1, smooth = 0), "positive number")
expect_error(sigmoid(0, 10, 0, 1, n = 1), ">= 2")

generic_ions <- data.frame(
  id = c(1L, 2L),
  rt = c(1.0, 2.0),
  mz = c(100.0, 200.0),
  `datafile:sample_M_17_run2.mzML:area` = c(500, 10),
  check.names = FALSE,
  stringsAsFactors = FALSE
)
res_gen_ions <- prepare_ion_intensities_df(
  generic_ions,
  min_width = 1L,
  min_area_ion = 100
)
expect_identical(res_gen_ions$fraction, 17L)
expect_identical(res_gen_ions$id_ion, 1L)
expect_identical(res_gen_ions$intensity_ion, 500)
