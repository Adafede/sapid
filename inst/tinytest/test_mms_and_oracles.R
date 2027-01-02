library(tinytest)

ns <- asNamespace("sapid")
compute_kendall_block <- get("compute_kendall_block", envir = ns)
compute_window_info <- get("compute_window_info", envir = ns)
make_kendall_lut_cache <- get("make_kendall_lut_cache", envir = ns)
fit_afc_psychometric <- get("fit_afc_psychometric", envir = ns)
harmonize_terms <- get("harmonize_terms", envir = ns)
compile_harmonize_dict <- get("compile_harmonize_dict", envir = ns)
apply_compiled_dict <- get("apply_compiled_dict", envir = ns)
prepare_taste_intensities_df <- get("prepare_taste_intensities_df", envir = ns)
prepare_ion_intensities_df <- get("prepare_ion_intensities_df", envir = ns)
load_consistent_profiles <- get("load_consistent_profiles", envir = ns)
correlate_ion_taste_intensities <- get(
  "correlate_ion_taste_intensities",
  envir = ns
)
prep_chasselas_var <- get("prepare_chasselas_variation_data", envir = ns)
prep_matrices <- get("prepare_matrices_plot_data", envir = ns)
prep_chrom <- get("prepare_chromatograms_plot_data", envir = ns)
extract_xlsx_text_runs <- get("extract_xlsx_text_runs", envir = ns)
decode_xlsx_values <- get("decode_xlsx_values", envir = ns)
parse_xlsx_cell_vector <- get("parse_xlsx_cell_vector", envir = ns)
dedup_conf_cand <- get("deduplicate_confident_candidates", envir = ns)
select_bitter_irid <- get("select_bitter_iridoid_correlations", envir = ns)

# ---------------------------------------------------------------------------
# 1. Kendall tau_b, variance, and warning parity across n and tie topologies
# ---------------------------------------------------------------------------
get_lut <- make_kendall_lut_cache()

make_tie_vec <- function(n, topology) {
  switch(
    topology,
    none = as.numeric(seq_len(n)),
    pair = {
      v <- as.numeric(seq_len(n))
      if (n >= 2L) {
        v[2L] <- v[1L]
      }
      v
    },
    triple = {
      v <- as.numeric(seq_len(n))
      if (n >= 3L) {
        v[1L:3L] <- 1
      }
      v
    },
    multi_triple = {
      v <- as.numeric(seq_len(n))
      if (n >= 3L) {
        v[1L:3L] <- 1
      }
      if (n >= 7L) {
        v[5L:7L] <- 5
      }
      v
    },
    heavy = as.numeric((seq_len(n) - 1L) %% max(2L, min(4L, n)))
  )
}

set.seed(42L)
sample_sizes <- c(2L, 3L, 24L, 25L, 26L, 40L, 41L, 49L, 50L, 51L)
topologies <- c("none", "pair", "triple", "multi_triple", "heavy")

for (n in sample_sizes) {
  ion_mat <- matrix(0, nrow = n, ncol = length(topologies))
  for (j in seq_along(topologies)) {
    ion_mat[, j] <- sample(make_tie_vec(n, topologies[j]))
  }
  # Ensure no column is constant at n = 2.
  if (n == 2L) {
    ion_mat[, 2L] <- c(1, 2)
    ion_mat[, 3L] <- c(2, 1)
    ion_mat[, 4L] <- c(1, 2)
    ion_mat[, 5L] <- c(2, 1)
  }
  win_cache <- new.env(parent = emptyenv())
  info <- compute_window_info(
    ion_mat = ion_mat,
    u_ions = seq_len(ncol(ion_mat)),
    f_rows = seq_len(n),
    need_shapiro = FALSE,
    win_cache = win_cache
  )
  # Keep double storage on dx_mat for BLAS dgemv dispatch when n <= 40.
  if (n <= 40L) {
    expect_equal(storage.mode(info$dx_mat), "double")
  } else {
    expect_true(is.null(info$dx_mat))
  }

  y_topos <- if (n == 2L) "none" else topologies
  for (yt in y_topos) {
    y <- sample(make_tie_vec(n, yt))
    if (length(unique(y)) <= 1L) {
      next
    }
    non_const <- !info$x_const
    k_env <- new.env(parent = emptyenv())
    k_env$warns <- character(0)
    res <- withCallingHandlers(
      compute_kendall_block(
        comp_mat = info$comp_mat,
        taste_vec = y,
        info = info,
        is_k = non_const,
        n = n,
        greiner_kendall = FALSE,
        get_kendall_lut = get_lut
      ),
      warning = function(w) {
        k_env$warns <- c(k_env$warns, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )

    cols_eval <- which(non_const)
    any_ref_warn <- FALSE
    for (idx in seq_along(cols_eval)) {
      j <- cols_eval[idx]
      x <- info$comp_mat[, j]
      ref_env <- new.env(parent = emptyenv())
      ref_env$warns <- character(0)
      ref <- withCallingHandlers(
        stats::cor.test(x, y, method = "kendall"),
        warning = function(w) {
          ref_env$warns <- c(ref_env$warns, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      )
      if (
        any(grepl(
          "cannot compute exact p-value with ties",
          ref_env$warns,
          ignore.case = TRUE
        ))
      ) {
        any_ref_warn <- TRUE
      }
      expect_equal(
        res$cor[idx],
        unname(ref$estimate),
        tolerance = 1e-13,
        info = sprintf("n=%d y=%s x=%s cor", n, yt, topologies[j])
      )
      expect_equal(
        res$pval[idx],
        ref$p.value,
        tolerance = 1e-13,
        info = sprintf("n=%d y=%s x=%s pval", n, yt, topologies[j])
      )
    }
    expect_equal(
      any(grepl(
        "cannot compute exact p-value with ties",
        k_env$warns,
        ignore.case = TRUE
      )),
      any_ref_warn,
      info = sprintf("n=%d y=%s warn parity", n, yt)
    )
  }
}

# Explicit 3-way ties in both x and y (exercises cubic v_2 variance term)
x_v2 <- c(1, 1, 1, 2, 2, 2, 3, 4, 5, 6, rep(7:32, 1L))
y_v2 <- c(2, 2, 2, 1, 1, 1, 5, 4, 3, 6, rep(7:32, 1L))
wc_v2 <- new.env(parent = emptyenv())
info_v2 <- compute_window_info(
  matrix(x_v2, ncol = 1L),
  1L,
  seq_along(x_v2),
  FALSE,
  wc_v2
)
expect_warning(
  res_v2 <- compute_kendall_block(
    info_v2$comp_mat,
    y_v2,
    info_v2,
    TRUE,
    length(x_v2),
    FALSE,
    get_lut
  ),
  "cannot compute exact p-value with ties"
)
suppressWarnings(ref_v2 <- stats::cor.test(x_v2, y_v2, method = "kendall"))
expect_equal(res_v2$cor, unname(ref_v2$estimate), tolerance = 1e-13)
expect_equal(res_v2$pval, ref_v2$p.value, tolerance = 1e-13)

# Deduplicated effective f_rows across distinct rolling windows
withr::with_tempdir({
  ion_df <- data.frame(
    id = c(1L, 2L),
    "s_M_1:area" = c(100, 200),
    "s_M_2:area" = c(200, 150),
    "s_M_3:area" = c(300, 120),
    "s_M_4:area" = c(400, 110),
    "s_M_5:area" = c(500, 100),
    check.names = FALSE
  )
  taste_df <- data.frame(
    fraction = rep(c("fraction_1", "fraction_2", "fraction_3"), each = 2L),
    session = "s1",
    jury = rep(c("j1", "j2"), times = 3L),
    taste_original = "AMER",
    taste_harmonized = "BITTER",
    value = c(1, 2, 3, 4, 5, 6),
    stringsAsFactors = FALSE
  )
  out_tsv <- file.path(getwd(), "corr_dedup.tsv")
  correlate_ion_taste_intensities(
    input_ions = ion_df,
    input_tastes = taste_df,
    output = out_tsv,
    widths = c(3L, 4L, 5L),
    complete_grid = FALSE
  )
  res_dt <- data.table::fread(out_tsv, data.table = FALSE)
  expect_true("1 2 3" %in% res_dt$fractions)
})

# ---------------------------------------------------------------------------
# 2. 3-AFC algebraic identities, analytic gradient, MMS recovery & ridge
# ---------------------------------------------------------------------------
conc_grid <- 10^seq(-2, 2, length.out = 9L)
true_mu <- 0.25
true_slope <- 2.2
m_afc <- 3L
gamma_true <- 1 / m_afc
p_true <- gamma_true +
  (1 - gamma_true) * stats::plogis(true_slope * (log10(conc_grid) - true_mu))

# Large-sample noiseless MMS recovery
n_big <- rep(10000L, length(conc_grid))
k_big <- as.integer(round(n_big * p_true))
fit_big <- fit_afc_psychometric(conc_grid, k_big, n_big, m = m_afc, lambda = 0)
expect_equal(fit_big$gamma, 1 / m_afc, tolerance = 1e-12)
expect_equal(fit_big$p_threshold, (1 + 1 / m_afc) / 2, tolerance = 1e-12)
expect_equal(fit_big$ec50, 10^fit_big$mu, tolerance = 1e-12)
expect_equal(
  fit_big$gamma +
    (1 - fit_big$gamma) *
      stats::plogis(fit_big$slope * (log10(fit_big$ec50) - fit_big$mu)),
  fit_big$p_threshold,
  tolerance = 1e-12
)
expect_true(abs(fit_big$mu - true_mu) < 1e-3)
expect_true(abs(fit_big$slope - true_slope) < 1e-2)

# Asymptotes on extreme grid
fit_ext <- fit_afc_psychometric(
  c(1e-8, 1e-4, 1, 1e4, 1e8),
  k = c(333L, 333L, 667L, 1000L, 1000L),
  n = rep(1000L, 5L),
  m = 3L,
  lambda = 0.05
)
expect_true(abs(min(fit_ext$curve$y) - 1 / 3) < 1e-3)
expect_true(abs(max(fit_ext$curve$y) - 1) < 1e-3)

# Complete separation stays finite under ridge penalty
fit_sep <- fit_afc_psychometric(
  conc = c(0.1, 0.5, 1, 5, 10),
  k = c(0L, 0L, 0L, 10L, 10L),
  n = rep(10L, 5L),
  m = 3L,
  lambda = 0.05
)
expect_true(is.finite(fit_sep$mu))
expect_true(is.finite(fit_sep$slope))
expect_true(is.finite(fit_sep$ec50))

# Analytic gradient agrees with central finite differences (< 1e-8)
x_fd <- log10(conc_grid)
lambda_fd <- 0.05
fn_fd <- function(par) {
  slope <- exp(par[2L])
  p <- gamma_true + (1 - gamma_true) * stats::plogis(slope * (x_fd - par[1L]))
  p <- pmin(pmax(p, 1e-12), 1 - 1e-12)
  -sum(k_big * log(p) + (n_big - k_big) * log(1 - p)) +
    0.5 * lambda_fd * par[2L]^2
}
gr_fd <- function(par) {
  slope <- exp(par[2L])
  eta <- slope * (x_fd - par[1L])
  q <- stats::plogis(eta)
  p_raw <- gamma_true + (1 - gamma_true) * q
  active <- p_raw > 1e-12 & p_raw < (1 - 1e-12)
  d_eta <- numeric(length(x_fd))
  d_eta[active] <- (n_big[active] - k_big[active] / p_raw[active]) * q[active]
  c(-slope * sum(d_eta), sum(d_eta * eta) + lambda_fd * par[2L])
}
pt_test <- c(0.1, log(1.7))
eps_fd <- 1e-6
num_gr <- c(
  (fn_fd(pt_test + c(eps_fd, 0)) - fn_fd(pt_test - c(eps_fd, 0))) /
    (2 * eps_fd),
  (fn_fd(pt_test + c(0, eps_fd)) - fn_fd(pt_test - c(0, eps_fd))) / (2 * eps_fd)
)
expect_true(max(abs(gr_fd(pt_test) - num_gr) / pmax(1, abs(num_gr))) < 1e-8)

# ---------------------------------------------------------------------------
# 3. Harmonization: accents, chain collisions, >64 placeholders, empty dict
# ---------------------------------------------------------------------------
chain_dict <- data.frame(
  original = c("A", "B", "BC"),
  translated = c("B", "C", "Z"),
  stringsAsFactors = FALSE
)
expect_equal(
  harmonize_terms(chain_dict, c("a", "b", "bc", "a b")),
  c("B", "C", "Z", "B C")
)

# Accented French alphabet round-trip in current locale
fr_chars <- c(
  "\u00e0",
  "\u00e2",
  "\u00e4",
  "\u00e7",
  "\u00e9",
  "\u00e8",
  "\u00ea",
  "\u00eb",
  "\u00ee",
  "\u00ef",
  "\u00f4",
  "\u00f6",
  "\u00f9",
  "\u00fb",
  "\u00fc"
)
fr_dict <- data.frame(
  original = fr_chars,
  translated = paste0("T", seq_len(15L)),
  stringsAsFactors = FALSE
)
expect_equal(
  harmonize_terms(fr_dict, fr_chars, mode = "word"),
  paste0("T", seq_len(15L))
)

# > 64 simultaneous placeholders in a single string
big_dict <- data.frame(
  original = paste0("tok", sprintf("%03d", seq_len(80L))),
  translated = paste0("REP", sprintf("%03d", seq_len(80L))),
  stringsAsFactors = FALSE
)
big_in <- paste(big_dict$original, collapse = " ")
big_exp <- paste(big_dict$translated, collapse = " ")
expect_equal(harmonize_terms(big_dict, big_in, mode = "word"), big_exp)

# Empty dictionary and substring prefilter branches (ASCII + non-ASCII + regex)
empty_dict <- data.frame(original = character(0), translated = character(0))
expect_equal(harmonize_terms(empty_dict, c("abc", "def")), c("ABC", "DEF"))
sub_dict <- data.frame(
  original = c("xyz", "\u00e9\u00e0", "a.b"),
  translated = c("HIT1", "HIT2", "HIT3"),
  stringsAsFactors = FALSE
)
expect_equal(
  harmonize_terms(
    sub_dict,
    c("abc", "xyz", "\u00e9\u00e0", "a1b"),
    mode = "substring"
  ),
  c("ABC", "HIT1", "HIT2", "HIT3")
)
comp_sub <- compile_harmonize_dict(sub_dict, mode = "substring")
expect_equal(apply_compiled_dict(comp_sub, "none", fallback = TRUE), "NONE")

# ---------------------------------------------------------------------------
# 4. k-fold panelist-cloning replication invariance
# ---------------------------------------------------------------------------
data(profiles, package = "sapid")
base_taste <- prepare_taste_intensities_df(
  profiles,
  min_jury = 2L,
  imputation_factor = 0.5,
  complete_grid = TRUE,
  normalize_panelists = TRUE
)
cloned_profiles <- do.call(
  rbind,
  lapply(1L:3L, function(rep_i) {
    df_r <- profiles
    df_r$jury <- paste0(df_r$jury, "_clone", rep_i)
    df_r
  })
)
cloned_taste <- prepare_taste_intensities_df(
  cloned_profiles,
  min_jury = 6L,
  imputation_factor = 0.5,
  complete_grid = TRUE,
  normalize_panelists = TRUE
)
expect_equal(cloned_taste$fraction, base_taste$fraction)
expect_equal(cloned_taste$id_taste, base_taste$id_taste)
expect_equal(
  cloned_taste$intensity_taste,
  base_taste$intensity_taste,
  tolerance = 1e-12
)

base_cons <- load_consistent_profiles(
  profiles,
  min_jury = 2L,
  normalize_panelists = TRUE
)
cloned_cons <- load_consistent_profiles(
  cloned_profiles,
  min_jury = 6L,
  normalize_panelists = TRUE
)
expect_equal(nrow(cloned_cons), 3L * nrow(base_cons))
expect_equal(
  sort(unique(cloned_cons$sum_taste)) / 3,
  sort(unique(base_cons$sum_taste)),
  tolerance = 1e-11
)

# ---------------------------------------------------------------------------
# 5. Coverage for new prepare_*_plot_data() helpers & helper edge branches
# ---------------------------------------------------------------------------
data(chasselas, package = "sapid")
cv <- prep_chasselas_var(chasselas)
expect_true(is.data.frame(cv$data) && nrow(cv$data) > 0L)
expect_true(cv$n_jury >= 1L && cv$n_sess >= 1L)

mp <- prep_matrices(profiles)
expect_true(nrow(mp$original) > 0L && nrow(mp$curated) > 0L)
expect_equal(length(mp$fill_limits), 2L)

# Mocked cascade loaders for prepare_chromatograms_plot_data()
local({
  orig_load <- get(".cascade_load_chromatograms", envir = ns)
  orig_pre <- get(".cascade_preprocess_chromatograms", envir = ns)
  unlockBinding(".cascade_load_chromatograms", ns)
  unlockBinding(".cascade_preprocess_chromatograms", ns)
  on.exit(
    {
      assign(".cascade_load_chromatograms", orig_load, envir = ns)
      assign(".cascade_preprocess_chromatograms", orig_pre, envir = ns)
      lockBinding(".cascade_load_chromatograms", ns)
      lockBinding(".cascade_preprocess_chromatograms", ns)
    },
    add = TRUE
  )
  assign(
    ".cascade_load_chromatograms",
    function(file) {
      list(NULL, NULL, data.frame(time = c(2, 3), intensity = c(1, 2)))
    },
    envir = ns
  )
  assign(
    ".cascade_preprocess_chromatograms",
    function(list, name) {
      list(
        chromatograms_baselined = list(data.frame(
          rtime = c(2, 3),
          intensity = c(1, 2)
        ))
      )
    },
    envir = ns
  )
  withr::with_tempdir({
    mz_dir <- file.path(getwd(), "mz")
    dir.create(mz_dir)
    writeLines("<mzML/>", file.path(mz_dir, "s_M_1.mzML"))
    writeLines("<mzML/>", file.path(mz_dir, "s_M_2.mzML"))
    grp <- data.frame(rowname = c("1", "2"), group = c("#111111", "#222222"))
    cp <- prep_chrom(
      input_dir = mz_dir,
      input_groups = grp,
      raw_index = 1L,
      fractions_indices = 2L,
      xlim = c(2, 25),
      ylim = c(-32, 32)
    )
    expect_equal(nrow(cp$data), 4L)
    expect_true(all(cp$data$intensity[cp$data$trace == "frac_1"] < 0))
    expect_equal(unname(cp$color_values[c("1", "2")]), c("#111111", "#222222"))
  })
})

# Duplicate ion ID path in prepare_ion_intensities_df()
dup_ions <- data.frame(
  id = c(1L, 1L, 2L),
  "a_M_1:area" = c(10, 10, 20),
  "a_M_2:area" = c(15, 15, 25),
  check.names = FALSE
)
res_dup_ions <- prepare_ion_intensities_df(
  dup_ions,
  min_width = 2L,
  min_area_ion = 1
)
expect_equal(nrow(res_dup_ions), 4L)

# OOXML helper branch coverage
expect_equal(extract_xlsx_text_runs(character(0)), character(0))
expect_equal(
  extract_xlsx_text_runs(c(
    "<si><t>plain</t></si>",
    "<si><t>a &amp; b</t></si>",
    "<si><r><t>rich</t></r><rPh><t>skip</t></rPh><r><t> &amp; ok</t></r></si>"
  )),
  c("plain", "a & b", "rich & ok")
)
expect_equal(
  decode_xlsx_values(
    cells = c("<c t=\"str\"><v>x &amp; y</v></c>", "<c><v>12.5</v></c>"),
    types = c("str", "n"),
    styles = c(0L, 0L),
    shared = character(0),
    date_styles = logical(0),
    date1904 = FALSE
  ),
  c("x & y", "12.5")
)
# Mixed has_r with empty row and all-has_r row
mixed_parsed <- parse_xlsx_cell_vector(
  cells = c(
    "<c r=\"A2\"><v>1</v></c>",
    "<c r=\"C2\"><v>2</v></c>",
    "<c r=\"B3\"><v>3</v></c>",
    "<c><v>4</v></c>"
  ),
  row_lens = c(0L, 2L, 2L),
  shared = character(0),
  date_styles = logical(0)
)
expect_equal(mixed_parsed$cols, c(1L, 3L, 2L, 3L))
expect_equal(mixed_parsed$vals, c("1", "2", "3", "4"))

# Empty/all-NA ion table in deduplicate_confident_candidates()
cand_stub <- data.frame(
  feature_id = 1L,
  inchikey_2D = "KEY",
  rt = 1.0,
  stringsAsFactors = FALSE
)
empty_ion_df <- data.frame(
  fraction = integer(0),
  id_ion = integer(0),
  intensity_ion = numeric(0)
)
expect_equal(
  nrow(dedup_conf_cand(cand_stub, empty_ion_df, rt_window = 0.5)),
  0L
)

# Multi-token window with missing ion-fraction key in select_bitter_iridoid_correlations()
irid_cand <- data.frame(
  feature_id = 10L,
  best_candidate_3 = "iridoid",
  consensus_3 = "iridoid",
  consistency_3 = 1,
  smiles_2D = "C",
  stringsAsFactors = FALSE
)
irid_corr <- data.frame(
  id_ion = c(10L, 10L),
  id_taste = c("BITTER", "BITTER"),
  fractions = c("1 2 3", "2 3 4"),
  correlation = c(0.9, 0.9),
  p_adjusted = c(0.01, 0.01),
  stringsAsFactors = FALSE
)
irid_ions <- data.frame(
  id_ion = c(10L, 10L),
  fraction = c(2L, 4L),
  intensity_ion = c(100, 500)
)
sel_irid <- select_bitter_irid(
  correlations = irid_corr,
  candidates = irid_cand,
  ion_ids_int = 10L,
  filter_overlap = identity,
  min_consistency = 0.5,
  df_ion_intensities = irid_ions
)
expect_equal(sel_irid$fraction, c(2L, 3L, 4L))
