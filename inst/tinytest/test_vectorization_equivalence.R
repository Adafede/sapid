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
tie_stats_vec <- get("tie_stats_vec", envir = ns)
kendall_pair_indices <- get("kendall_pair_indices", envir = ns)
compute_window_info <- get("compute_window_info", envir = ns)
compute_kendall_block <- get("compute_kendall_block", envir = ns)
make_kendall_lut_cache <- get("make_kendall_lut_cache", envir = ns)
parse_xlsx_row_cells <- get("parse_xlsx_row_cells", envir = ns)
read_xlsx_base <- get("read_xlsx_base", envir = ns)
harmonize_terms <- get("harmonize_terms", envir = ns)

# 1. tie_stats_vec() and kendall_pair_indices() edge cases
expect_identical(tie_stats_vec(1), c(0, 0, 0, 0))
expect_identical(tie_stats_vec(c(1, 2, 3, 4)), c(0, 0, 0, 0))
expect_identical(tie_stats_vec(c(1, 1, 2, 3)), c(1, 2, 18, 0))
expect_identical(tie_stats_vec(c(1, 1, NA_real_, NA_real_)), c(1, 2, 18, 0))
expect_identical(
  tie_stats_vec(c(5, 5, 5, 2, 2)),
  c(1, 6 + 2, 6 * 11 + 2 * 9, 6 * 1 + 2 * 0)
)
expect_identical(
  kendall_pair_indices(1L),
  list(i = integer(0), j = integer(0))
)
p4 <- kendall_pair_indices(4L)
expect_identical(p4$i, c(1L, 1L, 1L, 2L, 2L, 3L))
expect_identical(p4$j, c(2L, 3L, 4L, 3L, 4L, 4L))

# 2. Kendall correlation + p-value oracle vs stats::cor.test(..., method = "kendall")
verify_window_oracle <- function(mat, y, capture_fn) {
  n <- nrow(mat)
  wc <- new.env(parent = emptyenv())
  lut <- make_kendall_lut_cache()
  info <- compute_window_info(mat, seq_len(ncol(mat)), seq_len(n), FALSE, wc)
  is_k <- !info$x_const
  res <- capture_fn(
    compute_kendall_block(info$comp_mat, y, info, is_k, n, FALSE, lut)
  )$value
  cols <- which(is_k)
  for (idx in seq_along(cols)) {
    j <- cols[[idx]]
    ct <- capture_fn(
      stats::cor.test(mat[, j], y, method = "kendall")
    )$value
    expect_equal(res$cor[[idx]], unname(ct$estimate), tolerance = 1e-12)
    expect_equal(res$pval[[idx]], ct$p.value, tolerance = 1e-12)
  }
}

set.seed(101L)
for (n in c(2L, 3L, 5L, 9L, 25L, 26L, 50L)) {
  mat <- matrix(stats::rnorm(n * 8L), nrow = n, ncol = 8L)
  mat[, 1L] <- seq_len(n)
  mat[, 2L] <- rev(seq_len(n))
  mat[, 3L] <- c(rep(1, n %/% 2L), seq_len(n - n %/% 2L))
  mat[, 4L] <- round(mat[, 4L], 0)
  mat[, 5L] <- c(rep(2, max(1L, n - 1L)), 3)
  mat[, 6L] <- rep(4, n)
  y_untied <- stats::rnorm(n)
  y_tied <- round(stats::runif(n, 0, 2), 0)
  if (length(unique(y_tied)) == 1L) {
    y_tied[1L] <- y_tied[1L] + 1
  }
  verify_window_oracle(mat, y_untied, capture_warnings)
  verify_window_oracle(mat, y_tied, capture_warnings)
}

# 3. Vectorized parse_xlsx_row_cells() edge cases
shared <- c("first &amp; one", "second")
date_styles <- c(FALSE, TRUE)

# Mixed r= and missing r=, inlineStr, boolean, date, non-numeric date, entity, empty
row_mixed <- paste0(
  "<row r=\"1\">",
  "<c t=\"s\"><v>0</v></c>",
  "<c r=\"C1\" s=\"1\"><v>45292</v></c>",
  "<c t=\"b\"><v>1</v></c>",
  "<c r=\"F1\" t=\"inlineStr\"><is><t>x &lt; y</t></is></c>",
  "<c r=\"G1\" s=\"1\"><v>not_a_num</v></c>",
  "<c r=\"H1\"/>",
  "</row>"
)
parsed_mixed <- parse_xlsx_row_cells(row_mixed, shared, date_styles)
expect_identical(parsed_mixed$cols, c(1L, 3L, 4L, 6L, 7L, 8L))
expect_identical(
  parsed_mixed$vals,
  c(
    "first &amp; one",
    "2024-01-01",
    "TRUE",
    "x < y",
    "not_a_num",
    NA_character_
  )
)

expect_error(
  parse_xlsx_row_cells('<row><c t="s"><v>2</v></c></row>', shared, date_styles),
  "Invalid shared string index"
)

# All missing r= attributes
row_no_r <- paste0(
  "<row>",
  "<c t=\"s\"><v>1</v></c>",
  "<c t=\"b\"><v>0</v></c>",
  "<c><v>3.25</v></c>",
  "</row>"
)
parsed_no_r <- parse_xlsx_row_cells(row_no_r, shared, logical(0))
expect_identical(parsed_no_r$cols, c(1L, 2L, 3L))
expect_identical(parsed_no_r$vals, c("second", "FALSE", "3.25"))

# Empty row
expect_identical(
  parse_xlsx_row_cells("<row/>", shared, date_styles),
  list(cols = integer(0), vals = character(0))
)

# Fixture read check
fixture <- fixture_path("session_fixture.xlsx")
fx_df <- read_xlsx_base(fixture, sheet = 1L)
expect_true(is.data.frame(fx_df) && nrow(fx_df) > 0L)

# 4. harmonize_terms() prefilter equivalence across modes & sentinel edge cases
data(dictionary_generic, package = "sapid")
data(dictionary_specific, package = "sapid")
terms_in <- c(
  "amer",
  "acidité",
  "boisé fruité",
  "SALÉ",
  "mineral amer",
  "inconnu",
  NA_character_,
  ""
)
res_word <- harmonize_terms(dictionary_generic, terms_in, mode = "word")
expect_identical(res_word[1:4], c("BITTER", "ACID", "WOODY FRUITY", "SALTY"))
expect_identical(res_word[6L], "INCONNU")
expect_true(is.na(res_word[7L]))

res_fb <- harmonize_terms(
  dictionary_generic,
  c("amer", NA_character_),
  mode = "word",
  fallback = TRUE
)
expect_identical(res_fb[1L], "BITTER")
expect_true(is.na(res_fb[2L]))

dict_sent <- data.frame(
  original = c("MINERAL AMER", "AMER", "DROP_ME"),
  translated = c("BITTER_MIN", "BITTER", NA_character_),
  stringsAsFactors = FALSE
)
expect_identical(
  harmonize_terms(
    dict_sent,
    c("mineral amer", "amer", "drop_me"),
    mode = "word"
  ),
  c("BITTER_MIN", "BITTER", NA_character_)
)
expect_identical(
  harmonize_terms(
    dict_sent,
    c("mineral amer", "drop_me"),
    mode = "word",
    fallback = TRUE
  ),
  c("BITTER_MIN", "DROP_ME")
)
expect_identical(
  harmonize_terms(dict_sent, c("mineral amer", "superamer"), mode = "fixed"),
  c("BITTER_MIN", "SUPERBITTER")
)
expect_identical(
  harmonize_terms(dict_sent, c("mineral amer", "amer"), mode = "substring"),
  c("BITTER_MIN", "BITTER")
)

# Multi-digit base-4 placeholder tokens cannot collide with numeric/regex patterns
dict_num <- data.frame(
  original = c(
    "LONG_TOKEN_FIVE",
    "ALPHA",
    "BETA",
    "GAMMA",
    "DELTA",
    "[0-9]+",
    "1"
  ),
  translated = c("FIVE_OK", "A_OK", "B_OK", "G_OK", "D_OK", "NUM", "ONE"),
  stringsAsFactors = FALSE
)
expect_identical(
  harmonize_terms(
    dict_num,
    c("long_token_five 123", "alpha"),
    mode = "substring"
  ),
  c("FIVE_OK NUM", "A_OK")
)
dict_num_word <- dict_num[dict_num$original != "[0-9]+", , drop = FALSE]
expect_identical(
  harmonize_terms(
    dict_num_word,
    c("long_token_five 1", "alpha"),
    mode = "word"
  ),
  c("FIVE_OK ONE", "A_OK")
)

# 5. pkendall_lut() exact symmetry avoids tail underflow at n = 20 and n = 25
pkendall_lut <- get("pkendall_lut", envir = ns)
for (n_lut in c(20L, 25L)) {
  lut_v <- pkendall_lut(n_lut)
  expected_extreme <- 2 / factorial(n_lut)
  expect_true(all(lut_v > 0))
  expect_true(abs(lut_v[1L] - expected_extreme) / expected_extreme < 1e-12)
  expect_true(
    abs(lut_v[length(lut_v)] - expected_extreme) / expected_extreme < 1e-12
  )
  expect_identical(lut_v, rev(lut_v))
}
