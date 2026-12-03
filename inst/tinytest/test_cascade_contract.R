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
ensure_dir <- get("ensure_dir", envir = ns)

# 1. .cascade_check_export_dir and .cascade_load_name removed; ensure_dir handles nested/existing/empty
expect_false(exists(".cascade_check_export_dir", envir = ns, inherits = FALSE))
expect_false(exists(".cascade_load_name", envir = ns, inherits = FALSE))

withr::with_tempdir({
  nested <- file.path(getwd(), "a", "b", "c")
  expect_false(dir.exists(nested))
  ret <- ensure_dir(nested)
  expect_identical(ret, nested)
  expect_true(dir.exists(nested))
  # Idempotent on existing dir and safe on empty string
  expect_identical(ensure_dir(nested), nested)
  expect_identical(ensure_dir(""), "")
})

# 2. Exact inventory of remaining .cascade_* wrappers in sapid
cascade_wrappers <- sort(ls(ns, pattern = "^\\.cascade_", all.names = TRUE))
expected_wrappers <- sort(c(
  ".cascade_keep_best_candidates",
  ".cascade_load_chromatograms",
  ".cascade_make_confident",
  ".cascade_make_other",
  ".cascade_no_other",
  ".cascade_prepare_comparison",
  ".cascade_prepare_hierarchy",
  ".cascade_prepare_plot",
  ".cascade_preprocess_chromatograms"
))
expect_identical(cascade_wrappers, expected_wrappers)

# 3. Upstream cascade namespace contract: symbol exists, is a function,
# expected parameters exist, and no unexpected mandatory arguments appeared.
cascade_ns <- asNamespace("cascade")
expected_contract <- list(
  keep_best_candidates = "df",
  make_confident = c("df", "score"),
  prepare_comparison = c(
    "features_informed",
    "features_not_informed",
    "candidates_confident",
    "min_similarity_prefilter",
    "min_similarity_filter",
    "mode"
  ),
  make_other = "dataframe",
  no_other = "dataframe",
  prepare_hierarchy = c("dataframe", "type", "detector"),
  prepare_plot = "dataframe",
  preprocess_chromatograms = c("list", "name"),
  load_chromatograms = "file"
)

for (sym in names(expected_contract)) {
  expect_true(
    exists(sym, envir = cascade_ns, inherits = FALSE),
    info = paste("Missing cascade internal:", sym)
  )
  fn <- utils::getFromNamespace(sym, "cascade")
  expect_true(is.function(fn), info = paste("Not a function:", sym))
  fmls <- formals(fn)
  req <- expected_contract[[sym]]
  expect_true(
    all(req %in% names(fmls)),
    info = paste("Missing expected formal(s) in cascade:::", sym)
  )
  extra_fmls <- setdiff(names(fmls), req)
  for (ex in extra_fmls) {
    is_missing_default <- identical(fmls[[ex]], quote(expr = ))
    expect_false(
      is_missing_default,
      info = paste("Unexpected required formal", ex, "in cascade:::", sym)
    )
  }
}
