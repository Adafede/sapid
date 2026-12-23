# Agent notes for `sapid`

R package: sensory evaluation (flash profiles, napping, Chasselas modulation,
3-AFC) combined with LC-MS/CAD/TIMA and 1D NMR data. Build, test and lint
commands are in [CONTRIBUTING.md](CONTRIBUTING.md); they are not repeated here.

## Rules

- Never run `R CMD INSTALL .`, `pkgload::load_all(".")`,
  `covr::package_coverage(".")`, `lintr::lint_package(".")` or
  `roxygen2::roxygenise()` in the repository root: with `LazyData: TRUE` they
  scan the large gitignored research files under `data/` and stall. Work from
  the built tarball or from a temp copy of the tracked files
  (`git ls-files`), then copy `man/` and `NAMESPACE` back.
- Never mention this file in `README*`, `CONTRIBUTING.md`, `NEWS.md`,
  `DESCRIPTION`, `vignettes/`, `man/` or `R/`. Commit changes to it separately,
  and add no AI trailers to commit messages.
- Tests and scripts must leave no `Rplots*.pdf` behind
  (`find . -maxdepth 3 -name 'Rplots*'`).
- Do not wrap calls in `tryCatch()`, `suppressWarnings()` or
  `suppressMessages()` to hide unexpected conditions.
- CI requires 100% line coverage, zero `lintr` lints, zero spelling errors
  (en-US; add only real domain terms to `inst/WORDLIST`) and `R CMD check`
  `Status: OK`. Run tests in a UTF-8 locale and, for `harmonize_terms()`, also
  with `LC_ALL=C`.
- `lintr` needs `sapid` installed, otherwise `object_usage_linter` reports
  false positives. Check global bindings with
  `tools:::.check_code_usage_in_package()`, not raw `codetools`.
- `README.md` is rendered from `README.qmd`; `.Rbuildignore` must stay sorted.

## Layout

- `R/utils_*.R`: shared helpers (statistics, `.xlsx` reader, `cascade`
  wrappers, coercion). `R/*_helpers.R`: internals of the correlation and NMR
  pipelines. Each `plot_*()` has a pure `prepare_*_plot_data()` that tests
  target; rendering only calls `ggplot2`.
- `inst/tinytest/`: tests, run through `tests/tinytest.R`.
- `data/*.rda`: the published tables; do not regenerate or edit them.
- `inst/scripts/reproduce_publication.R`: article settings.

## Invariants that are easy to break

- Taste intensity of a fraction is a mean per juror, never a sum: panel size
  differs between sessions.
- Statistics must match their reference: Kendall p-values equal
  `stats::cor.test()`; the 3-AFC curve has chance level `1/m` and its
  threshold at `(1 + 1/m) / 2`.
- A selection shown in a figure must not be made on the outcome it displays
  (figure 2 of `plot_correlations()` picks windows from ion signal only).
- `harmonize_terms(mode = "word")`: longest patterns first, Unicode-aware
  delimiters instead of `\b`, placeholders so translated text is never matched
  again, and `toupper_utf8()` instead of `toupper()`.
- `plot_napping()` opens its own PDF device and restores `par()`, the `device`
  option and `.Random.seed`; FactoMineR and SensoMineR otherwise leak plots.
- Fractions sort numerically (`order_numeric_labels()`), and fraction labels
  come from the data, not from argument order.
- `.onAttach()` passes `lib.loc = libname` to `utils::citation()` so the
  package loads from a temporary library.
- `plot_profiles()` keeps its ignored `*_extract` arguments (they warn).
