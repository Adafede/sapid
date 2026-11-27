# Audit

Scientific-consistency and slop audit of `sapid` 0.0.0.9002, started from
commit `3a1baff`.

## 0. Baseline and specification

### Baseline (before any edit)

| Check | Command | Result |
| --- | --- | --- |
| Build | `R CMD build --no-build-vignettes --no-manual .` | OK |
| Install | `R CMD INSTALL -l $TMP/lib` | OK |
| Tests, `LANG=C` | `tinytest::test_package("sapid")` | aborts in `test_core_functions.R` (`harmonize_terms()` on unmarked `"BOISÉ"` literal: invalid UTF-8 in C locale) |
| Tests, `LANG=en_US.UTF-8` | same | 523/523 pass |
| Format | `air format . --check` | clean |
| Lint | `jarl check .` | clean |
| Plot artifacts | `find . -maxdepth 3 -name 'Rplots*'` | none |

### Intended specification

Sources: `DESCRIPTION`, `README.qmd`, roxygen in `R/`, `NEWS.md`, vignettes,
and the accompanying article (doi:10.1016/j.crfs.2025.101043).

- **Sensory ratings**: 0–10 intensity scale per juror, fraction and harmonized
  descriptor. Panel intensity of a descriptor in a fraction is the sum over
  jurors (`load_consistent_profiles()`, `prepare_taste_intensities_df()`).
- **Consistency filter**: a harmonized descriptor is kept when used by at least
  `min_jury` distinct jurors.
- **RMS juror scaling**: \(y'_{ij} = y_{ij}\, s_{\text{global}} / s_j\),
  \(s_j = \sqrt{\operatorname{mean}_i(y_{ij}^2)}\) over positive ratings.
- **Ion–taste correlation**: for each descriptor and each window of `w`
  consecutive fractions (`w` in `widths`), correlate the MZmine feature area
  with the panel intensity. Pearson when both vectors pass Shapiro–Wilk
  (\(\alpha = 0.05\)), Kendall \(\tau_b\) otherwise; exact Kendall null
  distribution without ties for \(n < 50\), normal approximation with tie
  correction otherwise (same rules as `stats::cor.test()`). BH adjustment
  per window, per taste, or globally. Optional Greiner transform
  \(r = \sin(\pi\tau/2)\).
- **m-AFC psychometric curve**: \(P(c) = \gamma + (1-\gamma)\,
  \operatorname{logistic}(\beta(\log_{10} c - \mu))\), \(\gamma = 1/m\),
  binomial likelihood with Gaussian penalty \(\tfrac{\lambda}{2}(\log\beta)^2\);
  threshold \(c_{50} = 10^{\mu}\) where \(P = (1+\gamma)/2\); delta-method
  95 % band on the linear predictor.
- **Paired modulation test**: Pratt (1959) signed-rank test with zero and tie
  variance correction and continuity correction, or exact binomial sign test.
- **NMR clustering**: area-normalized 1H spectra, solvent window excluded,
  peaks merged within `peak_width_ppm / 2`, integrated, square-root
  transformed, Euclidean or Canberra distance, Ward (`ward.D2`) linkage.

### Glossary (one meaning each)

| Term | Meaning in this repository |
| --- | --- |
| fraction | Chromatographic fraction `M_<n>` of the *S. chirayita* extract; `fraction_<n>` in sensory tables, `<n>` in `groups`/`napping_coordinates` |
| session | Tasting session label `session_<k>`, where `<k>` is the fraction cluster index (1 = fractions 17–21 … 7 = fractions 64–71), not chronological order |
| jury / juror | Panelist; `jury_<nn>` in `profiles`/`chasselas`/`concentration_afc`, `J<n>` in `napping_descriptors` |
| taste / descriptor | Sensory attribute; `taste_original` as written, `taste_harmonized` after dictionaries |
| value | Rating on the 0–10 intensity scale |
| intensity_taste | Sum of (imputed) juror ratings of one descriptor in one fraction |
| intensity_ion | MZmine feature peak area in one fraction (arbitrary units) |
| concentration | Extract concentration in mg/L (AFC series) |
| afc_correct / afc_total | Panel-level correct / total forced-choice responses at one concentration |
| m-AFC | m-alternative forced choice; chance level \(\gamma = 1/m\) |
| group | NMR cluster color from `cluster_nmr()` |
| mass | Fraction mass in mg |

### Module map and data flow

```
raw .xlsx ──read_xlsx_base── load_session ──┬─ prepare_profiles ──► profiles
(get_session_info)                          ├─ prepare_napping ───► napping_*
                                            └─ prepare_chasselas ─► chasselas
AFC .xlsx ── prepare_concentration ─────────────────────────────► concentration_afc
profiles ── load_consistent_profiles ── prepare_taste_intensities_df ─┐
MZmine csv ── prepare_ion_intensities_df ────────────────────────────┴─ correlate_ion_taste_intensities ─► correlations.tsv ─► plot_correlations
TIMA tsv ── load_confident_candidates (cascade) ─► plot_correlations, plot_profiles
Bruker 1H ── cluster_nmr ─► groups ─► plot_chromatograms
concentration_afc ── fit_afc_psychometric ─► plot_concentration
chasselas ── pratt_wilcox_pvalue / sign_test_pvalue ─► plot_chasselas_modulation
```

Public API: 24 exports in `NAMESPACE`; internal helpers in `R/globals.R`.

### Final state

| Check | Result |
| --- | --- |
| `R CMD build --no-manual` + `R CMD check --no-manual` (vignettes built) | Status: OK |
| `tinytest::test_package("sapid")`, `LANG=en_US.UTF-8` | all pass, including 50 seeded oracle cases (run by `R CMD check`) |
| tarball `lintr::lint_package()` | 0 lints |
| `tools:::.check_code_usage_in_package()` | 0 |
| `spelling::spell_check_package(".")` | 0 |
| `air format . --check`, `jarl check .` | clean |
| `Rplots*` | none |

## 1. Coverage ledger

`y` = read in full; `partial` = skimmed or grepped; `N/A` = generated or
binary, with reason. Findings refer to section 2 (F, T), 5 (O) and 7 (S).

| File | Reviewed | Findings | IDs / note |
| --- | --- | --- | --- |
| `.Rbuildignore` | y | 0 | -  |
| `.agents/architecture.md` | y | 1 | F06  |
| `.agents/testing-and-pitfalls.md` | y | 0 |   |
| `.air.toml` | y | 0 |   |
| `.github/.gitignore` | N/A | 0 | — license/boilerplate/generated bibliography |
| `.github/FUNDING.yml` | N/A | 0 | — license/boilerplate/generated bibliography |
| `.github/dependabot.yml` | y | 1 | O11  |
| `.github/renovate.json` | y | 1 | O11  |
| `.github/workflows/R-CMD-check.yaml` | y | 0 |   |
| `.github/workflows/altdoc.yaml` | partial | 0 | — skimmed |
| `.github/workflows/archive-github-pages.yml` | partial | 0 | — skimmed |
| `.github/workflows/clear-cache.yml` | partial | 0 | — skimmed |
| `.github/workflows/external-use.yaml` | partial | 0 | — skimmed |
| `.github/workflows/format-check.yaml` | partial | 0 | — skimmed |
| `.github/workflows/r-license-report.yml` | partial | 0 | — skimmed |
| `.github/workflows/remove-old-artifacts.yml` | partial | 0 | — skimmed |
| `.github/workflows/test-coverage.yaml` | partial | 0 | — skimmed |
| `.github/workflows/update-citation-cff.yaml` | partial | 0 | — skimmed |
| `.gitignore` | y | 0 |   |
| `.lintr` | y | 0 |   |
| `AGENTS.md` | y | 0 |   |
| `AUDIT.md` | y | 0 |   |
| `CITATION.cff` | y | 1 | F08  |
| `CONTRIBUTING.md` | y | 0 |   |
| `DESCRIPTION` | y | 1 | F08  |
| `LICENSE.md` | N/A | 0 | — license/boilerplate/generated bibliography |
| `NAMESPACE` | y | 0 |   |
| `NEWS.md` | y | 2 | F15,F09  |
| `R/cluster_nmr.R` | y | 3 | F04,F09,S07  |
| `R/colors.R` | y | 2 | S08,O10  |
| `R/correlate_ion_taste_intensities.R` | y | 7 | F06,F18,F19,O01,O02,O05,F22  |
| `R/data.R` | y | 6 | F10,F11,F12,F13,F14,O06  |
| `R/geom_sigmoid.R` | y | 1 | S03  |
| `R/get_session_info.R` | y | 1 | F02  |
| `R/globals.R` | y | 8 | F01,F03,F06,S04,E01,F20,F22,F23  |
| `R/harmonize_terms.R` | y | 2 | S01,E01  |
| `R/harmonize_terms_df.R` | y | 0 |   |
| `R/load_consistent_profiles.R` | y | 1 | F16  |
| `R/load_session.R` | y | 0 |   |
| `R/plot_chasselas_modulation.R` | y | 2 | O08,F23  |
| `R/plot_chasselas_variation.R` | y | 0 |   |
| `R/plot_chromatograms.R` | y | 0 |   |
| `R/plot_concentration.R` | y | 2 | F03,F08  |
| `R/plot_correlations.R` | y | 6 | F05,F07,F06,O03,O04,F22  |
| `R/plot_descriptors_network.R` | y | 1 | F17  |
| `R/plot_informed_tasting.R` | y | 4 | S01,S05,O09,F25  |
| `R/plot_matrices.R` | y | 0 |   |
| `R/plot_napping.R` | y | 3 | S01,O07,F24  |
| `R/plot_profiles.R` | y | 1 | F21  |
| `R/prepare_chasselas.R` | y | 0 |   |
| `R/prepare_chemical_profiles.R` | y | 0 |   |
| `R/prepare_concentration.R` | y | 1 | F08  |
| `R/prepare_napping.R` | y | 0 |   |
| `R/prepare_profiles.R` | y | 1 | S02  |
| `R/sapid-package.R` | y | 1 | S06  |
| `README.md` | y | 1 | F08  |
| `README.qmd` | y | 1 | F08  |
| `altdoc/quarto_website.yml` | y | 0 |   |
| `codecov.yml` | y | 0 |   |
| `codemeta.json` | y | 1 | F08  |
| `data-raw/sapid_datasets.R` | y | 0 |   |
| `data/chasselas.rda` | y | 0 | — loaded in R; columns/values checked against R/data.R |
| `data/concentration_afc.rda` | y | 0 | — loaded in R; columns/values checked against R/data.R |
| `data/dictionary_generic.rda` | y | 0 | — loaded in R; columns/values checked against R/data.R |
| `data/dictionary_napping.rda` | y | 0 | — loaded in R; columns/values checked against R/data.R |
| `data/dictionary_specific.rda` | y | 0 | — loaded in R; columns/values checked against R/data.R |
| `data/fractions.rda` | y | 0 | — loaded in R; columns/values checked against R/data.R |
| `data/groups.rda` | y | 0 | — loaded in R; columns/values checked against R/data.R |
| `data/napping_coordinates.rda` | y | 0 | — loaded in R; columns/values checked against R/data.R |
| `data/napping_descriptors.rda` | y | 0 | — loaded in R; columns/values checked against R/data.R |
| `data/profiles.rda` | y | 0 | — loaded in R; columns/values checked against R/data.R |
| `grateful-refs.bib` | N/A | 0 | — license/boilerplate/generated bibliography |
| `inst/CITATION` | y | 0 |   |
| `inst/WORDLIST` | y | 1 | F17  |
| `inst/batches/sapid_extract.mzbatch` | partial | 0 | — MZmine/TIMA parameter files; skimmed, not re-run |
| `inst/batches/sapid_extract_prepare_params.yaml` | partial | 0 | — MZmine/TIMA parameter files; skimmed, not re-run |
| `inst/batches/sapid_extract_prepare_params_advanced.yaml` | partial | 0 | — MZmine/TIMA parameter files; skimmed, not re-run |
| `inst/batches/sapid_fractions.mzbatch` | partial | 0 | — MZmine/TIMA parameter files; skimmed, not re-run |
| `inst/batches/sapid_fractions_prepare_params.yaml` | partial | 0 | — MZmine/TIMA parameter files; skimmed, not re-run |
| `inst/batches/sapid_fractions_prepare_params_advanced.yaml` | partial | 0 | — MZmine/TIMA parameter files; skimmed, not re-run |
| `inst/scripts/cluster_nmr.R` | y | 0 | — one 13-line wrapper template (checked by hash) |
| `inst/scripts/correlate_ion_taste_intensities.R` | y | 0 | — one 13-line wrapper template (checked by hash) |
| `inst/scripts/initial_conversion/prepare_chasselas.R` | y | 0 | — one 13-line wrapper template (checked by hash) |
| `inst/scripts/initial_conversion/prepare_concentration.R` | y | 0 | — one 13-line wrapper template (checked by hash) |
| `inst/scripts/initial_conversion/prepare_napping.R` | y | 0 | — one 13-line wrapper template (checked by hash) |
| `inst/scripts/initial_conversion/prepare_profiles.R` | y | 0 | — one 13-line wrapper template (checked by hash) |
| `inst/scripts/plot_chasselas_modulation.R` | y | 0 | — one 13-line wrapper template (checked by hash) |
| `inst/scripts/plot_chasselas_variation.R` | y | 0 | — one 13-line wrapper template (checked by hash) |
| `inst/scripts/plot_chromatograms.R` | y | 0 | — one 13-line wrapper template (checked by hash) |
| `inst/scripts/plot_concentration.R` | y | 0 | — one 13-line wrapper template (checked by hash) |
| `inst/scripts/plot_correlations.R` | y | 0 | — one 13-line wrapper template (checked by hash) |
| `inst/scripts/plot_descriptors_network.R` | y | 0 | — one 13-line wrapper template (checked by hash) |
| `inst/scripts/plot_informed_tasting.R` | y | 0 | — one 13-line wrapper template (checked by hash) |
| `inst/scripts/plot_matrices.R` | y | 0 | — one 13-line wrapper template (checked by hash) |
| `inst/scripts/plot_napping.R` | y | 0 | — one 13-line wrapper template (checked by hash) |
| `inst/scripts/plot_profiles.R` | y | 0 | — one 13-line wrapper template (checked by hash) |
| `inst/scripts/prepare_chemical_profiles.R` | y | 0 | — one 13-line wrapper template (checked by hash) |
| `inst/tinytest/fixtures/concentration_fixture.xlsx` | N/A | 0 | — binary/image fixture; used by tests or README |
| `inst/tinytest/fixtures/session_fixture.xlsx` | N/A | 0 | — binary/image fixture; used by tests or README |
| `inst/tinytest/helpers.R` | partial | 0 | — surveyed; not every assertion re-derived |
| `inst/tinytest/test_advanced_coverage.R` | y | 1 | F07  |
| `inst/tinytest/test_core_functions.R` | y | 3 | F02,S06,E01  |
| `inst/tinytest/test_datasets.R` | y | 1 | E01 — surveyed; not every assertion re-derived |
| `inst/tinytest/test_globals_and_colors.R` | y | 3 | F01,F03,T01  |
| `inst/tinytest/test_low_coverage_error_paths.R` | y | 2 | F04,F07  |
| `inst/tinytest/test_plot_harmonize_session.R` | y | 1 | F21 — surveyed; not every assertion re-derived |
| `inst/tinytest/test_plots_and_correlations.R` | y | 2 | F23,F25 — surveyed; not every assertion re-derived |
| `inst/tinytest/test_prepare_and_napping_paths.R` | partial | 0 | — surveyed; not every assertion re-derived |
| `man/chasselas.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/cluster_nmr.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/concentration_afc.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/correlate_ion_taste_intensities.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/dictionary_generic.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/dictionary_napping.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/dictionary_specific.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/figures/logo.svg` | N/A | 0 | — binary/image fixture; used by tests or README |
| `man/figures/sapid-workflow.svg` | N/A | 0 | — binary/image fixture; used by tests or README |
| `man/fractions.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/geom_sigmoid.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/get_session_info.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/groups.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/harmonize_terms.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/harmonize_terms_df.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/load_consistent_profiles.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/load_session.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/napping_coordinates.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/napping_descriptors.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/plot_chasselas_modulation.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/plot_chasselas_variation.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/plot_chromatograms.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/plot_concentration.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/plot_correlations.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/plot_descriptors_network.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/plot_informed_tasting.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/plot_matrices.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/plot_napping.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/plot_profiles.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/prepare_chasselas.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/prepare_chemical_profiles.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/prepare_concentration.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/prepare_napping.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/prepare_profiles.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/profiles.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/sapid-data.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/sapid-package.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `man/sigmoid.Rd` | N/A | 0 | — generated by roxygen2 from R/; regenerated |
| `prek.toml` | y | 0 |   |
| `tests/tinytest.R` | y | 0 |   |
| `vignettes/.gitignore` | N/A | 0 | — license/boilerplate/generated bibliography |
| `vignettes/articles/I-sensory.qmd` | y | 0 |   |
| `vignettes/articles/II-correlations.qmd` | y | 1 | F09  |
| `vignettes/sapid.qmd` | y | 1 | F09  |
## 2. Findings

| ID | Severity | Category | Location | Description | Evidence | Fix | Commit |
| --- | --- | --- | --- | --- | --- | --- | --- |
| F01 | CRITICAL | impl | `R/globals.R` `prepare_ion_intensities_df()` | `min_width` run filter counted over MZmine column order, not adjacent fractions. The shipped table is ordered M_17, M_23, M_18, M_24, ... The existing test encoded the bug. | Red test with columns 3, 1, 2 plus permutation-invariance test | Sort area columns by fraction number | `b9465d9` |
| F02 | MINOR | impl | `R/get_session_info.R` | Unknown session failed only through `switch(NULL)` ("EXPR must be a length 1 vector") | Test | Explicit validation and message | `2a36ec9` |
| F03 | MAJOR | math | `R/globals.R` `fit_afc_psychometric()` | Unidentifiable thresholds returned silently: one concentration (arbitrary mu), all-correct (EC50 1e-11 mg/L), all-wrong (1e30 mg/L, zero-width band); singular Hessian replaced by invented `diag(0.05, 0.05)`; literal `1.96`; unused `c_p50` | Probe runs; 4 red tests | Error / warnings, NA band, `qnorm(0.975)`, drop `c_p50`, warn on non-convergence | `b368b3a` |
| F04 | MAJOR | impl | `R/cluster_nmr.R` | Integration rows labelled by argument order of `experiments_fractions`; AlpsNMR returns on-disk order | Reversed-order run changed cluster membership in the Bruker fixture | Label from `NMRExperiment` metadata; join traces by ID | `8627475` |
| F05 | MAJOR | semantic | `R/plot_correlations.R` | Figure 3 divides BITTER ion areas by 300 and PUNGENT by 100 under "Feature intensity"; ranking score undocumented | Code reading | Axis label and `@details` state factors and score | `37a02cc` |
| F06 | MINOR | semantic/slop | `R/globals.R`, exported docs | Internal helper accepted and ignored `imputation_factor`; docs implied ion areas are imputed | Code reading | Parameter removed from helper; docs say only taste ratings are imputed | `8fb9c75`, `d79058d` |
| F07 | MINOR | impl | `R/plot_correlations.R` | `abs()` on adjusted p; errors mention internal `fractions.x`; missing RT column silently collapses isomers | Code reading | Removed `abs()`, rewrote messages, warning | `37a02cc` |
| F08 | MAJOR | semantic | `DESCRIPTION`, `CITATION.cff`, `codemeta.json`, `R/data.R`, `R/plot_concentration.R`, `R/prepare_concentration.R`, README | "Ascending Forced Choice" for AFC (alternative forced choice); 3-AFC called a "recognition" threshold; penalized fit called plain maximum likelihood | Definition of m-AFC; code | Terminology corrected; model documented | `b3544c0`, `927584e` |
| F09 | MAJOR | semantic | `R/cluster_nmr.R`, vignettes, NEWS | Distance called Hellinger; peak areas are not re-closed to row sums, so it is not | Legendre and Gallagher 2001 definition | Docs corrected with citation | `b3544c0` |
| F10 | MAJOR | semantic | `R/data.R` `groups` | Said to derive from sensory profiles; comes from `cluster_nmr()` | Code path `cluster_nmr()` writes `groups.tsv` | Doc corrected | `b3544c0` |
| F11 | MINOR | semantic | `R/data.R` `concentration_afc` | No unit; AFC counts described as per-trial, they are panel totals repeated per juror row | Data: one (correct, total) pair per concentration across 12 jurors | Doc corrected | `b3544c0` |
| F12 | MINOR | semantic | `R/data.R` `napping_coordinates` | `fraction` documented as `"fraction_17"`, stored as `"17"` | Data | Doc corrected | `b3544c0` |
| F13 | MINOR | semantic | `R/data.R` `profiles` | `session_<k>` is the fraction cluster, not chronological session | `get_session_info()`; per-session fraction ranges | Documented | `b3544c0` |
| F14 | MINOR | semantic | `R/data.R` `fractions` | Final samples given as `V_xx`; fractions are `M_01`..`M_82` | Data | Doc corrected | `b3544c0` |
| F15 | MINOR | semantic | `NEWS.md` | EC50 stated as 0.525 mg/L; code gives 0.566 mg/L | rows with per-window BH p < 0.05 (local data) | 45048 (`"auto"`) | 42001 (`"kendall"`) | F18 |
| rows with per-window BH p < 0.05 and Greiner r > 0.95 | 14341, 2941 ions | 13962, 3223 ions; UMAMI and WOODY no longer reach the figure | F18 |
| same, `fdr_scope = "taste"` or `"global"` | 0 | 0 | F19 (no change; documented) |
| `fit_afc_psychometric()` on `concentration_afc` | Corrected | `b3544c0` |
| F16 | MINOR | semantic | `R/load_consistent_profiles.R` | RMS doc omitted that only positive ratings enter and did not define `s_global` | Code | Doc corrected | `b3544c0` |
| F17 | MINOR | semantic | `R/plot_descriptors_network.R` | Claimed Fruchterman-Reingold layout; ggraph uses stress ("Using \"stress\" as default layout" in test log) | Test log | Doc corrected | `b3544c0` |
| T01 | MINOR | test | `inst/tinytest/test_globals_and_colors.R` | Pratt test checked against one hand value only | — | Oracle: conditional moments sum(r)/2, sum(r^2)/4 on 50 seeded samples; all agree to 1e-12. Pearson, exact and tied Kendall already compared with `cor.test()` | `5f9bfa4` |
| F18 | MAJOR | math | `R/correlate_ion_taste_intensities.R` | Shapiro-Wilk pretest on the same data chose Pearson or Kendall per pair (two-stage testing; nominal type I error not kept). Was O02 | Pretest design | `correlation_method`, default `"kendall"`; `"auto"` keeps the old rule; test against `cor.test()` | `8d13cea` and next commit |
| F19 | MAJOR | semantic | same, `R/plot_correlations.R` | `p_adjusted` with default `fdr_scope = "window"` read as an FDR, but corrects only within one window. Was O01 | Local data: 0 rows with adjusted p < 0.05 under `"taste"` or `"global"`, 42001 under `"window"` (Kendall); smallest exact two-sided Kendall p is 2/120 (n = 5) to 2/9! (n = 9) | Kept default (maintainer decision); docs state it is a screening score | next commit |
| E01 | MAJOR | impl | `R/harmonize_terms.R` | UTF-8 text not marked as UTF-8 (e.g. `fread()` in a C locale) made `harmonize_terms()` error ("invalid UTF-8"); the suite aborted under `LANG=C`, and test files held raw non-ASCII literals | Reproduced with unmarked `BOIS\xc3\x89` under `LANG=C` | `mark_utf8()` declares valid UTF-8 bytes before PCRE matching; tests use `\u` escapes; suite passes under `LANG=C` | `2e1625c` |
| F20 | MINOR | impl | `R/globals.R` `prepare_ion_intensities_df()` | Area columns without `_M_<n>` got a fraction number by concatenating all digits of the name (`sample2_fr10` -> 210). Was O14 | Test | Error naming the columns | `68a95d0` |
| F21 | MINOR | slop | `R/plot_profiles.R` | Three exported `*_extract` arguments ignored silently. Was O13 | Code | Deprecation warning when supplied | `b13e545` |
| F22 | MAJOR | math | `R/globals.R` `prepare_taste_intensities_df()` | With `complete_grid`, a missing fraction x taste cell got one rating-level baseline while observed cells were sums over raters only; jurors who tasted a fraction but did not name a descriptor were ignored. Was O05 | Hand-computed test (2 jurors, 3 fractions) | Every juror who tasted the fraction contributes; unnamed descriptor = zero rating imputed to baseline | `2e462be` |
| F23 | MAJOR | math | `R/plot_chasselas_modulation.R` | 63 tests starred at p < 0.05 without multiplicity adjustment; group labels from a second hard-coded date table. Was O08 | 12 Pratt stars raw, 0 after BH | `p_adjust` (default `"BH"`), caption states method and test count; labels keyed by `session`, tested against `profiles` | `6e59933` |
| F24 | MINOR | impl | `R/plot_napping.R` | An odd number of non-empty coordinate columns silently mispaired X/Y groups in the MFA | Code | Error naming the column count | `054a495` |
| F25 | MINOR | impl | `R/plot_informed_tasting.R` | Classical tasting concentration hard-coded; fractions without mass dropped silently by `aggregate()`. Was O09 | Code | `raw_concentration` argument (default 3.10), error if absent, warning for missing masses | `3bba440` |

## 3. Behavior changes

| Output | Before | After | Cause |
| --- | --- | --- | --- |
| `prepare_ion_intensities_df()` on local `fractions.csv`, `min_width = 5` | 179489 rows, 7451 features | 195821 rows, 7821 features (3 lost, 373 gained) | F01 |
| `correlate_ion_taste_intensities()` defaults on local data | 6787831 rows | 7977888 rows | F01 |
| rows with BH p < 0.05 and r > 0.95 | 2230 | 3051 | F01 |
| distinct (ion, taste, window) with BH p < 0.05 | — | 804 only before, 18070 only after | F01 |
| correlation rows, local data, Kendall default | 7977888 | 8573575 | F22 |
| rows with per-window BH p < 0.05 | 42001 | 46150 | F22 |
| rows with per-window BH p < 0.05 and Greiner r > 0.95 | 13962 (3223 ions) | 13962 (3223 ions) | F22 |
| Chasselas modulation stars (Pratt, 63 tests) | 2 `**`, 10 `*` | none (BH); `p_adjust = "none"` restores | F23 |
| `fit_afc_psychometric()` on `concentration_afc` | EC50 0.566 mg/L | 0.566 mg/L | unchanged |
| `fit_afc_psychometric()` degenerate input | silent estimate | error or warning; band NA if Hessian singular | F03 |
| `cluster_nmr()` with sorted default experiments | — | unchanged | F04 |
| `plot_correlations()` figure 3 | — | same data, new axis label | F05 |

## 4. Renames and interface changes

| Old | New | Scope |
| --- | --- | --- |
| `prepare_ion_intensities_df(..., imputation_factor)` | argument removed | internal |
| `fit_afc_psychometric()$c_p50` | removed | internal |
| `.onAttach()` "Welcome to sapid" | removed; citation still printed | startup message |
| Error text in `get_session_info()`, `plot_correlations()` | rewritten | messages |

No exported function signature changed.

## 5. Open questions

| ID | Location | Question | Interpretations | Recommendation |
| --- | --- | --- | --- | --- |
| O01 | `correlate_ion_taste_intensities()` | Resolved as F19: default scope kept, documented as a screen. Any significance claim in the article should name the per-window family | — | — |
| O02 | same | Resolved as F18 | — | — |
| O03 | `plot_correlations()` | Resolved: ranking score documented as a heuristic (`37a02cc`) | — | — | — |
| O04 | `plot_correlations()` vs `correlate_ion_taste_intensities()` | Resolved, no change: the table stores raw tau and the plot transforms once (idempotent via `method`), so differing defaults are intended | — | — |
| O05 | `prepare_taste_intensities_df()` | Resolved as F22 | — | — |
| O06 | datasets | `session` stores the cluster index; juror IDs `J<n>` (napping) and `jury_<nn>` (profiles) are not linked | naming kept for data compatibility | Rename to `cluster` in a data release; publish ID mapping |
| O07 | `plot_napping()` | Word counts stay a supplementary `type = "s"` group: `type = "f"` makes `FactoMineR::plot.MFA()` fail ("differing number of rows: 66, 38"). Odd coordinate column counts now error (F24). `nappeplot()` shows 12 jurors | (a) keep `"s"`; (b) `"f"` with `graph = FALSE` and own plots | (b) if the word projection is interpreted |
| O08 | `plot_chasselas_modulation()` | Resolved as F23 | — | — |
| O09 | `plot_informed_tasting()` | Resolved as F25; the three French -> English mappings stay hard-coded | — | — |
| O10 | `R/colors.R` | `discrete_rainbow_7` is every second color of the 14-color set, not Tol's 7-color scheme | | Decide palette; cite source |
| O11 | `.github/` | Both Dependabot and Renovate configured | | Keep one |
| O12 | `inst/scripts/` | 17 wrappers each call one export with defaults; referenced only by `AGENTS.md` | pipeline entry points vs. slop | Keep only if cited as the reproduction path |
| O13 | `plot_profiles()` | Resolved as F21; remove the arguments in the next release | — | — |
| O14 | `prepare_ion_intensities_df()` | Resolved as F20 | — | — |

## 6. Residual risk

- Raw Bruker NMR data, raw sensory `.xlsx` and AFC workbook are not in the
  repository: `cluster_nmr()`, `prepare_*()` and `groups` were verified on
  fixtures only, not regenerated.
- `plot_correlations()` and `plot_profiles()` were not re-run on the local
  TIMA results; only `correlate_ion_taste_intensities()` was.
- Plots are checked as valid PDFs, not visually.
- MZmine/TIMA parameter files (`inst/batches/`) were not re-run.
- `cascade` internals are called through `getFromNamespace()`; API drift is
  caught only by tests.

## 7. Slop removal

| ID | Item | Proof / reason | Commit |
| --- | --- | --- | --- |
| S01 | Narrating comments in `harmonize_terms.R` ("Legacy"/"Modern"/"Pass 1/2"), `plot_napping.R`, `plot_informed_tasting.R` | Restate the next line | `de3f16e` |
| S02 | `## problem due to FIZZ export` | Replaced by the rule it applies | `de3f16e` |
| S03 | ASCII banners in `geom_sigmoid.R`; raw URL credit | ggbump credited with license (MIT, from its DESCRIPTION) | `de3f16e` |
| S04 | `imputation_factor` in internal helper, `c_p50`, literal `1.96` | grep: no reader | `8fb9c75`, `b368b3a` |
| S05 | Positional `raw_fractions[[3L]]` | Replaced by `$mass` | `de3f16e` |
| S06 | "Welcome to sapid" startup message | Verbose success message | `de3f16e` |
| S07 | "Using it for interpolation ..." message | Shortened | `de3f16e` |
| S08 | `discrete_rainbow_14` holds 15 values | Comment states the 15th grey | `de3f16e` |

Deleted files: none (no file was provably unused; see O11, O12).

References checked: doi:10.1007/s004420100716 (Crossref: Legendre and
Gallagher 2001, Oecologia); ggbump license (DESCRIPTION: MIT). Not
verifiable from this environment: Paul Tol color-scheme page
(`personal.sron.nl` did not resolve); the URL was removed from the comment.

Banned-vocabulary sweep (`git grep -inE` over the Phase 4 list): remaining
hits are LICENSE text, cited titles in the generated README bibliography,
"Comprehensive R Archive Network" in `codemeta.json`, and the technical term
"placeholder" for the sentinel tokens in `harmonize_terms()`.
