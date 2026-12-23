# sapid

- Taste intensity of a fraction is now the mean rating per juror instead of
  the sum over jurors, in `correlate_ion_taste_intensities()`,
  `plot_correlations()`, `plot_profiles()` and `plot_informed_tasting()`. The
  tasting panels had 9 to 12 jurors depending on the session, so sums stepped
  at session boundaries inside the correlation windows. With
  `complete_grid = TRUE` the mean is over all jurors who tasted the fraction,
  otherwise over those who named the descriptor. Correlations and figures
  change. `plot_informed_tasting(normalize_panelists = )` now only controls
  RMS juror scaling.
- `plot_informed_tasting()`: in the classical tasting a juror's single
  intensity rating is shared between the descriptors that juror gave instead
  of being counted once per descriptor (`BITTER` goes from 85.7% to 91.6% on
  `concentration_afc`). The raw tasting table now needs a `jury` column.
- `plot_correlations()`: the second figure showed, for each ion, the window
  with the highest correlation among all windows. It now shows the window
  holding the largest summed area of the ion, chosen without reference to the
  taste.
- `plot_concentration()`: the intensity panel prints how many jurors of the
  panel have a rating at each concentration and its axis says that only jurors
  naming a descriptor are shown.
- `cluster_nmr()`: spectral traces were sums over 0.001 ppm bins holding
  unequal numbers of points, which made them oscillate from bin to bin; sums
  are rescaled to the median bin size.
- `cluster_nmr()`: detected peak positions were merged by chaining neighbors
  closer than `peak_width_ppm`, so a crowded spectral region of any width
  collapsed into one integration window at its mean shift and the rest of its
  signal was dropped. Groups now span at most `peak_width_ppm` and are
  integrated around their midpoint. Cluster assignments can change.
- `harmonize_terms()` and `prepare_profiles()`: lowercase accented descriptors
  (e.g. `"boisé"`) were not harmonized in a C locale, where `toupper()`
  only folds ASCII letters.
- Documentation: the Zenodo record holds the processed tables, not the raw
  data; `concentration_afc` has no rows for jurors who gave no descriptor at a
  concentration.
- Fixed numerical underflow in `pkendall_lut()` via exact symmetry, inverted
  the `correlate_ion_taste_intensities()` loop order (windows outer, tastes
  inner) with integer `dx_mat` storage for `n <= 25`, and deduplicated
  `(id_ion, id_taste, fractions)` rows before `"taste"`/`"global"` BH
  adjustment.
- Fixed `plot_concentration()` to compute weighted taste totals (`m`) from raw
  ratings before overwriting `value` with group means, and ordered `taste`
  factor levels explicitly.
- Removed the Cartesian `merge()` in `plot_correlations()`, extracted
  `validate_plot_correlations_args()` and `prepare_correlations_plot_data()`,
  exposed `normalize_panelists = FALSE`, preserved resolved chromatographic
  isomers via greedy `rt_bin` clustering in
  `select_bitter_iridoid_correlations()`, removed the `fractions.x` alias,
  added deterministic `id_ion` tie-breaking, guarded `NA` `p_adjusted` and
  `correlation`, and filtered `ylab_feat` scale labels to tastes present.
- Added `seed = 1L` (restoring `.Random.seed` on exit) and pre-device
  `prepare_napping_data()` validation to `plot_napping()`, and restored `par()`
  when running interactively with `output = NULL`.
- Hardened `sigmoid()`, `format_scaled_number()`, `harmonize_terms()`,
  `fit_afc_psychometric()`, `prepare_sensory.R`, `plot_profiles()`,
  `plot_informed_tasting()`, `plot_chromatograms()` (exposing `ylim`),
  `plot_descriptors_network()` (explicit `layout = "stress"`),
  `plot_chasselas.R`, `plot_matrices()`, `cluster_nmr()`, `utils_xlsx.R`,
  `sessions.R`, `prepare_chemical_profiles()`, and shared
  `extract_fraction_number()` / duplicate `_M_<n>` checks in `utils_data.R` and
  `utils_intensities.R`.
- `plot_correlations()`: documented that, with the default
  `greiner_kendall = TRUE`, `min_corr = 0.95` applies to sin(pi / 2 \* tau) for
  Kendall rows, i.e. to Kendall's tau > 0.798 (up to 1, 2 or 3 discordant pairs
  for untied windows of 5 or 6, 7 or 8, and 9 fractions); with
  `greiner_kendall = FALSE` only tau = 1 passes for those widths. Defaults are
  unchanged. Retained rows are now called "screened" rather than "significant"
  in the title, documentation and error messages, since the default per-window
  BH adjustment is a screen, not family-wide FDR control.
- New `inst/scripts/reproduce_publication.R` reruns the NMR clustering,
  ion-taste correlation and Chasselas modulation analyses with the settings
  described in the published article (Canberra distance, Shapiro-Wilk pretest,
  unadjusted sign test). The other analysis scripts state where their defaults
  differ from the article.
- `cluster_nmr()`: peak detection no longer fails when speaq cannot be loaded
  (speaq 2.7.0 imports functions that rvest 1.1.0 removed). sapid then runs
  speaq's `detectSpecPeaks()` algorithm itself, serially, and uses speaq again
  once it loads.
- `plot_napping()` and `plot_informed_tasting()`: validated odd coordinate
  column counts before calling `SensoMineR::pmfa()` and filtered missing
  fraction masses before `stats::aggregate()` so clear diagnostic errors are
  raised.
- `harmonize_terms()` and `correlate_ion_taste_intensities()`: deduplicated
  input terms prior to case folding, scoped pass-2 placeholder expansion, cached
  per-window Kendall sign matrices, and reduced intermediate table allocations
  with identical outputs.
- Internal condition hygiene: removed silent `tryCatch()`, `suppressWarnings()`,
  and `suppressMessages()` wrappers across `R/` and tests so unexpected warnings
  and errors surface directly.
- Decomposed correlation, NMR clustering, and `geom_sigmoid()` modules into
  focused internal helpers and added upfront input validation in
  `load_session()`, `load_consistent_profiles()`, `plot_chromatograms()`,
  `prepare_chemical_profiles()`, and all `plot_*()` entry points.
- Separated pure data preparation (`prepare_*_plot_data()`) from `ggsave()`
  rendering in `plot_profiles()`, `plot_concentration()`,
  `plot_informed_tasting()`, `plot_descriptors_network()`, and
  `plot_chasselas_modulation()`.
- Vectorized small-window Kendall correlation and tie-variance calculations,
  `.xlsx` row cell XML parsing, and dictionary pre-filtering in
  `harmonize_terms()` while preserving exact numerical and sentinel semantics.
- Replaced private `cascade` directory-creation and file-name imports with
  internal `ensure_dir()` and base `basename()`, and added offline `cascade`
  namespace contract tests.
- Documentation: corrected the `README` scope table so `plot_profiles()` is
  listed under LC-MS, CAD, and TIMA inputs rather than standalone sensory mode.
- `correlate_ion_taste_intensities()` / `plot_correlations()`
  (`complete_grid = TRUE`): every juror who tasted a fraction now contributes to
  every descriptor sum, with unnamed descriptors imputed as zero ratings.
  Missing cells were previously a single baseline value.
- `plot_chasselas_modulation()`: p-values are adjusted across all taste x group
  tests (`p_adjust = "BH"`); on `chasselas` no test remains below 0.05.
  `p_adjust = "none"` gives the previous unadjusted stars.
- `plot_napping()`: an odd number of coordinate columns is an error.
- `plot_informed_tasting()`: new `raw_concentration` (default 3.10 mg/L);
  missing fraction masses warn.
- `plot_profiles()`: `*_extract` arguments are deprecated and warn.
- `harmonize_terms()`: accepts UTF-8 text not marked as UTF-8 (C locale).
- MZmine area columns without `_M_<n>` in the file name are an error.
- `correlate_ion_taste_intensities()`: new `correlation_method`, default
  `"kendall"` (Kendall's tau_b for every pair). The previous behavior, a
  Shapiro-Wilk pretest choosing Pearson or Kendall, is `"auto"`. On the author's
  local study data (not distributed; no committed script reproduces this count),
  rows with per-window adjusted p < 0.05 go from 45048 to 42001.
- `fdr_scope = "window"` (default) is documented as a per-window screen: on the
  author's local study data (not distributed) no test passes 0.05 under
  `"taste"` or `"global"`.
- `correlate_ion_taste_intensities()` and `plot_correlations()`: the `min_width`
  detection filter counted runs over MZmine column order instead of adjacent
  fractions. Results change; on the author's local study data (not distributed;
  no committed script reproduces this count) the number of retained feature rows
  goes from 179489 to 195821.
- `cluster_nmr()`: fraction labels came from the order of
  `experiments_fractions` rather than from the spectra; unsorted input
  mislabeled clusters.
- `plot_concentration()` / internal `fit_afc_psychometric()`: error for a single
  concentration, warning when the threshold lies outside the tested range, no
  confidence band when the Hessian is singular (previously an invented fixed
  covariance).
- `get_session_info()`: explicit error for sessions outside 1 to 8.
- `plot_correlations()`: the third figure's axis label states the BITTER / 300
  and PUNGENT / 100 scaling.
- Documentation: AFC means alternative forced choice; the NMR distance is
  Euclidean on square-root areas, not Hellinger; corrected dataset descriptions
  (`groups`, `concentration_afc`, `napping_coordinates`, `profiles`,
  `fractions`).

# sapid 0.0.0.9002

## Mathematical & Algorithmic Improvements

- **3-AFC psychometric curve (`fit_afc_psychometric()`,
  `plot_concentration()`)**: Replaced the decorative 2-point sigmoid and
  hardcoded `0.12` mg/L threshold with a guessing-corrected binomial
  log-logistic penalized maximum-likelihood fit ($\gamma = 1/3$, Gaussian (L2)
  log-slope penalty $\lambda = 0.05$), delta-method 95% confidence ribbons, and
  analytical $\text{EC}_{50}$ threshold ($0.566\text{ mg/L}$ at $P = 2/3$ on
  `concentration_afc`). Preserved individual juror ratings in Panel A violins
  instead of per-taste means.
- **Pratt's zero-preserving signed-rank test (`pratt_wilcox_pvalue()`,
  `plot_chasselas_modulation()`)**: Replaced the binomial sign test with Pratt's (1959)
  zero-preserving Wilcoxon signed-rank test (`test_method = "pratt"`), retaining
  zero differences during ranking with exact zero- and tie-variance corrections.
- **Greiner's Kendall-to-Pearson transformation, local RT isomer deduplication,
  and Fisher-$z$ desirability scoring (`correlate_ion_taste_intensities()`,
  `plot_correlations()`, `prepare_taste_intensities_df()`)**:
  - Mapped Kendall's $\tau$ to the Pearson-equivalent scale via Greiner's
    relation $r_{\text{eq}} = \sin(\frac{\pi}{2}\tau)$
    (`greiner_kendall = TRUE`).
  - Deduplicated 2D InChIKeys within local retention-time windows
    (`rt_window = 0.5` min) rather than globally across the chromatographic run,
    preserving resolved isomers such as Sweroside (`id_ion = 3640`).
  - Ranked feature-taste candidates by sample-size-adjusted Fisher-$z$
    desirability
    $\text{sign}(r)\tanh(\frac{1}{3}\text{atanh}(|r|)\sqrt{\max(1, n - 3)}) S_{\text{TIMA}}$.
  - Completed the `fraction x taste` grid (`complete_grid = TRUE`) with baseline
    imputation (`imputation_factor * min_v`) and added configurable BH-FDR scope
    (`fdr_scope = c("window", "taste", "global")`).
- **Harmonized consistency filtering and multiplicative RMS panelist scaling
  (`load_consistent_profiles()`, `plot_informed_tasting()`)**: Filtered
  descriptors on harmonized `taste_harmonized` instead of raw `taste_original`
  (recovering `METALLIC` and `CARTON`) and added multiplicative RMS juror
  scaling plus session panel-size weighting (`normalize_panelists = TRUE`).
- **Two-pass sentinel harmonization and synonym aggregation
  (`harmonize_terms()`, `prepare_profiles()`)**: Protected matched dictionary
  spans with sentinel tokens (`\x01<idx>\x02`) to prevent shorter patterns from
  overwriting already-translated substrings, rescaled FIZZ `> 10` export
  artifacts before deduplication, and aggregated synonymous ratings per
  `(ProductName, CJ, newName)` via `max(value, na.rm = TRUE)`.
- **Napping MFA supplementary word block and Ward HCPC (`plot_napping()`)**:
  Projected the descriptor contingency table as a supplementary group
  (`num.group.sup = n_coord_groups + 1L`, `type = "s"`) in `FactoMineR::MFA()`
  and switched `FactoMineR::HCPC()` from `"centroid"` to `"ward"`.
- **Weighted simple network graph (`plot_descriptors_network()`)**: Collapsed
  parallel duplicate edges into edge weights (`weight`) before layout
  computation while preserving total vertex in-strength (`size`).
- **1D proton NMR chemometrics (`cluster_nmr()`)**: Excluded
  `range_exclude_area` prior to total-area normalization, merged detected peak
  positions closer than `peak_width_ppm / 2`, preserved sub-threshold areas as
  `0` for square-root + `ward.D2` clustering (`dist_method = "euclidean"`), and
  aligned sorted dendrogram leaf colors to fraction labels via `labels(dend)`.

## Bug Fixes & Hardening

- **Sensory dictionary & harmonization (`harmonize_terms()`,
  `dictionary_specific`)**: Switched `mode = "word"` to PCRE Unicode-aware
  boundary lookarounds (`(*UCP)`), escaped regex metacharacters, and filtered
  empty/`NA` patterns so accented French terms (`ACIDITÉ`, `BOISÉ`, `FRUITÉ`,
  `SALÉ`) and leading hyphens match accurately; repaired UTF-8 mojibake in
  `dictionary_specific`.
- **Package attach hook (`.onAttach()`)**: Passed `lib.loc = libname` to
  `utils::citation()` (guarded with `file.exists()`) so loading `sapid` from a
  custom library directory succeeds cleanly.
- **Spreadsheet & sensory loaders (`read_xlsx_base()`, `load_session()`,
  `prepare_chasselas()`, `prepare_profiles()`)**: Resolved worksheets via
  `workbook.xml` relationships, formatted Excel date serials from `styles.xml`,
  stripped `<rPh>` phonetic runs, handled self-closing empty rows and missing
  `r=` coordinates cleanly, excluded metadata ID columns (`CJ`, `Date`, `Code`,
  `Session`) from numeric pivots, fixed unreachable FIZZ `>10` scaling in
  `prepare_profiles()`, and separated `RAW:` vs `HARM:` deduplication keys so
  distinct unmapped descriptors (`newName = NA`) are preserved.
- **Greiner correlation & plots (`correlate_ion_taste_intensities()`,
  `plot_correlations()`, `plot_profiles()`)**: Recorded `"kendall_greiner"` as
  the correlation method once Greiner's $\sin(\frac{\pi}{2}\tau)$ transform is
  applied so downstream `plot_correlations()` calls never transform correlation
  coefficients twice; sorted fraction factors numerically across plots.
- **Napping device isolation (`plot_napping()`)**: Captured `FactoMineR` and
  `SensoMineR` base-graphics output inside an isolated PDF device with
  `on.exit()` restoration, preventing stray `Rplots*.pdf` files and leaked
  graphics devices.
- **Psychometrics & concentration validation (`fit_afc_psychometric()`,
  `plot_concentration()`, `sigmoid()`)**: Coerced character concentration
  columns before rounding and sorting, excluded `NA` responses from panel sample
  sizes (`n`), aligned percentage axis labels, and validated positive integer
  counts in `fit_afc_psychometric()` plus `smooth > 0` and `n >= 2` in
  `sigmoid()`.

# sapid 0.0.9001

- Adapt to `tima` updates
- Switched documentation from `pkgdown` to `altdoc`
- Updated minimal R version to `4.4.0` (and related Bioconductor dependencies)

# sapid 0.0.9000

- Initial version.
