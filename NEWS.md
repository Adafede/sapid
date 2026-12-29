# sapid

## Results that change

- Excel imports use the workbook's 1900 or 1904 date system and correctly
  date the first 59 days of 1900. Rounding to milliseconds prevents times from
  losing a second to floating-point error. Invalid sheet and shared string
  references and the nonexistent date 1900-02-29 raise an error.
- Integer parameters outside R's integer range and fractional counts of
  alternatives in psychometric fits now raise an error.
- Taste intensity of a fraction is the mean rating per juror instead of the
  sum over jurors, in `correlate_ion_taste_intensities()`,
  `plot_correlations()`, `plot_profiles()` and `plot_informed_tasting()`.
  Panels had 9 to 12 jurors depending on the session, so sums stepped at
  session boundaries. With `complete_grid = TRUE` the mean is over all jurors
  who tasted the fraction, and a descriptor a juror did not name counts as a
  zero rating; otherwise the mean is over the jurors who named it.
  `plot_informed_tasting(normalize_panelists = )` now only controls RMS juror
  scaling.
- `correlate_ion_taste_intensities()`: new `correlation_method`, default
  `"kendall"` (Kendall's tau_b for every pair). `"auto"` is the previous
  behavior, a Shapiro-Wilk pretest choosing Pearson or Kendall. On the author's
  study data (not distributed), rows with per-window adjusted p < 0.05 went
  from 45048 to 42001.
- `correlate_ion_taste_intensities()` and `plot_correlations()`: the
  `min_width` detection filter counted runs over MZmine column order instead of
  adjacent fractions. On the author's study data, retained feature rows went
  from 179489 to 195821.
- `plot_correlations()`: the second figure showed, for each ion, the window
  with the highest correlation among all windows. It now shows the window
  holding the largest summed area of the ion, chosen without reference to the
  taste.
- `plot_chasselas_modulation()`: p-values are adjusted over all taste x group
  tests (`p_adjust = "BH"`); on `chasselas` none remains below 0.05.
  `p_adjust = "none"` gives unadjusted p-values.
- `plot_informed_tasting()`: in the classical tasting a juror's single
  intensity rating is shared between the descriptors that juror gave instead
  of being counted once per descriptor (`BITTER` goes from 85.7% to 91.6% on
  `concentration_afc`). The raw tasting table needs a `jury` column. New
  `raw_concentration` (default 3.10 mg/L); missing fraction masses warn.
- `plot_informed_tasting()`: ratings are no longer multiplied by the fraction
  mass, which the concentrations tasted already followed (`BITTER` goes from
  40.5% to 37.5% on `profiles`). `mass_weighted = TRUE` gives the published
  weighting. Free descriptors in `file_taste_raw` are harmonized with
  `dictionary_specific` and `dictionary_generic` across all concentrations, and
  the palette and shared legend cover descriptors present in either panel.
- `cluster_nmr()`:
  - peak positions were merged by chaining neighbors closer than
    `peak_width_ppm`, so a crowded region of any width became one integration
    window. Groups now span at most `peak_width_ppm`.
  - fraction labels came from the order of `experiments_fractions` instead of
    the spectra, so unsorted input mislabeled clusters.
  - spectral traces were sums over 0.001 ppm bins holding unequal numbers of
    points and oscillated from bin to bin; sums are rescaled to the median bin
    size.
  - `range_exclude_area` accepts several ranges and defaults to 2.45--2.55
    and 3.25--3.45 ppm. The previous 2.5--2.6 ppm cut the residual DMSO signal
    (2.51 ppm) in two and left water (3.34 ppm) in, so both drove the
    normalization and the clusters. On the study spectra the clusters change
    and are closer to the published `groups`, without being identical.
- `plot_correlations()`: `ylim_vals` defaults to `c(0, 10)`, the scale of the
  mean ratings, instead of `c(0, 100)`, and zooms without dropping points from
  the regression lines.
- `plot_chasselas_modulation()`: Pratt p-values are exact below 50 pairs. The
  normal approximation could be smaller than any attainable p-value when many
  differences are zero. On `chasselas` the smallest adjusted p-value goes from
  0.13 to 0.10.
- `plot_descriptors_network()`: a term identical to its harmonized descriptor
  was counted twice in the node size (`VEGETAL` 24 instead of 12, `BITTER` 383
  instead of 352).
- `correlate_ion_taste_intensities()` and `plot_correlations()`: with
  `complete_grid = TRUE`, a tasted fraction without any consistent descriptor
  is kept at the baseline instead of being dropped.
- `plot_concentration()`: taste totals are computed from the raw ratings.
  A single concentration is an error, a threshold outside the tested range
  warns, and no confidence band is drawn when the Hessian is singular.

## Fixes

- `harmonize_terms()` and `prepare_profiles()`: lowercase accented descriptors
  (e.g. `"boisé"`) were not harmonized in a C locale; UTF-8 text not marked as
  UTF-8 is accepted.
- `prepare_profiles()`: leading stripped modifiers (e.g. `"FINAL ACIDE"`) no
  longer produce empty `taste_harmonized` rows.
- `plot_matrices()`: both panels share the same fill color limits matching the
  combined legend.
- `plot_chromatograms()`: each chromatogram file is plotted as its own line
  instead of merging files without `_M_<n>` labels into one trace.
- `plot_napping()`: interactive calls with `output = NULL` and no open graphics
  device no longer open a stray device or write `Rplots.pdf`.
- `cluster_nmr()`: peak detection no longer fails when `speaq` cannot be
  loaded (`speaq` 2.7.0 imports functions that `rvest` 1.1.0 removed); the
  same algorithm then runs inside `sapid`.
- `pkendall_lut()`: numerical underflow in the upper tail.
- `plot_correlations()`: no Cartesian join with annotations; resolved isomers
  are kept apart in the second figure; ties between candidates are broken by
  `id_ion`; missing `p_adjusted` or `correlation` are dropped.
- `plot_napping()`: new `seed = 1L`, with `.Random.seed` and `par()` restored
  on exit; an odd number of coordinate columns is an error.
- `plot_concentration()`, `plot_informed_tasting()` and the second figure of
  `plot_correlations()`: axis, title and legend text no longer runs over the
  figure edge or over other labels.
- `plot_concentration()`: 3-AFC counts that differ between the rows of a
  concentration are an error; the first row was used. Panel rating counts and
  descriptor summaries group by numeric concentration across formatted strings
  (e.g. `"3.1"` and `"3.10"`), factor columns, and floating-point serial
  dilutions without losing precision, and facet labels gain decimals when
  distinct concentrations fall below `0.005` mg/L.
- `.xlsx` import: an error cell (e.g. `#N/A`) is missing instead of turning its
  column into text, which removed that descriptor from the profiles.
- MZmine area columns without `_M_<n>` in the file name, and sessions outside
  1 to 8 in `get_session_info()`, are errors.
- Unexpected warnings and errors are no longer silenced inside the package.

## Documentation

- `fdr_scope = "window"` (default) is a per-window screen, not control of the
  false discovery rate over the analysis: on the author's study data (not
  distributed) no test passes 0.05 under `"taste"` or `"global"`. Retained
  rows are called "screened" instead of "significant".
- `plot_correlations()`: with `greiner_kendall = TRUE`, `min_corr = 0.95`
  applies to sin(pi / 2 \* tau), i.e. to Kendall's tau > 0.798.
- `plot_concentration()`: the intensity panel prints how many jurors have a
  rating at each concentration; `concentration_afc` has rows only for jurors
  whose 3-AFC answer was correct.
- `?profiles`: fractions were tasted at concentrations proportional to their
  mass, diluted 50 times in `session_03` and concentrated 2 times in
  `session_07`. Ratings are not corrected for the dilution.
- The Chasselas wine was tasted before and after the fractions, which were not
  added to it.
- The Zenodo record of the package holds the processed tables. The raw NMR
  spectra are at <https://zenodo.org/records/14414272>. AFC means
  alternative forced choice. The NMR distance is Euclidean on square-root
  areas, not Hellinger.
- `inst/scripts/reproduce_publication.R` reruns the NMR clustering, ion-taste
  correlation and Chasselas modulation with the article's settings (Canberra
  distance, Shapiro-Wilk pretest, unadjusted sign test).
- `plot_profiles()`: the `*_extract` arguments are deprecated and warn.

# sapid 0.0.0.9002

## Methods

- `plot_concentration()`: the 3-AFC curve is a guessing-corrected binomial
  log-logistic fit (chance level 1/3, penalized maximum likelihood) with a 95%
  delta-method band, replacing a two-point sigmoid and a hardcoded 0.12 mg/L
  threshold. The threshold at P = 2/3 is 0.566 mg/L on `concentration_afc`.
  The intensity panel shows individual ratings.
- `plot_chasselas_modulation()`: Pratt's signed-rank test
  (`test_method = "pratt"`), which keeps zero differences in the ranking,
  replaces the sign test as default.
- `correlate_ion_taste_intensities()` and `plot_correlations()`:
  - `greiner_kendall` converts Kendall's tau to sin(pi / 2 \* tau);
  - annotations sharing a 2D InChIKey are merged within `rt_window` minutes
    instead of over the whole run, keeping resolved isomers;
  - candidates are ranked by a score combining correlation, window width and
    annotation confidence;
  - `complete_grid` fills the fraction x taste grid, and `fdr_scope` sets the
    family of the BH adjustment.
- `load_consistent_profiles()`: consistency is judged on harmonized
  descriptors (recovering `METALLIC` and `CARTON`); `normalize_panelists`
  applies RMS juror scaling.
- `harmonize_terms()`: longer patterns are replaced first and translated text
  is protected from further matches. `prepare_profiles()` rescales FIZZ
  exports above 10 and keeps the maximum of synonymous ratings.
- `plot_napping()`: descriptor counts enter the MFA as a supplementary group,
  and clustering uses Ward instead of centroid linkage.
- `plot_descriptors_network()`: parallel edges are collapsed into weights.
- `cluster_nmr()`: the solvent region is excluded before normalization,
  nearby peak positions are merged, and fractions are clustered on square-root
  areas with Euclidean distance and `ward.D2`.

## Fixes

- `harmonize_terms(mode = "word")`: Unicode-aware word boundaries and escaped
  regular-expression characters, so accented terms (`ACIDITÉ`, `BOISÉ`) and
  leading hyphens match; mojibake in `dictionary_specific` repaired.
- `sapid` attaches from a custom library directory.
- `.xlsx` import: worksheets resolved through workbook relationships, date
  serials formatted, phonetic runs dropped, empty rows handled, identifier
  columns excluded from numeric pivots.
- A correlation is never Greiner-transformed twice (method
  `"kendall_greiner"`); fractions sort numerically in all plots.
- `plot_napping()` no longer leaves `Rplots*.pdf` files or open devices.
- `plot_concentration()` and `sigmoid()` validate their inputs.

# sapid 0.0.9001

- Adapt to `tima` updates
- Switched documentation from `pkgdown` to `altdoc`
- Updated minimal R version to `4.4.0` (and related Bioconductor dependencies)

# sapid 0.0.9000

- Initial version.
