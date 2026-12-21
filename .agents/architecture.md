# Architecture and Invariants

## Module Layout

  | Domain                       | Files in `R/`                                                                                                                                                                                                     | Notes                                                                                                                                                           |
  | ---                          | ---                                                                                                                                                                                                               | ---                                                                                                                                                             |
  | Package & docs               | `sapid-package.R`, `data.R`, `colors.R`, `globals.R`                                                                                                                                                              | Attach hook, roxygen dataset docs, palettes/scales/themes, 34 NSE globals                                                                                       |
  | Internal utilities           | `utils_cascade.R`, `utils_data.R`, `utils_intensities.R`, `utils_stats.R`, `utils_xlsx.R`                                                                                                                         | `cascade` wrappers, coercion/pivoting, ion/taste prep, Pratt/AFC math, base `.xlsx` XML parser                                                                  |
  | Dictionaries & session I/O   | `harmonize.R`, `sessions.R`                                                                                                                                                                                       | Word-boundary harmonization, FIZZ/napping metadata lookup, session loader                                                                                       |
  | Sensory prep & filtering     | `prepare_sensory.R`, `load_consistent_profiles.R`                                                                                                                                                                 | Raw `.xlsx` -> clean TSV tables; jury consistency filtering                                                                                                     |
  | Sensory & psychometric plots | `plot_profiles.R`, `plot_napping.R`, `plot_chasselas.R`, `plot_concentration.R`, `plot_descriptors_network.R`, `plot_informed_tasting.R`, `plot_matrices.R`, `geom_sigmoid.R`                                     | Pure `prepare_*_plot_data()` helpers separated from `ggplot2`/`ggsave()` rendering, FactoMineR/SensoMineR napping plots, 3-AFC log-logistic psychometric curves |
  | LC-MS / CAD / NMR            | `prepare_chemical_profiles.R`, `correlate_ion_taste_intensities.R`, `correlate_helpers.R`, `plot_correlations.R`, `plot_correlations_helpers.R`, `cluster_nmr.R`, `cluster_nmr_helpers.R`, `plot_chromatograms.R` | MZmine/CAD/TIMA prep, ion-taste correlation windows, Bruker NMR clustering                                                                                      |

## Internal Helpers (`R/globals.R`, `R/utils_*.R`, `R/*_helpers.R`)

- `utils::globalVariables()` (`R/globals.R`): 34 NSE symbols. Keep `"median"`,
  `"stars"`, and `"time"` registered alongside data-table/ggplot column names so
  clean-session `R CMD check` emits no binding notes.
- `.cascade_*` wrappers (`9` functions + `load_confident_candidates()` in
  `R/utils_cascade.R`): resolved lazily via
  `utils::getFromNamespace(..., "cascade")` and verified by
  `test_cascade_contract.R`. Directory creation uses local `ensure_dir()` in
  `R/utils_data.R`, and chromatogram file naming uses base `basename()`.
- Base `.xlsx` reader (`R/utils_xlsx.R`): `read_xlsx_base()`,
  `resolve_xlsx_sheet_file()`, `parse_xlsx_date_styles()`,
  `format_excel_serial_date()`, `read_xlsx_shared_strings()`,
  `parse_xlsx_row_cells()`, `extract_xml_attr()`, `unescape_xml()`.
- Statistical, data, & intensity helpers (`R/utils_stats.R`, `R/utils_data.R`,
  `R/utils_intensities.R`): `fit_afc_psychometric()`, `sign_test_pvalue()`,
  `pratt_wilcox_pvalue()`, `is_numeric_string()`, `order_numeric_labels()`,
  `extract_fraction_number()`, `fct_rev_base()`, `fct_reorder_base()`,
  `load_dataset_or_file()`, `ensure_dir()`, `check_required_cols()`,
  `check_file_indices()`, `prepare_ion_intensities_df()`,
  `prepare_taste_intensities_df()`.
- Pipeline helpers (`R/correlate_helpers.R`, `R/plot_correlations_helpers.R`,
  `R/cluster_nmr_helpers.R`, `R/plot_napping.R`): exact-symmetry
  `pkendall_lut()`, integer small-window Kendall `dx_mat`, window-outer
  correlation caching with `(id_ion, id_taste, fractions)` deduplication before
  BH adjustment, `validate_plot_correlations_args()`,
  `prepare_correlations_plot_data()`, greedy RT-cluster `assign_rt_clusters()`
  preserving `rt_bin` isomers, `prepare_napping_data()` validation before PDF
  device creation, `plot_napping(seed = 1L)` RNG restoration, NMR peak merging
  and matrix clustering (`detect_spec_peaks()`, `with_speaq_fallback()` serial
  fallback for `speaq`).

## Data & Behavior Invariants (Do Not Break)

1. **Unicode word harmonization (`R/harmonize.R`)**:
   - Dictionaries use UTF-8 (`dictionary_generic` / `dictionary_specific`:
     columns `original`, `translated`, `translated_simple`;
     `dictionary_napping`: `original`, `translated`).
   - `mode = "word"` must sort patterns by decreasing `nchar`, filter empty/`NA`
     originals, escape PCRE metacharacters, and match with `(*UCP)` delimiter
     lookarounds `(?<=^|[^\\p{L}\\p{N}_])...(?=$|[^\\p{L}\\p{N}_])` plus
     `\x01...\x02` wrappers encoding placeholder indices with base-4 sentinel
     tokens `\x03`–`\x06`. Plain `\b` breaks accented French terms (`ACIDITÉ`,
     `BOISÉ`, `FRUITÉ`, `SALÉ`) and leading hyphens.
2. **Custom library package attach (`R/sapid-package.R`)**:
   - `.onAttach()` must pass `lib.loc = libname` to
     `utils::citation(pkgname, lib.loc = libname)` guarded by explicit
     `libname`/`pkgname` and `file.exists(desc_path)` checks (no `tryCatch()`).
     Without `lib.loc`, loading from `mktemp -d` or custom libraries fails.
3. **Spreadsheet parsing & ID protection (`R/utils_xlsx.R`, `R/utils_data.R`,
   `R/load_session.R`, `R/prepare_chasselas.R`)**:
   - `read_xlsx_base()` resolves sheets through `xl/_rels/workbook.xml.rels`,
     formats date cells via `styles.xml`, strips `<rPh>` phonetic runs, and
     tracks column letters even on sparse cells or empty `<row/>` nodes.
   - `load_session()` and `prepare_chasselas()` must exclude metadata columns
     (`CJ`, `Date`, `Code`, `Session`) from numeric descriptor pivots.
4. **FIZZ scaling & deduplication (`R/prepare_profiles.R`)**:
   - Out-of-range FIZZ values (`value > 10`) are rescaled (`value / 10` or
     median of valid `<= 10` scores) before deduplication.
   - `dedup_key` uses `RAW:<name>` when `newName` is `NA` and `HARM:<newName>`
     otherwise so distinct unmapped descriptors never collapse together.
5. **Greiner correlation idempotence (`R/correlate_ion_taste_intensities.R`,
   `R/plot_correlations.R`)**:
   - When `greiner_kendall = TRUE` transforms Kendall's $\tau$ via
     $\sin(\frac{\pi}{2}\tau)$, `correlate_ion_taste_intensities()` records
     `"kendall_greiner"` in the `method` column. `plot_correlations()` must
     inspect `method` and skip transforming rows already tagged
     `"kendall_greiner"`.
6. **Napping row alignment & graphics device isolation (`R/plot_napping.R`)**:
   - Validate matching row counts and row-name sets and reorder descriptor rows
     to match `rownames(df_coord)` before `cbind()` (`FactoMineR`/`SensoMineR`).
   - Always open an explicit output or temporary PDF device and override
     `options(device = function(...) invisible(NULL))` inside `on.exit()`
     cleanup when non-interactive (or saving to `output`).
     `FactoMineR`/`SensoMineR` otherwise call `dev.new()` and leak
     `Rplots*.pdf`.
7. **Numeric fraction ordering (`R/utils_data.R:order_numeric_labels`,
   `R/plot_profiles.R`, `R/plot_correlations_helpers.R`)**:
   - Order `"fraction_2"` before `"fraction_10"` numerically via
     `order_numeric_labels()`, not lexicographically.
8. **Backward-compatible unused parameters**:
   - `plot_profiles()` keeps unused `*_extract` parameters to avoid breaking
     callers, emits a warning when supplied, and documents them as ignored; do
     not remove them without a deprecation cycle. Internal helpers carry no such
     parameters.
