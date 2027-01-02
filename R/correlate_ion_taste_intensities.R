#' Correlate LC-MS ion intensities with sensory taste intensities
#'
#' Compute rolling-window correlations between LC-MS feature peak areas and
#' panel-consistent sensory taste ratings across contiguous chromatographic
#' fractions, with Benjamini-Hochberg FDR adjustment. The taste intensity of a
#' fraction is the mean rating per juror, so that it does not depend on the
#' size of the panel that tasted the fraction.
#'
#' @details
#' Ion areas and ratings are compared as given. If fractions were tasted at
#' other relative concentrations than those injected, as in the bundled
#' [profiles], part of a correlation reflects the concentrations tasted, most
#' visibly in windows spanning fractions 31/32, 39/40 or 63/64.
#'
#' @concept EDAM:topic_3172 Metabolomics
#' @concept EDAM:topic_2269 Statistics and probability
#' @concept EDAM:operation_3465 Correlation
#' @concept EDAM:data_2536 Mass spectrometry data
#' @param input_ions Path or `data.frame` of mzmine feature areas across
#'   fractions.
#' @param input_tastes Optional path or `data.frame` of sensory profiles
#'   (defaults to built-in [profiles]).
#' @param output Path to write the resulting TSV correlation table.
#' @param min_jury Minimum number of distinct jurors required for a taste term
#'   (default `2L`).
#' @param min_area_ion Minimum feature peak area threshold (default `1L`).
#' @param imputation_factor Zero or missing taste ratings are replaced by
#'   `imputation_factor` times the smallest positive rating before averaging
#'   over jurors (default `0.5`). Ion areas are not imputed.
#' @param widths Integer vector of rolling fraction window widths
#'   (default `5:9`).
#' @param complete_grid Logical; if `TRUE` (default), every juror who tasted a
#'   fraction contributes to every descriptor of that fraction: a descriptor
#'   the juror did not name counts as a zero rating and is imputed like one
#'   (`imputation_factor` times the smallest positive rating), and the taste
#'   intensity of a fraction is the mean over all jurors who tasted it. If
#'   `FALSE`, it is the mean over the jurors who named the descriptor.
#' @param normalize_panelists Logical; if `TRUE`, apply RMS scale normalization
#'   per juror before averaging (default `FALSE`).
#' @param greiner_kendall Logical; if `TRUE`, map Kendall's \eqn{\tau} to
#'   Pearson-equivalent scale via \eqn{r = \sin(\frac{\pi}{2}\tau)} and mark
#'   those rows with `method = "kendall_greiner"` so downstream functions do not
#'   apply the transformation twice (default `FALSE`).
#' @param correlation_method `"kendall"` (default) uses Kendall's
#'   \eqn{\tau_b} for every pair. `"auto"` uses Pearson when both the ion and
#'   the taste vector of a window pass a Shapiro-Wilk test (\eqn{p > 0.05})
#'   and Kendall otherwise; choosing the test from a normality pretest on the
#'   same data does not keep the nominal type I error rate.
#' @param fdr_scope Family over which Benjamini-Hochberg adjustment is applied:
#'   `"window"` (default; the ions of one taste in one fraction window),
#'   `"taste"` (all windows and widths of one taste) or `"global"` (all tests).
#'   With the default, `p_adjusted` does not control the false discovery rate
#'   across windows, widths or tastes; treat it as a screening score. With 5
#'   to 9 fractions per window the smallest attainable exact Kendall p-value is
#'   2/120 to 2/9!, which on the study data leaves no test below 0.05 under
#'   `"taste"` or `"global"`.
#'
#' @return Path to the written `output` TSV file.
#' @export
#' @examples
#' \dontrun{
#' correlate_ion_taste_intensities()
#' }
correlate_ion_taste_intensities <- function(
  input_ions = "./data/fractions_mzmine/fractions.csv",
  input_tastes = NULL,
  output = "./data/correlations.tsv",
  min_jury = 2L,
  min_area_ion = 1L,
  imputation_factor = 0.5,
  widths = 5:9,
  complete_grid = TRUE,
  normalize_panelists = FALSE,
  greiner_kendall = FALSE,
  correlation_method = c("kendall", "auto"),
  fdr_scope = c("window", "taste", "global")
) {
  correlation_method <- match.arg(correlation_method)
  fdr_scope <- match.arg(fdr_scope)
  validate_correlate_args(widths, min_jury, imputation_factor, min_area_ion)
  min_width <- min(widths)

  df_ion_intensities <- prepare_ion_intensities_df(
    input_ions = input_ions,
    min_width = min_width,
    min_area_ion = min_area_ion
  )
  df_taste_intensities <- prepare_taste_intensities_df(
    input_tastes = input_tastes,
    min_jury = min_jury,
    imputation_factor = imputation_factor,
    complete_grid = complete_grid,
    normalize_panelists = normalize_panelists
  )

  fractions <- unique(df_ion_intensities$fraction)
  tastes <- unique(df_taste_intensities$id_taste)
  u_ions <- sort(unique(df_ion_intensities$id_ion))
  ion_mat <- build_ion_matrix(df_ion_intensities, fractions, u_ions)
  row_has_any_ion <- rowSums(is.finite(ion_mat)) > 0L

  fractions_lists <- unique(build_fraction_windows(fractions, widths))
  get_kendall_lut <- make_kendall_lut_cache()
  taste_subs <- lapply(tastes, function(t_nm) {
    df_taste_intensities[
      df_taste_intensities$id_taste == t_nm,
      c("fraction", "intensity_taste"),
      drop = FALSE
    ]
  })
  names(taste_subs) <- tastes

  # Iterate over windows outside tastes so only one window's matrices remain
  # cached in memory at a time. Track effective fraction rows per taste to skip
  # redundant evaluations when missing ratings collapse distinct windows.
  seen_taste_rows <- new.env(parent = emptyenv())
  for (t_nm in tastes) {
    assign(t_nm, character(0), envir = seen_taste_rows)
  }
  all_corrs <- unlist(
    lapply(fractions_lists, function(fl) {
      win_cache <- new.env(parent = emptyenv())
      res_w <- lapply(tastes, function(t_nm) {
        ts <- taste_subs[[t_nm]]
        in_win <- ts$fraction %in% fl
        f_rows <- match(ts$fraction[in_win], fractions)
        valid_f <- !is.na(f_rows) &
          is.finite(ts$intensity_taste[in_win]) &
          row_has_any_ion[f_rows]
        if (any(valid_f)) {
          f_key <- window_rows_key(f_rows[valid_f])
          t_seen <- get(t_nm, envir = seen_taste_rows, inherits = FALSE)
          if (f_key %in% t_seen) {
            return(NULL)
          }
          assign(t_nm, c(t_seen, f_key), envir = seen_taste_rows)
        }
        correlate_window_for_taste(
          fractions_list = fl,
          taste = t_nm,
          taste_fracs = ts$fraction,
          taste_vals = ts$intensity_taste,
          fractions = fractions,
          ion_mat = ion_mat,
          row_has_any_ion = row_has_any_ion,
          u_ions = u_ions,
          correlation_method = correlation_method,
          greiner_kendall = greiner_kendall,
          fdr_scope = fdr_scope,
          win_cache = win_cache,
          get_kendall_lut = get_kendall_lut
        )
      })
      Filter(Negate(is.null), res_w)
    }),
    recursive = FALSE
  )

  if (length(all_corrs) == 0L) {
    correlations <- empty_correlations_df()
  } else {
    corr_dt <- unique(
      data.table::rbindlist(all_corrs),
      by = c("id_ion", "id_taste", "fractions")
    )
    if (fdr_scope == "taste") {
      corr_dt$p_adjusted <- stats::ave(
        corr_dt$p_value,
        corr_dt$id_taste,
        FUN = function(p) stats::p.adjust(p, method = "BH")
      )
    } else if (fdr_scope == "global") {
      corr_dt$p_adjusted <- stats::p.adjust(corr_dt$p_value, method = "BH")
    }
    correlations <- corr_dt[!is.na(corr_dt$p_adjusted)]
  }

  ensure_dir(dirname(output))
  data.table::fwrite(correlations, file = output, sep = "\t")
  output
}
