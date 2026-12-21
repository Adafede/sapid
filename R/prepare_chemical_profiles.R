#' Prepare chemical profiles from LC-MS/CAD data
#'
#' Run `cascade::process_compare_peaks()` across raw extract and fraction
#' `.mzML` files to generate CAD-informed and non-informed feature peak tables.
#'
#' @concept EDAM:topic_3172 Metabolomics
#' @concept EDAM:operation_3215 Peak detection
#' @concept EDAM:data_2536 Mass spectrometry data
#' @param mzmls_dir Directory containing `.mzML` files.
#' @param peaks_dir_extract Output directory for extract peak tables.
#' @param peaks_dir_fractions Output directory for fraction peak tables.
#' @param features_path_extract Path to extract mzmine feature CSV.
#' @param features_path_fractions Path to fractions mzmine feature CSV.
#' @param min_intensity Minimum MS intensity threshold (default `1e5`).
#' @param start_extract Integer start index for extract files (default `5L`).
#' @param end_extract Integer end index for extract files (default `7L`).
#' @param start_fractions Integer start index for fraction files
#'   (default `12L`).
#' @param end_fractions Integer end index for fraction files (default `65L`).
#'
#' @return Invisibly returns `NULL`.
#' @export
#' @examples
#' \dontrun{
#' prepare_chemical_profiles()
#' }
prepare_chemical_profiles <- function(
  mzmls_dir = "./data/20210619",
  peaks_dir_extract = "./data/interim/peaks/extract",
  peaks_dir_fractions = "./data/interim/peaks/fractions",
  features_path_extract = "./data/extract_mzmine/extract.csv",
  features_path_fractions = "./data/fractions_mzmine/fractions.csv",
  min_intensity = 1e5,
  start_extract = 5L,
  end_extract = 7L,
  start_fractions = 12L,
  end_fractions = 65L
) {
  if (!is_scalar_finite(min_intensity) || min_intensity < 0) {
    stop(
      "'min_intensity' must be a single non-negative finite number.",
      call. = FALSE
    )
  }
  mzmls <- sort(
    list.files(mzmls_dir, pattern = "\\.mzML$", full.names = TRUE),
    method = "radix"
  )
  if (length(mzmls) == 0L) {
    stop("No .mzML files found in mzmls_dir: ", mzmls_dir, call. = FALSE)
  }
  n_mzmls <- length(mzmls)
  start_extract <- check_file_indices(
    start_extract,
    n_mzmls,
    "start_extract",
    scalar = TRUE
  )
  end_extract <- check_file_indices(
    end_extract,
    n_mzmls,
    "end_extract",
    scalar = TRUE
  )
  start_fractions <- check_file_indices(
    start_fractions,
    n_mzmls,
    "start_fractions",
    scalar = TRUE
  )
  end_fractions <- check_file_indices(
    end_fractions,
    n_mzmls,
    "end_fractions",
    scalar = TRUE
  )
  if (start_extract > end_extract) {
    stop("'start_extract' must be <= 'end_extract'.", call. = FALSE)
  }
  if (start_fractions > end_fractions) {
    stop("'start_fractions' must be <= 'end_fractions'.", call. = FALSE)
  }

  run_peak_range <- function(start_idx, end_idx, export_dir, features_path) {
    for (idx in seq.int(start_idx, end_idx)) {
      cascade::process_compare_peaks(
        export_dir = export_dir,
        file = mzmls[idx],
        features = features_path,
        min_intensity = min_intensity
      )
    }
  }

  run_peak_range(
    start_extract,
    end_extract,
    peaks_dir_extract,
    features_path_extract
  )
  run_peak_range(
    start_fractions,
    end_fractions,
    peaks_dir_fractions,
    features_path_fractions
  )

  invisible(NULL)
}
