#' Prepare 3-AFC concentration dataset
#'
#' Extract and join intensity ratings, AFC correct/total counts, and qualitative
#' taste attributes from the raw concentration determination Excel workbook.
#'
#' @concept EDAM:topic_3370 Analytical chemistry
#' @concept EDAM:operation_2428 Validation
#' @concept EDAM:data_2048 Report
#' @param input_xlsx Path to the raw concentration `.xlsx` file (no default
#'   path is assumed).
#' @param output Output TSV file path.
#'
#' @return Output file path (`output`).
#' @export
#' @examples
#' \dontrun{
#' prepare_concentration()
#' }
prepare_concentration <- function(
  input_xlsx = NULL,
  output = "data/processed/concentration_afc.tsv"
) {
  if (
    !is.character(input_xlsx) ||
      length(input_xlsx) != 1L ||
      is.na(input_xlsx) ||
      !nzchar(input_xlsx)
  ) {
    stop(
      "'input_xlsx' must be a single non-empty file path.",
      call. = FALSE
    )
  }
  fmt_conc <- function(df) {
    if (!"concentration" %in% names(df)) {
      stop("Column 'concentration' not found in worksheet.", call. = FALSE)
    }
    conc_num <- as.numeric(df$concentration)
    df$concentration <- ifelse(
      is.na(conc_num),
      NA_character_,
      sprintf("%.2f", conc_num)
    )
    df
  }

  pipol <- fmt_conc(read_xlsx_base(input_xlsx, sheet = 4L))
  pipol_afc <- fmt_conc(read_xlsx_base(input_xlsx, sheet = 3L))
  cleaned <- fmt_conc(read_xlsx_base(input_xlsx, sheet = 5L))

  merged_pipol <- merge(
    pipol,
    pipol_afc,
    by = intersect(names(pipol), names(pipol_afc)),
    all.x = TRUE
  )
  joined <- unique(
    merged_pipol[,
      c(
        "judge",
        "concentration",
        "intensity",
        "correct.responses",
        "Total.responses"
      ),
      drop = FALSE
    ]
  )

  attr_cols <- grepv("attribut", names(cleaned), fixed = TRUE)
  id_cols <- setdiff(names(cleaned), attr_cols)
  cleaned_long <- pivot_cols_long(
    cleaned,
    id_cols,
    attr_cols,
    value_fn = function(v) gsub("_.*$", "", as.character(v)),
    include_name = FALSE
  )

  full_df <- merge(
    cleaned_long,
    joined,
    by = intersect(names(cleaned_long), names(joined))
  )

  out <- data.frame(
    concentration = full_df$concentration,
    jury = full_df$judge,
    taste = full_df$value,
    value = full_df$intensity,
    afc_correct = full_df$correct.responses,
    afc_total = full_df$Total.responses,
    stringsAsFactors = FALSE
  )
  out <- out[order(out$jury), , drop = FALSE]
  out$jury <- recode_jury_ids(out$jury)

  ensure_dir(dirname(output))
  data.table::fwrite(out, file = output, sep = "\t")
  output
}
