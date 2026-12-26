#' Prepare Chasselas sensory panel dataset
#'
#' Load and standardize raw Chasselas sensory panel Excel worksheets across
#' sessions, mapping French taste attributes to standardized English labels
#' and writing the combined TSV dataset.
#'
#' @concept EDAM:topic_3370 Analytical chemistry
#' @concept EDAM:operation_2428 Validation
#' @concept EDAM:data_2048 Report
#' @param input_dir Path to the raw sensory sessions directory (no default path
#'   is assumed).
#' @param sessions Integer vector of session numbers to process (default `1:7`).
#' @param output Output TSV file path.
#'
#' @return Output file path (`output`).
#' @export
#' @examples
#' \dontrun{
#' prepare_chasselas(input_dir = "path/to/raw_sessions")
#' }
prepare_chasselas <- function(
  input_dir = NULL,
  sessions = seq(1, 7),
  output = "data/processed/chasselas.tsv"
) {
  df <- load_sessions_df(sessions, input_dir, "chasselas")
  if (!"CJ" %in% names(df)) {
    stop("Column 'CJ' not found in session data.", call. = FALSE)
  }

  df <- df[order(df$CJ), , drop = FALSE]
  df$CJ <- recode_jury_ids(df$CJ)

  long_df <- pivot_numeric_descriptors_long(df)

  taste_pats <- paste0(
    "^",
    c(
      "acide.*",
      "amer.*",
      "sucr\u00e9.*",
      "sal\u00e9.*",
      "gras.*",
      "\u00e9quilibre.*",
      "fraicheur.*",
      "longueur.*",
      "salivant.*"
    )
  )
  for (i in seq_along(taste_pats)) {
    long_df$name <- gsub(
      pattern = taste_pats[[i]],
      replacement = chasselas_tastes[[i]],
      x = long_df$name,
      ignore.case = TRUE
    )
  }

  out <- data.frame(
    date = long_df$Date,
    jury = long_df$CJ,
    product = long_df$ProductName,
    session = long_df$session,
    taste = long_df$name,
    value = long_df$value,
    stringsAsFactors = FALSE
  )
  out <- out[order(out$date, out$jury), , drop = FALSE]

  ensure_dir(dirname(output))
  data.table::fwrite(out, file = output, sep = "\t")
  output
}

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
#' prepare_concentration(input_xlsx = "path/to/concentration.xlsx")
#' }
prepare_concentration <- function(
  input_xlsx = NULL,
  output = "data/processed/concentration_afc.tsv"
) {
  if (!is_scalar_string(input_xlsx)) {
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
  check_required_cols(
    pipol,
    c("judge", "concentration", "intensity"),
    "prepare_concentration()"
  )
  check_required_cols(
    pipol_afc,
    c("concentration", "correct.responses", "Total.responses"),
    "prepare_concentration()"
  )
  check_required_cols(
    cleaned,
    c("judge", "concentration"),
    "prepare_concentration()"
  )

  pipol_by <- if ("judge" %in% names(pipol_afc)) {
    c("judge", "concentration")
  } else {
    "concentration"
  }
  merged_pipol <- merge(
    pipol,
    pipol_afc,
    by = pipol_by,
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
    by = c("judge", "concentration")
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

#' Prepare napping coordinates and harmonized descriptors datasets
#'
#' Load and harmonize napping coordinates and panelist descriptor tables across
#' all sensory sessions, exporting both tables as TSV files.
#'
#' @concept EDAM:topic_3370 Analytical chemistry
#' @concept EDAM:operation_2428 Validation
#' @concept EDAM:data_2048 Report
#' @param input_dir Path to the raw sensory sessions directory (no default path
#'   is assumed).
#' @param dictionary_generic_path Optional path or `data.frame` for generic
#'   dictionary (defaults to built-in [dictionary_generic]).
#' @param dictionary_napping_path Optional path or `data.frame` for napping
#'   dictionary (defaults to built-in [dictionary_napping]).
#' @param dictionary_specific_path Optional path or `data.frame` for specific
#'   dictionary (defaults to built-in [dictionary_specific]).
#' @param sessions Integer vector of session numbers (default `1:8`).
#' @param output_coordinates Output TSV path for napping coordinates.
#' @param output_descriptors Output TSV path for napping descriptors.
#'
#' @return Named list with elements `coordinates` and `descriptors`.
#' @export
#' @examples
#' \dontrun{
#' prepare_napping(input_dir = "path/to/raw_sessions")
#' }
prepare_napping <- function(
  input_dir = NULL,
  dictionary_generic_path = NULL,
  dictionary_napping_path = NULL,
  dictionary_specific_path = NULL,
  sessions = seq(1, 8),
  output_coordinates = "data/processed/napping_coordinates.tsv",
  output_descriptors = "data/processed/napping_descriptors.tsv"
) {
  dict_gen <- load_dataset_or_file(
    dictionary_generic_path,
    "dictionary_generic"
  )
  dict_nap <- load_dataset_or_file(
    dictionary_napping_path,
    "dictionary_napping"
  )
  dict_spec <- load_dataset_or_file(
    dictionary_specific_path,
    "dictionary_specific"
  )

  coords_df <- load_sessions_df(sessions, input_dir, "napping_coord")
  coords_df <- coords_df[
    order(coords_df$session, coords_df$fraction),
    ,
    drop = FALSE
  ]
  ensure_dir(dirname(output_coordinates))
  data.table::fwrite(coords_df, file = output_coordinates, sep = "\t")

  session_infos <- lapply(sessions, get_session_info)
  words_raw_list <- lapply(
    session_infos,
    load_session,
    input_dir = input_dir,
    tab = "napping_words"
  )
  words_harm_list <- lapply(
    words_raw_list,
    harmonize_terms_df,
    dictionary_generic_path = dict_gen,
    dictionary_napping_path = dict_nap,
    dictionary_specific_path = dict_spec
  )
  words_df <- as.data.frame(
    data.table::rbindlist(words_harm_list, use.names = TRUE, fill = TRUE),
    stringsAsFactors = FALSE
  )

  desc_out <- if (nrow(words_df) == 0L) {
    data.frame(
      fraction = character(0),
      session = character(0),
      jury = character(0),
      taste_original = character(0),
      taste_intermediate = character(0),
      taste_harmonized = character(0),
      stringsAsFactors = FALSE
    )
  } else {
    data.frame(
      fraction = paste0("fraction_", words_df$Produit, recycle0 = TRUE),
      session = words_df$session,
      jury = words_df$name,
      taste_original = words_df$value_2,
      taste_intermediate = words_df$taste,
      taste_harmonized = words_df$newValue,
      stringsAsFactors = FALSE
    )
  }
  desc_out <- desc_out[
    order(desc_out$session, desc_out$fraction, desc_out$jury),
    ,
    drop = FALSE
  ]
  ensure_dir(dirname(output_descriptors))
  data.table::fwrite(desc_out, file = output_descriptors, sep = "\t")

  list(
    coordinates = output_coordinates,
    descriptors = output_descriptors
  )
}

#' Prepare harmonized sensory profiles dataset
#'
#' Load flash profile worksheets across sessions, harmonize French panelist
#' taste terms using specific and generic dictionaries, correct out-of-range
#' scale export artifacts, and write the combined TSV table.
#'
#' @details
#' Out-of-range FIZZ export values (`value > 10`) are rescaled by a factor of
#' 10 *prior* to deduplicating identical rating vectors across repeated export
#' columns (`dedup_key`), and synonymous descriptors rated by the same panelist
#' on the same sample (`ProductName`, `CJ`, `newName`) are aggregated via
#' `max(value, na.rm = TRUE)` rather than arbitrary first-column selection.
#'
#' @concept EDAM:topic_3370 Analytical chemistry
#' @concept EDAM:operation_2428 Validation
#' @concept EDAM:data_2048 Report
#' @param input_dir Path to the raw sensory sessions directory (no default path
#'   is assumed).
#' @param dictionary_generic_path Optional path or `data.frame` for generic
#'   dictionary (defaults to built-in [dictionary_generic]).
#' @param dictionary_specific_path Optional path or `data.frame` for specific
#'   dictionary (defaults to built-in [dictionary_specific]).
#' @param sessions Integer vector of session numbers (default `1:7`).
#' @param output Output TSV file path.
#'
#' @return Output file path (`output`).
#' @export
#' @examples
#' \dontrun{
#' prepare_profiles(input_dir = "path/to/raw_sensory")
#' }
prepare_profiles <- function(
  input_dir = NULL,
  dictionary_generic_path = NULL,
  dictionary_specific_path = NULL,
  sessions = seq(1, 7),
  output = "data/processed/profiles.tsv"
) {
  dict_gen <- load_dataset_or_file(
    dictionary_generic_path,
    "dictionary_generic"
  )
  dict_spec <- load_dataset_or_file(
    dictionary_specific_path,
    "dictionary_specific"
  )

  df <- load_sessions_df(sessions, input_dir, "profiles")
  if (!"CJ" %in% names(df)) {
    stop("Column 'CJ' not found in session data.", call. = FALSE)
  }

  df$ProductName <- as.character(df$ProductName)
  df$name <- toupper_utf8(df$name)
  df <- df[!is.na(df$value), , drop = FALSE]
  df <- df[order(df$CJ), , drop = FALSE]
  df$CJ <- recode_jury_ids(df$CJ)
  df <- df[, c("ProductName", "session", "CJ", "name", "value"), drop = FALSE]

  df$name_2 <- harmonize_terms(dictionary = dict_spec, x = df$name)
  tokens <- strsplit(as.character(df$name_2), " ", fixed = TRUE)
  expanded <- df[rep(seq_len(nrow(df)), lengths(tokens)), , drop = FALSE]
  expanded$name_2 <- unlist(tokens, use.names = FALSE)
  expanded <- expanded[
    is.na(expanded$name_2) | nzchar(expanded$name_2),
    ,
    drop = FALSE
  ]
  expanded$name_21 <- sub("_.*$", "", expanded$name_2)
  expanded$newName <- harmonize_terms(
    dictionary = dict_gen,
    x = expanded$name_21
  )

  # FIZZ exports some 0-10 ratings multiplied by 10; values still > 10 after
  # dividing by 10 take the median of valid ratings of that product and term.
  pn_key <- paste(expanded$ProductName, expanded$name, sep = "\r")
  med_fallback <- stats::ave(
    expanded$value,
    pn_key,
    FUN = function(v) {
      valid_v <- v[v <= 10]
      if (length(valid_v) == 0L) NA_real_ else stats::median(valid_v)
    }
  )
  scaled_val <- expanded$value / 10
  replacement_val <- ifelse(
    scaled_val <= 10,
    scaled_val,
    ifelse(!is.na(med_fallback), med_fallback, scaled_val)
  )
  expanded$value <- ifelse(
    expanded$value > 10,
    replacement_val,
    expanded$value
  )

  term_key <- ifelse(
    is.na(expanded$newName),
    paste0("RAW:", expanded$name),
    paste0("HARM:", expanded$newName)
  )
  dedup_key <- paste(
    expanded$ProductName,
    expanded$CJ,
    term_key,
    sep = "\r"
  )
  expanded$value <- stats::ave(
    expanded$value,
    dedup_key,
    FUN = max
  )
  expanded <- expanded[!duplicated(dedup_key), , drop = FALSE]

  out <- if (nrow(expanded) == 0L) {
    data.frame(
      fraction = character(0),
      session = character(0),
      jury = character(0),
      taste_original = character(0),
      taste_harmonized = character(0),
      value = numeric(0),
      stringsAsFactors = FALSE
    )
  } else {
    unique(data.frame(
      fraction = paste0("fraction_", expanded$ProductName, recycle0 = TRUE),
      session = expanded$session,
      jury = expanded$CJ,
      taste_original = expanded$name,
      taste_harmonized = expanded$newName,
      value = expanded$value,
      stringsAsFactors = FALSE
    ))
  }
  out <- out[order(out$session, out$fraction, out$jury), , drop = FALSE]

  ensure_dir(dirname(output))
  data.table::fwrite(out, file = output, sep = "\t")
  output
}
