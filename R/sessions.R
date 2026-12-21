#' Get sensory session metadata
#'
#' Retrieve cluster assignment, collection date, and reference product name
#' for a given sensory panel session number.
#'
#' @concept EDAM:topic_3370 Analytical chemistry
#' @concept EDAM:data_2048 Report
#' @param session Integer or character session identifier (`1` to `8`).
#'
#' @return Named list with elements `cluster`, `date`, and `product_name`.
#' @export
#' @examples
#' get_session_info(1)
get_session_info <- function(session) {
  key <- as.character(session)
  if (length(key) != 1L || !key %in% as.character(1:8)) {
    stop(
      "Unknown session '",
      paste(key, collapse = ", "),
      "'; expected 1 to 8.",
      call. = FALSE
    )
  }
  cluster <- switch(
    key,
    "1" = 6,
    "2" = 2,
    "3" = 5,
    "4" = 7,
    "5" = 3,
    "6" = 4,
    "7" = 1,
    "8" = "All"
  )

  date <- switch(
    key,
    "1" = 20210412,
    "2" = 20210419,
    "3" = 20210426,
    "4" = 20210510,
    "5" = 20210517,
    "6" = 20210531,
    "7" = 20210607,
    "8" = 20210614
  )

  product_name <- switch(
    as.character(date),
    "20210412" = "CHASAVANT",
    "20210419" = "Chas avant",
    "20210426" = "CHASAVANT",
    "20210510" = "CHASAVANT",
    "20210517" = "CHASAVANT",
    "20210531" = "CHASAVANT",
    "20210607" = "CHASAVANT"
  )

  list(
    cluster = cluster,
    date = date,
    product_name = product_name
  )
}

#' Load sensory panel session data
#'
#' Load and normalize a specific worksheet from a single sensory panel session
#' Excel workbook.
#'
#' @concept EDAM:topic_3370 Analytical chemistry
#' @concept EDAM:data_2048 Report
#' @param input_dir Path to the base sensory raw-data directory.
#' @param session_info Named list of session metadata (`date`, `cluster`,
#'   `product_name`) as returned by [get_session_info()].
#' @param tab Character worksheet identifier: `"chasselas"`, `"napping_coord"`,
#'   `"napping_words"`, or `"profiles"`.
#'
#' @return A `data.frame` containing the loaded and standardized session data.
#' @export
#' @examples
#' info <- get_session_info(1)
load_session <- function(input_dir, session_info, tab) {
  tab <- match.arg(
    tab,
    c("chasselas", "napping_coord", "napping_words", "profiles")
  )
  has_scalar_field <- function(x) {
    !is.null(x) &&
      length(x) == 1L &&
      !is.na(x) &&
      nzchar(as.character(x))
  }
  if (
    !is.list(session_info) ||
      !has_scalar_field(session_info$date) ||
      !has_scalar_field(session_info$cluster)
  ) {
    stop(
      "session_info must be a list with non-empty 'date' and 'cluster' fields.",
      call. = FALSE
    )
  }
  if (tab == "chasselas" && !has_scalar_field(session_info$product_name)) {
    stop(
      "session_info$product_name must be non-empty when tab = 'chasselas'.",
      call. = FALSE
    )
  }

  sheet <- switch(
    tab,
    "chasselas" = 1L,
    "napping_coord" = 2L,
    "napping_words" = 3L,
    "profiles" = 4L
  )

  xlsx_files <- list.files(
    path = file.path(
      input_dir,
      paste0(session_info$date, "_cluster", session_info$cluster),
      "03_files"
    ),
    pattern = "\\.xlsx$",
    full.names = TRUE
  )
  xlsx_files <- xlsx_files[!grepl("^~\\$", basename(xlsx_files))]
  if (length(xlsx_files) == 0L) {
    stop("No .xlsx file found in session directory.", call. = FALSE)
  }

  df <- read_xlsx_base(xlsx_files[[1L]], sheet = sheet)

  j_cols <- grep("^J", names(df))
  if (length(j_cols) > 0L) {
    names(df)[j_cols] <- gsub(
      "^J(\\d)([A-Z])",
      "J0\\1\\2",
      names(df)[j_cols],
      perl = TRUE
    )
  }

  session_val <- if (is.numeric(session_info$cluster)) {
    sprintf("session_%02d", as.integer(session_info$cluster))
  } else {
    paste0("session_", session_info$cluster)
  }
  df$session <- rep(session_val, nrow(df))

  other_cols <- setdiff(names(df), "session")
  col_order <- if (length(other_cols) >= 1L) {
    append(other_cols, "session", after = 1L)
  } else {
    "session"
  }
  df <- df[, col_order, drop = FALSE]

  if (tab == "napping_coord") {
    names(df)[names(df) == "Produit"] <- "fraction"
  } else if (tab == "chasselas") {
    df$ProductName <- ifelse(
      df$ProductName == session_info$product_name,
      "product_1before",
      "product_2after"
    )
  } else if (tab == "profiles") {
    df$ProductName <- as.character(df$ProductName)
    is_logi <- vapply(df, is.logical, logical(1L))
    df <- df[, !is_logi, drop = FALSE]
    df <- pivot_numeric_descriptors_long(df)
  }

  df
}
