chasselas_tastes <- c(
  "sourness",
  "bitterness",
  "sweetness",
  "saltiness",
  "fatness, volume",
  "balance",
  "freshness",
  "persistency",
  "mouthwatering"
)

# Tasting session -> fractions it covered (session_<k> = fraction cluster k).
session_fraction_labels <- c(
  session_01 = "Fractions 17-21",
  session_02 = "Fractions 22-31",
  session_03 = "Fractions 32-39",
  session_04 = "Fractions 40-45",
  session_05 = "Fractions 46-54",
  session_06 = "Fractions 55-63",
  session_07 = "Fractions 64-71"
)

id_protected_cols <- c(
  "ProductName",
  "Produit",
  "session",
  "CJ",
  "Date",
  "Judge",
  "judge",
  "jury",
  "date",
  "product"
)

is_numeric_string <- function(x) {
  chr <- trimws(mark_utf8(x))
  !is.na(chr) &
    grepl(
      "^[+-]?(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)(?:[eE][+-]?[0-9]+)?$",
      chr,
      perl = TRUE
    )
}

as_num <- function(x) {
  as.numeric(if (is.factor(x)) as.character(x) else x)
}

# Strings read as bytes in a non-UTF-8 locale carry encoding "unknown"; PCRE
# with (*UCP) then rejects them. Valid UTF-8 bytes are declared as such.
mark_utf8 <- function(x) {
  x <- as.character(x)
  unk <- !is.na(x) & Encoding(x) == "unknown" & validUTF8(x)
  Encoding(x[unk]) <- "UTF-8"
  x
}

# toupper() only folds ASCII letters in a C locale; the accented Latin
# letters of the French descriptors are mapped explicitly.
toupper_utf8 <- function(x) {
  chartr(
    intToUtf8(c(0xE0:0xF6, 0xF8:0xFE, 0xFF, 0x153)),
    intToUtf8(c(0xC0:0xD6, 0xD8:0xDE, 0x178, 0x152)),
    toupper(mark_utf8(x))
  )
}

fct_rev_base <- function(f) {
  f <- as.factor(f)
  factor(f, levels = rev(levels(f)))
}

fct_reorder_base <- function(f, x, fun = stats::median, desc = FALSE) {
  f <- as.factor(f)
  scores <- tapply(x, f, FUN = fun)
  factor(
    f,
    levels = levels(f)[order(scores, decreasing = desc, na.last = TRUE)]
  )
}

order_numeric_labels <- function(x) {
  chr <- mark_utf8(x)
  if (length(chr) > 0L && all(is_numeric_string(chr))) {
    num <- as.numeric(trimws(chr))
    u_idx <- !duplicated(chr)
    ord_lvls <- chr[u_idx][order(num[u_idx])]
    factor(chr, levels = ord_lvls)
  } else {
    chr
  }
}

# Number of jurors who tasted each fraction, named by fraction label.
count_tasters <- function(profiles) {
  table(unique(profiles[, c("fraction", "jury"), drop = FALSE])$fraction)
}

recode_jury_ids <- function(x) {
  sprintf("jury_%02d", match(x, sort(unique(x), method = "radix")))
}

load_dataset_or_file <- function(input, dataset_name) {
  if (is.data.frame(input)) {
    return(as.data.frame(input, stringsAsFactors = FALSE))
  }
  if (is.null(input) || (is.character(input) && !nzchar(input))) {
    env <- new.env(parent = emptyenv())
    utils::data(list = dataset_name, package = "sapid", envir = env)
    return(as.data.frame(
      get(dataset_name, envir = env),
      stringsAsFactors = FALSE
    ))
  }
  data.table::fread(input, data.table = FALSE)
}

pivot_cols_long <- function(
  df,
  id_cols,
  measure_cols,
  value_fn = identity,
  include_name = TRUE
) {
  n_rows <- nrow(df)
  parts <- lapply(measure_cols, function(col_nm) {
    sub_df <- df[, id_cols, drop = FALSE]
    if (include_name) {
      sub_df$name <- rep(col_nm, n_rows)
    }
    sub_df$value <- value_fn(df[[col_nm]])
    sub_df[!is.na(sub_df$value), , drop = FALSE]
  })
  if (length(parts) == 0L) {
    return(NULL)
  }
  as.data.frame(
    data.table::rbindlist(parts, use.names = TRUE),
    stringsAsFactors = FALSE
  )
}

pivot_numeric_descriptors_long <- function(df) {
  is_num <- vapply(df, is.numeric, logical(1L))
  num_cols <- setdiff(names(df)[is_num], id_protected_cols)
  id_cols <- setdiff(names(df), num_cols)
  out <- pivot_cols_long(df, id_cols, num_cols)
  if (!is.null(out)) {
    rownames(out) <- NULL
  }
  out
}

load_sessions_df <- function(sessions, input_dir, tab) {
  if (!is_scalar_string(input_dir)) {
    stop(
      "'input_dir' must be a single non-empty directory path.",
      call. = FALSE
    )
  }
  session_infos <- lapply(sessions, get_session_info)
  session_dfs <- lapply(
    session_infos,
    load_session,
    input_dir = input_dir,
    tab = tab
  )
  as.data.frame(
    data.table::rbindlist(session_dfs, use.names = TRUE, fill = TRUE),
    stringsAsFactors = FALSE
  )
}

ensure_dir <- function(path) {
  if (
    is.character(path) &&
      length(path) == 1L &&
      nzchar(path) &&
      !dir.exists(path)
  ) {
    ok <- dir.create(path, recursive = TRUE, showWarnings = FALSE)
    if (!ok && !dir.exists(path)) {
      stop("Failed to create directory: ", path, call. = FALSE)
    }
  }
  invisible(path)
}

check_required_cols <- function(df, required, context) {
  if (!is.data.frame(df)) {
    stop(context, ": input must be a data.frame.", call. = FALSE)
  }
  missing_cols <- setdiff(required, names(df))
  if (length(missing_cols) > 0L) {
    stop(
      context,
      ": missing required column(s): ",
      paste(missing_cols, collapse = ", "),
      ".",
      call. = FALSE
    )
  }
  invisible(df)
}

is_scalar_string <- function(x) {
  is.character(x) && length(x) == 1L && !is.na(x) && nzchar(x)
}

strip_fraction_prefix <- function(x) {
  gsub("fraction_", "", as.character(x), fixed = TRUE)
}

extract_fraction_number <- function(x) {
  chr <- as.character(x)
  has_m <- grepl("(?:^|_)M_[0-9]+", chr)
  out <- rep(NA_integer_, length(chr))
  if (any(has_m)) {
    out[has_m] <- as.integer(sub("^.*(?:^|_)M_([0-9]+).*$", "\\1", chr[has_m]))
  }
  out
}

is_scalar_finite <- function(x) {
  is.numeric(x) && length(x) == 1L && is.finite(x)
}

is_scalar_int_ge <- function(x, min_val = 1L) {
  is_scalar_finite(x) &&
    x >= min_val &&
    x <= .Machine$integer.max &&
    x == floor(x)
}

is_finite_range2 <- function(x) {
  is.numeric(x) && length(x) == 2L && all(is.finite(x)) && x[1L] <= x[2L]
}

check_file_indices <- function(indices, n_files, arg_name, scalar = FALSE) {
  len_ok <- if (scalar) length(indices) == 1L else length(indices) > 0L
  valid <- is.numeric(indices) &&
    len_ok &&
    all(is.finite(indices)) &&
    all(indices == floor(indices)) &&
    all(indices >= 1L) &&
    all(indices <= n_files)
  if (!valid) {
    stop(
      "'",
      arg_name,
      "' must be ",
      if (scalar) "a single integer" else "integer index/indices",
      " between 1 and ",
      n_files,
      ".",
      call. = FALSE
    )
  }
  as.integer(indices)
}
