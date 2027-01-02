#' Harmonize sensory descriptor terms
#'
#' Translate free descriptors with a dictionary. Matching ignores case, longer
#' patterns win over shorter ones, and text that was already translated is
#' never matched again.
#'
#' @concept EDAM:operation_2428 Validation
#' @concept EDAM:data_2048 Report
#' @param dictionary Path to a dictionary TSV/CSV file or a `data.frame`
#'   containing `original` and `translated` (or `translated_simple`) columns.
#' @param x Character vector to be harmonized.
#' @param mode Replacement mode: `"word"` for word-boundary matching,
#'   `"substring"` for regex partial matching, or `"fixed"` for literal
#'   matching.
#' @param fallback Logical; if `TRUE`, replace `NA` values with the uppercased
#'   input string.
#'
#' @details
#' Patterns are applied by decreasing length, so that `"MINERAL AMER"` is
#' matched before `"AMER"`. Each match is first replaced by a placeholder and
#' the translations are inserted at the end, so a pattern cannot match inside
#' a translation (`"AMER"` inside `"BITTER"`, for instance).
#'
#' @return Character vector with harmonized terms.
#' @export
#' @examples
#' data(dictionary_generic)
#' harmonize_terms(dictionary = dictionary_generic, x = "amer")
harmonize_terms <- function(dictionary, x, mode = "word", fallback = FALSE) {
  mode <- match.arg(mode, c("word", "substring", "fixed"))
  compiled <- compile_harmonize_dict(dictionary, mode = mode)
  apply_compiled_dict(compiled, x, fallback = fallback)
}

#' Compile a descriptor harmonization dictionary for repeated matching
#'
#' Validates required columns, drops empty patterns, orders entries by
#' decreasing character length (longest-match-first), builds Unicode-aware
#' PCRE or literal patterns, and precomputes literal prefilter metadata so
#' repeated calls avoid recompiling the same dictionary.
#'
#' @param dictionary Path to a dictionary file or `data.frame` with `original`
#'   and `translated` (or `translated_simple`) columns.
#' @param mode Matching mode: `"word"`, `"substring"`, or `"fixed"`.
#'
#' @return List containing compiled dictionary metadata.
#' @noRd
compile_harmonize_dict <- function(dictionary, mode = "word") {
  dict_df <- if (is.character(dictionary)) {
    data.table::fread(dictionary, data.table = FALSE)
  } else {
    as.data.frame(dictionary, stringsAsFactors = FALSE)
  }
  target_col <- if ("translated_simple" %in% names(dict_df)) {
    "translated_simple"
  } else {
    "translated"
  }
  check_required_cols(dict_df, c("original", target_col), "harmonize_terms()")

  valid_rows <- !is.na(dict_df$original) &
    nzchar(as.character(dict_df$original))
  dict_df <- dict_df[valid_rows, , drop = FALSE]
  if (nrow(dict_df) == 0L) {
    return(list(empty = TRUE, mode = mode))
  }

  orig_chr <- mark_utf8(dict_df$original)
  ord <- order(nchar(orig_chr), decreasing = TRUE)
  prepared_dict <- dict_df[ord, , drop = FALSE]
  patterns <- mark_utf8(prepared_dict$original)
  if (mode %in% c("word", "fixed")) {
    patterns <- toupper_utf8(patterns)
  }

  replacement <- if ("translated_simple" %in% names(prepared_dict)) {
    mark_utf8(prepared_dict$translated_simple)
  } else {
    mark_utf8(prepared_dict$translated)
  }

  match_patterns <- if (mode == "word") {
    escaped <- gsub(
      pattern = "([][{}()+*^$|\\\\?.])",
      replacement = "\\\\\\1",
      x = patterns,
      perl = TRUE
    )
    paste0(
      "(*UCP)\x01[^\x02]*\x02(*SKIP)(*FAIL)|(?<=^|[^\\p{L}\\p{N}_])",
      escaped,
      "(?=$|[^\\p{L}\\p{N}_])"
    )
  } else if (mode == "substring") {
    paste0("\x01[^\x02]*\x02(*SKIP)(*FAIL)|(?i:", patterns, ")")
  } else {
    patterns
  }

  has_newline <- grepl("\n", patterns, fixed = TRUE)
  if (mode == "substring") {
    has_meta <- grepl("([][{}()+*^$|\\\\?.])", patterns, perl = TRUE)
    is_ascii <- !grepl("[^\\x00-\\x7F]", patterns, perl = TRUE)
    can_prefilter <- !has_meta & !has_newline & is_ascii
    prefilter_pats <- ifelse(can_prefilter, toupper_utf8(patterns), patterns)
  } else {
    can_prefilter <- !has_newline
    prefilter_pats <- patterns
  }

  list(
    empty = FALSE,
    mode = mode,
    patterns = patterns,
    prefilter_pats = prefilter_pats,
    can_prefilter = can_prefilter,
    replacement = replacement,
    match_patterns = match_patterns,
    use_fixed = mode == "fixed"
  )
}

#' Apply a compiled harmonization dictionary using lazy base-4 placeholders
#'
#' Deduplicates inputs before uppercasing in UTF-8, replaces matched spans with
#' lazily allocated base-4 placeholders delimited by `\x01` and `\x02` so
#' earlier translations are never re-matched, and substitutes target strings in
#' a single final pass.
#'
#' @param compiled Compiled dictionary list from `compile_harmonize_dict()`.
#' @param x Character vector to harmonize.
#' @param fallback Logical; replace `NA` outputs with uppercased input.
#'
#' @return Character vector aligned to `x`.
#' @noRd
apply_compiled_dict <- function(compiled, x, fallback = FALSE) {
  u_x <- unique(x)
  u_proc <- toupper_utf8(u_x)
  x_map <- match(x, u_x)
  if (length(x) == 0L || isTRUE(compiled$empty)) {
    return(u_proc[x_map])
  }

  mode <- compiled$mode
  patterns <- compiled$patterns
  prefilter_pats <- compiled$prefilter_pats
  can_prefilter <- compiled$can_prefilter
  replacement <- compiled$replacement
  match_patterns <- compiled$match_patterns
  use_fixed <- compiled$use_fixed

  u_str <- unique(u_proc)
  u_out <- u_str
  non_na <- !is.na(u_out)
  haystack <- paste(u_out[non_na], collapse = "\n")
  n_pats <- length(match_patterns)
  matched_idx <- integer(n_pats)
  matched_ph <- character(n_pats)
  matched_hits <- vector("list", n_pats)
  n_matched <- 0L
  for (i in seq_len(n_pats)) {
    if (
      can_prefilter[[i]] &&
        !grepl(prefilter_pats[[i]], haystack, fixed = TRUE)
    ) {
      next
    }
    hits <- if (mode == "word") {
      cand <- which(non_na & grepl(patterns[[i]], u_out, fixed = TRUE))
      if (length(cand) == 0L) {
        integer(0)
      } else {
        cand[grepl(match_patterns[[i]], u_out[cand], perl = TRUE)]
      }
    } else {
      which(
        non_na &
          grepl(
            match_patterns[[i]],
            u_out,
            fixed = use_fixed,
            perl = !use_fixed
          )
      )
    }
    if (length(hits) > 0L) {
      n_matched <- n_matched + 1L
      ph <- encode_placeholder_ids(n_matched)
      u_out[hits] <- gsub(
        pattern = match_patterns[[i]],
        replacement = ph,
        x = u_out[hits],
        fixed = use_fixed,
        perl = !use_fixed
      )
      matched_idx[n_matched] <- i
      matched_ph[n_matched] <- ph
      matched_hits[[n_matched]] <- hits
    }
  }

  for (k in seq_len(n_matched)) {
    i <- matched_idx[k]
    ph <- matched_ph[k]
    h <- matched_hits[[k]]
    if (is.na(replacement[[i]])) {
      has_ph <- grepl(ph, u_out[h], fixed = TRUE)
      u_out[h[has_ph]] <- NA_character_
    } else {
      u_out[h] <- gsub(
        pattern = ph,
        replacement = replacement[[i]],
        x = u_out[h],
        fixed = TRUE
      )
    }
  }
  out <- u_out[match(u_proc, u_str)[x_map]]

  if (fallback) {
    na_idx <- is.na(out)
    out[na_idx] <- u_proc[x_map][na_idx]
  }

  out
}

#' Encode 1-based integer IDs as collision-free base-4 control placeholders
#'
#' Maps each integer ID \eqn{k \ge 1}{k >= 1} to a base-4 string over the
#' control-byte alphabet `\x03..\x06` wrapped in `\x01` and `\x02`.
#'
#' @param ids Integer vector of positive placeholder indices.
#'
#' @return Character vector of delimited placeholder tokens.
#' @noRd
encode_placeholder_ids <- function(ids) {
  tokens <- c("\x03", "\x04", "\x05", "\x06")
  vapply(
    ids,
    function(id) {
      n <- as.integer(id) - 1L
      digits <- character(0)
      repeat {
        digits <- c(tokens[(n %% 4L) + 1L], digits)
        n <- n %/% 4L
        if (n == 0L) {
          break
        }
      }
      paste0("\x01", paste(digits, collapse = ""), "\x02")
    },
    character(1L),
    USE.NAMES = FALSE
  )
}

#' Harmonize sensory terms across a data frame
#'
#' Apply multi-stage dictionary harmonization (specific, napping, generic) to
#' panelist descriptor columns in a sensory data frame.
#'
#' @concept EDAM:operation_2428 Validation
#' @concept EDAM:data_2048 Report
#' @param df Data frame with metadata in columns 1-2 and descriptor columns
#'   from column 3 onward.
#' @param dictionary_generic_path Path or `data.frame` for generic dictionary.
#' @param dictionary_napping_path Path or `data.frame` for napping dictionary.
#' @param dictionary_specific_path Path or `data.frame` for specific dictionary.
#'
#' @return A `data.frame` with harmonized taste terms in long format.
#' @export
#' @examples
#' data(dictionary_generic)
#' data(dictionary_napping)
#' data(dictionary_specific)
#' df <- data.frame(
#'   Produit = "17",
#'   session = "session_01",
#'   J01 = "amer",
#'   stringsAsFactors = FALSE
#' )
#' harmonize_terms_df(
#'   df,
#'   dictionary_generic,
#'   dictionary_napping,
#'   dictionary_specific
#' )
harmonize_terms_df <- function(
  df,
  dictionary_generic_path,
  dictionary_napping_path,
  dictionary_specific_path
) {
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  if (ncol(df) < 3L) {
    stop(
      "There are only ",
      ncol(df),
      " columns in df; at least 3 are required.",
      call. = FALSE
    )
  }

  id_cols <- names(df)[1:2]
  measure_cols <- names(df)[3:ncol(df)]

  long_df <- pivot_cols_long(df, id_cols, measure_cols, value_fn = as.character)
  if (is.null(long_df) || nrow(long_df) == 0L) {
    return(data.frame())
  }

  long_df$value_2 <- harmonize_terms(
    dictionary = dictionary_specific_path,
    x = long_df$value
  )

  tokens_list <- strsplit(as.character(long_df$value_2), " ", fixed = TRUE)
  lens <- lengths(tokens_list)
  expanded <- long_df[rep(seq_len(nrow(long_df)), lens), , drop = FALSE]
  expanded$value_2 <- unlist(tokens_list, use.names = FALSE)
  expanded <- expanded[
    !is.na(expanded$value_2) & nzchar(expanded$value_2),
    ,
    drop = FALSE
  ]
  if (nrow(expanded) == 0L) {
    return(data.frame())
  }

  expanded$value_3 <- harmonize_terms(
    dictionary = dictionary_napping_path,
    x = expanded$value_2,
    mode = "substring",
    fallback = TRUE
  )

  parts <- strsplit(as.character(expanded$value_3), "_", fixed = TRUE)
  expanded$value_31 <- vapply(
    parts,
    function(p) if (length(p) >= 1L) p[[1L]] else NA_character_,
    character(1L)
  )
  expanded$value_32 <- vapply(
    parts,
    function(p) if (length(p) >= 2L) p[[2L]] else NA_character_,
    character(1L)
  )
  expanded$value_4 <- expanded$value_31
  expanded$intensity <- expanded$value_32
  expanded <- expanded[!is.na(expanded$value_4), , drop = FALSE]

  expanded$value_5 <- harmonize_terms(
    dictionary = dictionary_generic_path,
    x = expanded$value_4
  )
  expanded$newValue <- harmonize_terms(
    dictionary = dictionary_specific_path,
    x = expanded$value_5
  )

  expanded$intensity[
    !is.na(expanded$intensity) & !nzchar(expanded$intensity)
  ] <-
    NA_character_

  expanded$taste <- ifelse(
    is.na(expanded$newValue),
    NA_character_,
    ifelse(
      !is.na(expanded$intensity),
      paste(expanded$newValue, expanded$intensity, sep = "_"),
      expanded$newValue
    )
  )
  expanded <- expanded[!is.na(expanded$taste), , drop = FALSE]

  name_pos <- which(names(expanded) == "name")[1L]
  other_cols <- setdiff(names(expanded), "taste")
  col_order <- append(other_cols, "taste", after = name_pos)
  rownames(expanded) <- NULL
  expanded[, col_order, drop = FALSE]
}
