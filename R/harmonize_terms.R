#' Harmonize sensory descriptor terms
#'
#' Replace terms in a character vector using a dictionary, ordering matches by
#' decreasing pattern length with case-insensitive normalization and two-pass
#' placeholder protection to prevent cascading overwrites.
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
#' Patterns are sorted in strictly decreasing order of character length so that
#' multi-word expressions (e.g., `"MINERAL AMER"`) are matched before their
#' constituent single-word tokens (e.g., `"AMER"`). Matched spans are first
#' replaced by internal sentinel tokens and expanded in a second pass
#' so that shorter patterns later in the dictionary cannot accidentally match
#' substrings inside already-translated target terms.
#'
#' @return Character vector with harmonized terms.
#' @export
#' @examples
#' data(dictionary_generic)
#' harmonize_terms(dictionary = dictionary_generic, x = "amer")
harmonize_terms <- function(dictionary, x, mode = "word", fallback = FALSE) {
  mode <- match.arg(mode, c("word", "substring", "fixed"))

  dict_df <- if (is.character(dictionary)) {
    data.table::fread(dictionary, data.table = FALSE)
  } else {
    as.data.frame(dictionary, stringsAsFactors = FALSE)
  }

  valid_rows <- !is.na(dict_df$original) &
    nzchar(as.character(dict_df$original))
  dict_df <- dict_df[valid_rows, , drop = FALSE]

  u_x <- unique(x)
  u_proc <- toupper(mark_utf8(u_x))
  x_map <- match(x, u_x)
  if (length(x) == 0L || nrow(dict_df) == 0L) {
    return(u_proc[x_map])
  }

  orig_chr <- mark_utf8(dict_df$original)
  ord <- order(nchar(orig_chr), decreasing = TRUE)
  prepared_dict <- dict_df[ord, , drop = FALSE]
  patterns <- mark_utf8(prepared_dict$original)
  if (mode %in% c("word", "fixed")) {
    patterns <- toupper(patterns)
  }

  replacement <- if ("translated_simple" %in% names(prepared_dict)) {
    mark_utf8(prepared_dict$translated_simple)
  } else {
    mark_utf8(prepared_dict$translated)
  }

  u_str <- unique(u_proc)
  u_out <- u_str
  placeholders <- encode_placeholder_ids(seq_along(patterns))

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
  use_fixed <- mode == "fixed"
  non_na <- !is.na(u_out)
  haystack <- paste(u_out[non_na], collapse = "\n")
  matched_idx <- integer(length(match_patterns))
  matched_hits <- vector("list", length(match_patterns))
  n_matched <- 0L
  for (i in seq_along(match_patterns)) {
    if (
      mode != "substring" &&
        !grepl("\n", patterns[[i]], fixed = TRUE) &&
        !grepl(patterns[[i]], haystack, fixed = TRUE)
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
      u_out[hits] <- gsub(
        pattern = match_patterns[[i]],
        replacement = placeholders[[i]],
        x = u_out[hits],
        fixed = use_fixed,
        perl = !use_fixed
      )
      n_matched <- n_matched + 1L
      matched_idx[n_matched] <- i
      matched_hits[[n_matched]] <- hits
    }
  }

  for (k in seq_len(n_matched)) {
    i <- matched_idx[k]
    h <- matched_hits[[k]]
    if (is.na(replacement[[i]])) {
      has_ph <- grepl(placeholders[[i]], u_out[h], fixed = TRUE)
      u_out[h[has_ph]] <- NA_character_
    } else {
      u_out[h] <- gsub(
        pattern = placeholders[[i]],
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
