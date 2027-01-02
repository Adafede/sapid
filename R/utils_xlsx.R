unescape_xml <- function(x) {
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&apos;", "'", x, fixed = TRUE)
  gsub("&amp;", "&", x, fixed = TRUE)
}

extract_xml_attr <- function(tags, attr, unescape = FALSE) {
  pat <- paste0("\\b", attr, "=\"([^\"]*)\"")
  has <- grepl(pat, tags, perl = TRUE)
  out <- rep(NA_character_, length(tags))
  if (any(has)) {
    out[has] <- sub(paste0(".*", pat, ".*"), "\\1", tags[has], perl = TRUE)
    if (unescape) {
      out[has] <- unescape_xml(out[has])
    }
  }
  out
}

resolve_xlsx_sheet_file <- function(tmp, sheet, path, wb_xml) {
  sheet_not_found <- function() {
    stop("Sheet ", sheet, " not found in ", path, call. = FALSE)
  }
  if (!is.character(sheet) && !is_scalar_int_ge(sheet)) {
    sheet_not_found()
  }
  rels_file <- file.path(tmp, "xl", "_rels", "workbook.xml.rels")
  if (nzchar(wb_xml) && file.exists(rels_file)) {
    rels_xml <- paste(
      readLines(rels_file, warn = FALSE, encoding = "UTF-8"),
      collapse = ""
    )
    sheet_tags <- regmatches(
      wb_xml,
      gregexpr("<sheet\\b[^>]*/?>", wb_xml, perl = TRUE)
    )[[1L]]
    if (length(sheet_tags) > 0L) {
      s_names <- extract_xml_attr(sheet_tags, "name", unescape = TRUE)
      s_rids <- extract_xml_attr(sheet_tags, "r:id")
      rel_tags <- regmatches(
        rels_xml,
        gregexpr("<Relationship\\b[^>]*/?>", rels_xml, perl = TRUE)
      )[[1L]]
      rel_ids <- extract_xml_attr(rel_tags, "Id")
      rel_targets <- extract_xml_attr(rel_tags, "Target")
      idx <- if (is.character(sheet)) {
        match(sheet[1L], s_names)
      } else {
        as.integer(sheet)
      }
      if (is.na(idx) || idx > length(sheet_tags)) {
        sheet_not_found()
      }
      target <- rel_targets[match(
        s_rids[[idx]],
        rel_ids,
        incomparables = NA_character_
      )]
      if (is.na(target) || !nzchar(target)) {
        sheet_not_found()
      }
      target <- sub("^/+", "", target)
      if (!grepl("^xl/", target)) {
        target <- paste0("xl/", target)
      }
      sheet_file <- file.path(tmp, target)
      if (!file.exists(sheet_file)) {
        sheet_not_found()
      }
      return(sheet_file)
    }
  }

  if (!is.numeric(sheet)) {
    sheet_not_found()
  }
  sheet_file <- file.path(
    tmp,
    "xl",
    "worksheets",
    paste0("sheet", as.integer(sheet[1L]), ".xml")
  )
  if (!file.exists(sheet_file)) {
    sheet_not_found()
  }
  sheet_file
}

parse_xlsx_date_styles <- function(tmp) {
  styles_file <- file.path(tmp, "xl", "styles.xml")
  if (!file.exists(styles_file)) {
    return(logical(0))
  }
  s_xml <- paste(
    readLines(styles_file, warn = FALSE, encoding = "UTF-8"),
    collapse = ""
  )
  builtin_date_ids <- c(14:22, 27:36, 45:47, 50:58)
  custom_date_ids <- integer(0)

  if (grepl("<numFmts\\b[^>]*>[\\s\\S]*?</numFmts>", s_xml, perl = TRUE)) {
    nf_block <- sub(
      ".*<numFmts[^>]*>([\\s\\S]*?)</numFmts>.*",
      "\\1",
      s_xml,
      perl = TRUE
    )
    nf_tags <- regmatches(
      nf_block,
      gregexpr("<numFmt\\b[^>]*/?>", nf_block, perl = TRUE)
    )[[1L]]
    nf_ids <- extract_xml_attr(nf_tags, "numFmtId")
    fmts <- extract_xml_attr(nf_tags, "formatCode", unescape = TRUE)
    valid_nf <- grepl("^[0-9]+$", nf_ids) & !is.na(fmts)
    if (any(valid_nf)) {
      clean_fmt <- gsub("\"[^\"]*\"", "", fmts[valid_nf], perl = TRUE)
      clean_fmt <- gsub("\\[[^\\]]*\\]", "", clean_fmt, perl = TRUE)
      is_date <- !grepl("#", clean_fmt, fixed = TRUE) &
        grepl("(y|m|d|h|s)", clean_fmt, ignore.case = TRUE)
      custom_date_ids <- as.integer(nf_ids[valid_nf][is_date])
    }
  }

  date_ids <- unique(c(builtin_date_ids, custom_date_ids))
  if (!grepl("<cellXfs\\b[^>]*>[\\s\\S]*?</cellXfs>", s_xml, perl = TRUE)) {
    return(logical(0))
  }
  xfs_block <- sub(
    ".*<cellXfs[^>]*>([\\s\\S]*?)</cellXfs>.*",
    "\\1",
    s_xml,
    perl = TRUE
  )
  xf_tags <- regmatches(
    xfs_block,
    gregexpr("<xf\\b[^>]*?(?:/>|>[\\s\\S]*?</xf>)", xfs_block, perl = TRUE)
  )[[1L]]
  as.integer(extract_xml_attr(xf_tags, "numFmtId")) %in% date_ids
}

format_excel_serial_date <- function(num_v, date1904) {
  # ECMA-376 Part 1, 18.17.4.1. Excel reserves serial 60 for 1900-02-29.
  if (!date1904 && floor(num_v) == 60) {
    stop("Invalid Excel date: 1900-02-29 does not exist.", call. = FALSE)
  }
  origin <- if (date1904) {
    "1904-01-01"
  } else if (num_v < 60) {
    "1899-12-31"
  } else {
    "1899-12-30"
  }
  if (abs(num_v - round(num_v)) < 1e-6) {
    format(as.Date(round(num_v), origin = origin), "%Y-%m-%d")
  } else {
    format(
      # Excel serials can land microseconds below a whole second. Match
      # readxl's millisecond precision before formatting truncates fractions.
      as.POSIXct(round(num_v * 86400, 3), origin = origin, tz = "UTC"),
      "%Y-%m-%d %H:%M:%S"
    )
  }
}

#' Convert Excel base-26 column letters to 1-based integer indices
#'
#' Maps spreadsheet column designators (for example `"A"`, `"Z"`, `"AA"`) to
#' integer column positions via \eqn{\sum_k c_k 26^{L-k}}{sum c_k * 26^(L - k)}
#' where \eqn{c_k \in \{1, \dots, 26\}}{c_k in 1..26}.
#'
#' @param col_str Character vector of uppercase column letters.
#'
#' @return Integer vector of 1-based column indices.
#' @noRd
xlsx_col_to_int <- function(col_str) {
  vapply(
    col_str,
    function(s) {
      chars <- utf8ToInt(s) - 64L
      as.integer(sum(chars * (26^rev(seq_along(chars) - 1L))))
    },
    integer(1L),
    USE.NAMES = FALSE
  )
}

#' Extract visible text from OOXML shared-string or inline-string nodes
#'
#' Fast-paths single-`<t>` `<si>` nodes without phonetic `<rPh>` guides using
#' vectorized `sub()` and `&`-gated XML entity decoding. Falls back to
#' per-node multi-run extraction for rich text or `<rPh>` nodes.
#'
#' @param nodes Character vector of `<si>` or `<c>` XML fragments.
#'
#' @return Character vector of decoded visible cell strings.
#' @noRd
extract_xlsx_text_runs <- function(nodes) {
  n <- length(nodes)
  if (n == 0L) {
    return(character(0))
  }
  simple_re <- paste0(
    "^(?:<si(?:\\s[^>]*)?>)?\\s*<t(?:\\s[^>]*)?>([^<]*)</t>\\s*(?:</si>)?$"
  )
  simple <- !grepl("<rPh\\b", nodes, perl = TRUE) &
    grepl(simple_re, nodes, perl = TRUE)
  out <- character(n)
  if (any(simple)) {
    s_txt <- sub(simple_re, "\\1", nodes[simple], perl = TRUE)
    has_amp <- grepl("&", s_txt, fixed = TRUE)
    if (any(has_amp)) {
      s_txt[has_amp] <- unescape_xml(s_txt[has_amp])
    }
    out[simple] <- s_txt
  }
  if (!all(simple)) {
    out[!simple] <- vapply(
      nodes[!simple],
      function(node) {
        # Strip phonetic guide runs (<rPh>) so only visible text is kept.
        node_clean <- gsub(
          "<rPh[^>]*>[\\s\\S]*?</rPh>",
          "",
          node,
          perl = TRUE
        )
        t_m <- regmatches(
          node_clean,
          gregexpr("<t[^>]*>[\\s\\S]*?</t>", node_clean, perl = TRUE)
        )[[1L]]
        txt <- paste(
          sub("^<t[^>]*>([\\s\\S]*)</t>$", "\\1", t_m, perl = TRUE),
          collapse = ""
        )
        if (grepl("&", txt, fixed = TRUE)) unescape_xml(txt) else txt
      },
      character(1L),
      USE.NAMES = FALSE
    )
  }
  out
}

read_xlsx_shared_strings <- function(tmp) {
  ss_file <- file.path(tmp, "xl", "sharedStrings.xml")
  if (!file.exists(ss_file)) {
    return(character(0))
  }
  ss_xml <- paste(
    readLines(ss_file, warn = FALSE, encoding = "UTF-8"),
    collapse = ""
  )
  si_matches <- regmatches(
    ss_xml,
    gregexpr("<si(?:\\s[^>]*)?>[\\s\\S]*?</si>", ss_xml, perl = TRUE)
  )[[1L]]
  extract_xlsx_text_runs(si_matches)
}

#' Decode `<v>` payloads across vectorized OOXML `<c>` elements
#'
#' Restricts XML entity unescaping to non-shared-string, non-boolean, non-error
#' cells containing `"&"`, resolves shared-string indices and booleans, and
#' formats Excel serial dates using the workbook's 1900 or 1904 epoch.
#'
#' @param cells Character vector of `<c>` elements containing `<v>...</v>`.
#' @param types Character vector of OOXML cell type codes (`"n"`, `"s"`, `"b"`,
#'   `"e"`, `"str"`, etc.).
#' @param styles Integer vector of 0-based `s` style indices.
#' @param shared Character vector of decoded shared strings.
#' @param date_styles Logical vector marking date-formatted `cellXfs` entries.
#' @param date1904 Logical; `TRUE` if the workbook uses the 1904 date system.
#'
#' @return Character vector of decoded cell values.
#' @noRd
decode_xlsx_values <- function(
  cells,
  types,
  styles,
  shared,
  date_styles,
  date1904
) {
  raw <- sub(".*<v>([\\s\\S]*?)</v>.*", "\\1", cells, perl = TRUE)
  vals <- raw
  is_e <- types == "e"
  is_s <- types == "s"
  is_b <- types == "b"
  vals[is_e] <- NA_character_
  need_unesc <- !is_s & !is_b & !is_e & grepl("&", raw, fixed = TRUE)
  if (any(need_unesc)) {
    vals[need_unesc] <- unescape_xml(raw[need_unesc])
  }
  if (any(is_s)) {
    idx <- raw[is_s]
    if (
      !all(grepl("^[0-9]+$", idx)) || any(as.numeric(idx) >= length(shared))
    ) {
      stop("Invalid shared string index in workbook.", call. = FALSE)
    }
    vals[is_s] <- shared[as.integer(idx) + 1L]
  }
  vals[is_b] <- ifelse(raw[is_b] == "1", "TRUE", "FALSE")
  dates <- types == "n" & styles %in% (which(date_styles) - 1L)
  if (any(dates)) {
    numeric_dates <- which(dates)[is_numeric_string(raw[dates])]
    vals[numeric_dates] <- vapply(
      as.numeric(trimws(raw[numeric_dates])),
      format_excel_serial_date,
      character(1L),
      date1904 = date1904
    )
  }
  vals
}

#' Parse a flattened vector of OOXML `<c>` cells across one or more rows
#'
#' Computes 1-based column indices (deduplicating base-26 letter decoding over
#' unique column designators), extracts cell types and style indices, and
#' decodes inline and `<v>` cell payloads in a single vectorized pass.
#'
#' @param cells Character vector of `<c>` XML nodes.
#' @param row_lens Integer vector giving the number of cells in each row.
#' @param shared Character vector of decoded shared strings.
#' @param date_styles Logical vector marking date-formatted styles.
#' @param date1904 Logical; `TRUE` if the workbook uses the 1904 date system.
#'
#' @return List with integer vector `cols` and character vector `vals`.
#' @noRd
parse_xlsx_cell_vector <- function(
  cells,
  row_lens,
  shared,
  date_styles,
  date1904 = FALSE
) {
  n_cells <- length(cells)
  if (n_cells == 0L) {
    return(list(cols = integer(0), vals = character(0)))
  }

  open_tags <- sub("^([^>]+)>.*$", "\\1", cells, perl = TRUE)
  r_attr <- extract_xml_attr(open_tags, "r")
  has_r <- !is.na(r_attr) & grepl("^[A-Z]+[0-9]+$", r_attr, perl = TRUE)
  if (!any(has_r)) {
    cols <- sequence(row_lens)
  } else {
    col_letters <- sub("[0-9]+$", "", r_attr[has_r], perl = TRUE)
    u_letters <- unique(col_letters)
    u_cols <- xlsx_col_to_int(u_letters)
    ref_ints <- rep(NA_integer_, n_cells)
    ref_ints[has_r] <- u_cols[match(col_letters, u_letters)]
    if (all(has_r)) {
      cols <- ref_ints
    } else {
      cols <- ref_ints
      row_ends <- cumsum(row_lens)
      row_starts <- row_ends - row_lens + 1L
      for (r in seq_along(row_lens)) {
        len_r <- row_lens[[r]]
        if (len_r == 0L) {
          next
        }
        idx_r <- seq.int(row_starts[[r]], row_ends[[r]])
        if (all(has_r[idx_r])) {
          next
        }
        col_cursor <- 1L
        for (i in idx_r) {
          if (is.na(cols[[i]])) {
            cols[[i]] <- col_cursor
          }
          col_cursor <- cols[[i]] + 1L
        }
      }
    }
  }

  ctype <- extract_xml_attr(open_tags, "t")
  ctype[is.na(ctype)] <- "n"
  s_attr <- extract_xml_attr(open_tags, "s")
  s_idx <- rep(NA_integer_, n_cells)
  valid_s <- !is.na(s_attr) & grepl("^[0-9]+$", s_attr, perl = TRUE)
  if (any(valid_s)) {
    s_idx[valid_s] <- as.integer(s_attr[valid_s])
  }

  vals <- rep(NA_character_, n_cells)

  is_inline <- ctype == "inlineStr"
  if (any(is_inline)) {
    in_cells <- cells[is_inline]
    has_t <- grepl("<t[^>]*>[\\s\\S]*?</t>", in_cells, perl = TRUE)
    if (any(has_t)) {
      vals[which(is_inline)[has_t]] <- extract_xlsx_text_runs(in_cells[has_t])
    }
  }

  has_v <- !is_inline & grepl("<v>.*?</v>", cells, perl = TRUE)
  if (any(has_v)) {
    vals[has_v] <- decode_xlsx_values(
      cells[has_v],
      ctype[has_v],
      s_idx[has_v],
      shared,
      date_styles,
      date1904
    )
  }
  list(cols = cols, vals = vals)
}

parse_xlsx_row_cells <- function(r_xml, shared, date_styles, date1904 = FALSE) {
  cells <- regmatches(
    r_xml,
    gregexpr("<c\\b[^>]*?(?:/>|>[\\s\\S]*?</c>)", r_xml, perl = TRUE)
  )[[1L]]
  parse_xlsx_cell_vector(
    cells = cells,
    row_lens = length(cells),
    shared = shared,
    date_styles = date_styles,
    date1904 = date1904
  )
}

read_xlsx_base <- function(path, sheet = 1L) {
  if (!file.exists(path)) {
    stop("File does not exist: ", path, call. = FALSE)
  }
  tmp <- tempfile("xlsx_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  utils::unzip(path, exdir = tmp)

  shared <- read_xlsx_shared_strings(tmp)
  wb_file <- file.path(tmp, "xl", "workbook.xml")
  wb_xml <- if (file.exists(wb_file)) {
    paste(readLines(wb_file, warn = FALSE, encoding = "UTF-8"), collapse = " ")
  } else {
    ""
  }
  date1904 <- grepl(
    "<workbookPr\\b[^>]*\\sdate1904\\s*=\\s*['\"](1|true)['\"]",
    wb_xml,
    perl = TRUE
  )
  sheet_file <- resolve_xlsx_sheet_file(tmp, sheet, path, wb_xml)
  date_styles <- parse_xlsx_date_styles(tmp)
  xml <- paste(
    readLines(sheet_file, warn = FALSE, encoding = "UTF-8"),
    collapse = ""
  )

  rows_xml <- regmatches(
    xml,
    gregexpr("<row\\b[^>]*?(?:/>|>[\\s\\S]*?</row>)", xml, perl = TRUE)
  )[[1L]]
  if (length(rows_xml) == 0L) {
    return(data.frame())
  }

  cell_lists <- regmatches(
    rows_xml,
    gregexpr("<c\\b[^>]*?(?:/>|>[\\s\\S]*?</c>)", rows_xml, perl = TRUE)
  )
  row_lens <- lengths(cell_lists)
  all_cells <- unlist(cell_lists, use.names = FALSE)
  parsed <- parse_xlsx_cell_vector(
    cells = all_cells,
    row_lens = row_lens,
    shared = shared,
    date_styles = date_styles,
    date1904 = date1904
  )
  all_cols <- parsed$cols
  max_col <- if (length(all_cols) == 0L) 0L else max(all_cols)
  if (max_col == 0L) {
    return(data.frame())
  }
  mat <- matrix(NA_character_, nrow = length(rows_xml), ncol = max_col)
  row_idx <- rep.int(seq_along(rows_xml), row_lens)
  mat[cbind(row_idx, all_cols)] <- parsed$vals

  hdr <- mat[1L, ]
  bad_hdr <- is.na(hdr) | !nzchar(hdr)
  if (any(bad_hdr)) {
    hdr[bad_hdr] <- paste0("V", which(bad_hdr))
  }
  body <- if (nrow(mat) > 1L) {
    mat[-1L, , drop = FALSE]
  } else {
    matrix(character(0), nrow = 0L, ncol = max_col)
  }
  cols_list <- lapply(seq_len(max_col), function(j) {
    col_v <- utils::type.convert(body[, j], as.is = TRUE)
    if (is.integer(col_v)) as.numeric(col_v) else col_v
  })
  out_df <- as.data.frame(
    cols_list,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  names(out_df) <- hdr
  out_df
}
