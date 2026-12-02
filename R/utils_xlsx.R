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

resolve_xlsx_sheet_file <- function(tmp, sheet, path) {
  sheet_not_found <- function() {
    stop("Sheet ", sheet, " not found in ", path, call. = FALSE)
  }
  wb_file <- file.path(tmp, "xl", "workbook.xml")
  rels_file <- file.path(tmp, "xl", "_rels", "workbook.xml.rels")
  if (file.exists(wb_file) && file.exists(rels_file)) {
    wb_xml <- paste(
      readLines(wb_file, warn = FALSE, encoding = "UTF-8"),
      collapse = ""
    )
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
        s_idx <- as.integer(sheet[1L])
        if (!is.na(s_idx) && s_idx >= 1L && s_idx <= length(sheet_tags)) {
          s_idx
        } else {
          NA_integer_
        }
      }
      if (is.na(idx)) {
        sheet_not_found()
      }
      target <- rel_targets[match(s_rids[[idx]], rel_ids)]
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

  if (grepl("<numFmts[^>]*>", s_xml, perl = TRUE)) {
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
  if (!grepl("<cellXfs[^>]*>", s_xml, perl = TRUE)) {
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

format_excel_serial_date <- function(num_v) {
  if (abs(num_v - round(num_v)) < 1e-6) {
    format(as.Date(round(num_v), origin = "1899-12-30"), "%Y-%m-%d")
  } else {
    format(
      as.POSIXct(num_v * 86400, origin = "1899-12-30", tz = "UTC"),
      "%Y-%m-%d %H:%M:%S"
    )
  }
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
  vapply(
    si_matches,
    function(si) {
      # Strip phonetic guide runs (<rPh>) so only visible text is kept.
      si_clean <- gsub("<rPh[^>]*>[\\s\\S]*?</rPh>", "", si, perl = TRUE)
      t_m <- regmatches(
        si_clean,
        gregexpr("<t[^>]*>[\\s\\S]*?</t>", si_clean, perl = TRUE)
      )[[1L]]
      unescape_xml(paste(
        sub("^<t[^>]*>([\\s\\S]*)</t>$", "\\1", t_m, perl = TRUE),
        collapse = ""
      ))
    },
    character(1L),
    USE.NAMES = FALSE
  )
}

parse_xlsx_row_cells <- function(r_xml, shared, date_styles) {
  col_to_int <- function(col_str) {
    chars <- utf8ToInt(col_str) - 64L
    as.integer(sum(chars * (26^rev(seq_along(chars) - 1L))))
  }
  cells <- regmatches(
    r_xml,
    gregexpr("<c\\b[^>]*?(?:/>|>[\\s\\S]*?</c>)", r_xml, perl = TRUE)
  )[[1L]]
  if (length(cells) == 0L) {
    return(list(cols = integer(0), vals = character(0)))
  }
  cols <- integer(length(cells))
  vals <- rep(NA_character_, length(cells))
  col_cursor <- 1L
  for (i in seq_along(cells)) {
    cell <- cells[[i]]
    open_tag <- sub("^([^>]+)>.*$", "\\1", cell, perl = TRUE)
    if (grepl("\\br=\"([A-Z]+)[0-9]+\"", open_tag, perl = TRUE)) {
      ref <- sub(".*\\br=\"([A-Z]+)[0-9]+\".*", "\\1", open_tag, perl = TRUE)
      cols[[i]] <- col_to_int(ref)
    } else {
      cols[[i]] <- col_cursor
    }
    col_cursor <- cols[[i]] + 1L

    ctype <- extract_xml_attr(open_tag, "t")
    if (is.na(ctype)) {
      ctype <- "n"
    }
    s_idx <- as.integer(extract_xml_attr(open_tag, "s"))

    if (ctype == "inlineStr") {
      if (grepl("<t[^>]*>[\\s\\S]*?</t>", cell, perl = TRUE)) {
        vals[[i]] <- unescape_xml(
          sub(".*<t[^>]*>([\\s\\S]*?)</t>.*", "\\1", cell, perl = TRUE)
        )
      }
    } else if (grepl("<v>([\\s\\S]*?)</v>", cell, perl = TRUE)) {
      v <- sub(".*<v>([\\s\\S]*?)</v>.*", "\\1", cell, perl = TRUE)
      if (ctype == "s") {
        vals[[i]] <- shared[[as.integer(v) + 1L]]
      } else if (ctype == "b") {
        vals[[i]] <- if (v == "1") "TRUE" else "FALSE"
      } else if (
        ctype == "n" &&
          !is.na(s_idx) &&
          (s_idx + 1L) <= length(date_styles) &&
          isTRUE(date_styles[[s_idx + 1L]])
      ) {
        vals[[i]] <- if (is_numeric_string(v)) {
          format_excel_serial_date(as.numeric(trimws(v)))
        } else {
          unescape_xml(v)
        }
      } else {
        vals[[i]] <- unescape_xml(v)
      }
    }
  }
  list(cols = cols, vals = vals)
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
  sheet_file <- resolve_xlsx_sheet_file(tmp, sheet, path)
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

  parsed_rows <- lapply(
    rows_xml,
    parse_xlsx_row_cells,
    shared = shared,
    date_styles = date_styles
  )
  row_cols <- lapply(parsed_rows, `[[`, "cols")
  all_cols <- unlist(row_cols, use.names = FALSE)
  max_col <- if (length(all_cols) == 0L) 0L else max(all_cols)
  if (max_col == 0L) {
    return(data.frame())
  }
  mat <- matrix(NA_character_, nrow = length(parsed_rows), ncol = max_col)
  row_idx <- rep(seq_along(parsed_rows), lengths(row_cols))
  mat[cbind(row_idx, all_cols)] <- unlist(
    lapply(parsed_rows, `[[`, "vals"),
    use.names = FALSE
  )

  hdr <- mat[1L, ]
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
