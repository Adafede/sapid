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

extract_xlsx_text_runs <- function(nodes) {
  vapply(
    nodes,
    function(node) {
      # Strip phonetic guide runs (<rPh>) so only visible text is kept.
      node_clean <- gsub("<rPh[^>]*>[\\s\\S]*?</rPh>", "", node, perl = TRUE)
      t_m <- regmatches(
        node_clean,
        gregexpr("<t[^>]*>[\\s\\S]*?</t>", node_clean, perl = TRUE)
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

parse_xlsx_row_cells <- function(r_xml, shared, date_styles) {
  col_to_int <- function(col_str) {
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
  cells <- regmatches(
    r_xml,
    gregexpr("<c\\b[^>]*?(?:/>|>[\\s\\S]*?</c>)", r_xml, perl = TRUE)
  )[[1L]]
  n_cells <- length(cells)
  if (n_cells == 0L) {
    return(list(cols = integer(0), vals = character(0)))
  }

  open_tags <- sub("^([^>]+)>.*$", "\\1", cells, perl = TRUE)
  r_attr <- extract_xml_attr(open_tags, "r")
  has_r <- !is.na(r_attr) & grepl("^[A-Z]+[0-9]+$", r_attr, perl = TRUE)
  if (!any(has_r)) {
    cols <- seq_len(n_cells)
  } else if (all(has_r)) {
    cols <- col_to_int(sub("[0-9]+$", "", r_attr, perl = TRUE))
  } else {
    ref_ints <- rep(NA_integer_, n_cells)
    ref_ints[has_r] <- col_to_int(sub(
      "[0-9]+$",
      "",
      r_attr[has_r],
      perl = TRUE
    ))
    cols <- integer(n_cells)
    col_cursor <- 1L
    for (i in seq_len(n_cells)) {
      cols[[i]] <- if (!is.na(ref_ints[[i]])) ref_ints[[i]] else col_cursor
      col_cursor <- cols[[i]] + 1L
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

  non_inline_idx <- which(!is_inline)
  if (length(non_inline_idx) > 0L) {
    ni_cells <- cells[non_inline_idx]
    has_v <- grepl("<v>([\\s\\S]*?)</v>", ni_cells, perl = TRUE)
    if (any(has_v)) {
      v_pos <- non_inline_idx[has_v]
      v_raw <- sub(
        ".*<v>([\\s\\S]*?)</v>.*",
        "\\1",
        ni_cells[has_v],
        perl = TRUE
      )
      v_type <- ctype[v_pos]
      v_s <- s_idx[v_pos]

      is_s <- v_type == "s"
      if (any(is_s)) {
        vals[v_pos[is_s]] <- shared[as.integer(v_raw[is_s]) + 1L]
      }
      is_b <- v_type == "b"
      if (any(is_b)) {
        vals[v_pos[is_b]] <- ifelse(v_raw[is_b] == "1", "TRUE", "FALSE")
      }
      n_ds <- length(date_styles)
      is_date <- rep(FALSE, length(v_pos))
      if (n_ds > 0L) {
        cand_date <- v_type == "n" &
          !is.na(v_s) &
          v_s >= 0L &
          (v_s + 1L) <= n_ds
        if (any(cand_date)) {
          is_date[cand_date] <- vapply(
            date_styles[v_s[cand_date] + 1L],
            isTRUE,
            logical(1L)
          )
        }
      }
      if (any(is_date)) {
        d_raw <- v_raw[is_date]
        d_pos <- v_pos[is_date]
        is_num <- is_numeric_string(d_raw)
        if (any(is_num)) {
          vals[d_pos[is_num]] <- vapply(
            as.numeric(trimws(d_raw[is_num])),
            format_excel_serial_date,
            character(1L)
          )
        }
        if (!all(is_num)) {
          vals[d_pos[!is_num]] <- unescape_xml(d_raw[!is_num])
        }
      }
      # Error cells (t="e", e.g. "#N/A") stay NA so the column keeps its type.
      is_other <- !is_s & !is_b & !is_date & v_type != "e"
      if (any(is_other)) {
        vals[v_pos[is_other]] <- unescape_xml(v_raw[is_other])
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
