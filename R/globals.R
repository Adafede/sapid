utils::globalVariables(
  c(
    "color",
    "conc_num",
    "concentration",
    "correct_percent",
    "correlation",
    "delta",
    "feature_id",
    "fraction",
    "group",
    "id",
    "id_taste",
    "ids",
    "intensity",
    "intensity_ion",
    "intensity_new",
    "intensity_taste",
    "jury",
    "label",
    "m",
    "median",
    "name",
    "NMRExperiment",
    "rowname",
    "session",
    "size",
    "stars",
    "taste",
    "time",
    "value",
    "values",
    "weight",
    "x",
    "y",
    "ymax",
    "ymin"
  )
)

.cascade_check_export_dir <- function(...) {
  utils::getFromNamespace("check_export_dir", "cascade")(...)
}
.cascade_keep_best_candidates <- function(df, ...) {
  if (
    is.data.frame(df) &&
      !"candidate_structure_inchikey_connectivity_layer" %in% names(df) &&
      "candidate_structure_inchikey_no_stereo" %in% names(df)
  ) {
    col_conn <- "candidate_structure_inchikey_connectivity_layer"
    df[[col_conn]] <- df$candidate_structure_inchikey_no_stereo
  }
  utils::getFromNamespace("keep_best_candidates", "cascade")(df, ...)
}
.cascade_make_confident <- function(...) {
  utils::getFromNamespace("make_confident", "cascade")(...)
}
.cascade_prepare_comparison <- function(...) {
  utils::getFromNamespace("prepare_comparison", "cascade")(...)
}
.cascade_make_other <- function(...) {
  utils::getFromNamespace("make_other", "cascade")(...)
}
.cascade_no_other <- function(...) {
  utils::getFromNamespace("no_other", "cascade")(...)
}
.cascade_prepare_hierarchy <- function(...) {
  utils::getFromNamespace("prepare_hierarchy", "cascade")(...)
}
.cascade_prepare_plot <- function(...) {
  utils::getFromNamespace("prepare_plot", "cascade")(...)
}
.cascade_preprocess_chromatograms <- function(...) {
  utils::getFromNamespace("preprocess_chromatograms", "cascade")(...)
}
.cascade_load_chromatograms <- function(...) {
  utils::getFromNamespace("load_chromatograms", "cascade")(...)
}
.cascade_load_name <- function(...) {
  utils::getFromNamespace("load_name", "cascade")(...)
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

sign_test_pvalue <- function(x, md = 0) {
  diffs <- x[!is.na(x)] - md
  nz <- diffs[diffs != 0]
  if (length(nz) == 0L) {
    return(1)
  }
  stats::binom.test(sum(nz > 0), length(nz), p = 0.5)$p.value
}

pratt_wilcox_pvalue <- function(x, md = 0) {
  diffs <- x[!is.na(x)] - md
  n <- length(diffs)
  if (n == 0L) {
    return(1)
  }
  n0 <- sum(diffs == 0)
  if (n0 == n) {
    return(1)
  }
  nz_idx <- which(diffs != 0)
  abs_nz <- abs(diffs[nz_idx])
  r_nz <- rank(abs_nz, ties.method = "average") + n0
  w_plus <- sum(r_nz[diffs[nz_idx] > 0])
  mu_w <- (n * (n + 1) - n0 * (n0 + 1)) / 4
  tab_ties <- table(abs_nz)
  tie_counts <- as.numeric(tab_ties[tab_ties > 1L])
  tie_corr <- if (length(tie_counts) > 0L) {
    sum(tie_counts * (tie_counts - 1) * (tie_counts + 1)) / 2
  } else {
    0
  }
  var_w <- (n *
    (n + 1) *
    (2 * n + 1) -
    n0 * (n0 + 1) * (2 * n0 + 1) -
    tie_corr) /
    24
  if (var_w <= 0) {
    return(1)
  }
  z <- (abs(w_plus - mu_w) - 0.5) / sqrt(var_w)
  if (z <= 0) {
    return(1)
  }
  2 * stats::pnorm(-z)
}

# Strings read as bytes in a non-UTF-8 locale carry encoding "unknown"; PCRE
# with (*UCP) then rejects them. Valid UTF-8 bytes are declared as such.
mark_utf8 <- function(x) {
  x <- as.character(x)
  unk <- !is.na(x) & Encoding(x) == "unknown" & validUTF8(x)
  Encoding(x[unk]) <- "UTF-8"
  x
}

is_numeric_string <- function(x) {
  chr <- trimws(as.character(x))
  !is.na(chr) &
    grepl(
      "^[+-]?(?:[0-9]+(?:\\.[0-9]*)?|\\.[0-9]+)(?:[eE][+-]?[0-9]+)?$",
      chr,
      perl = TRUE
    )
}

order_numeric_labels <- function(x) {
  chr <- as.character(x)
  if (length(chr) > 0L && all(is_numeric_string(chr))) {
    num <- as.numeric(trimws(chr))
    u_idx <- !duplicated(chr)
    ord_lvls <- chr[u_idx][order(num[u_idx])]
    factor(chr, levels = ord_lvls)
  } else {
    chr
  }
}

fit_afc_psychometric <- function(
  conc,
  k,
  n,
  m = 3L,
  lambda = 0.05,
  n_grid = 200L
) {
  if (length(conc) != length(k) || length(conc) != length(n)) {
    stop("'conc', 'k', and 'n' must have the same length.", call. = FALSE)
  }
  if (!is.numeric(m) || length(m) != 1L || is.na(m) || m < 2) {
    stop("'m' must be a single numeric value >= 2.", call. = FALSE)
  }
  valid <- !is.na(conc) & !is.na(k) & !is.na(n) & (conc > 0) & (n > 0)
  conc <- as.numeric(conc[valid])
  k <- as.numeric(k[valid])
  n <- as.numeric(n[valid])
  if (length(conc) == 0L) {
    stop(
      "At least one valid positive concentration with n > 0 is required.",
      call. = FALSE
    )
  }
  if (any(k < 0 | k > n)) {
    stop("'k' must satisfy 0 <= k <= n.", call. = FALSE)
  }
  if (length(unique(conc)) < 2L) {
    stop(
      "At least two distinct concentrations are required to estimate a ",
      "threshold.",
      call. = FALSE
    )
  }
  gamma <- 1 / as.numeric(m)
  x <- log10(conc)

  neg_ll <- function(par) {
    mu <- par[1L]
    log_slope <- par[2L]
    slope <- exp(log_slope)
    p <- gamma + (1 - gamma) * stats::plogis(slope * (x - mu))
    p <- pmin(pmax(p, 1e-12), 1 - 1e-12)
    -sum(k * log(p) + (n - k) * log(1 - p)) + 0.5 * lambda * (log_slope^2)
  }

  opt <- stats::optim(
    par = c(mean(x), log(2)),
    fn = neg_ll,
    method = "BFGS",
    hessian = TRUE
  )
  mu_hat <- opt$par[1L]
  log_slope_hat <- opt$par[2L]
  slope_hat <- exp(log_slope_hat)

  if (opt$convergence != 0L) {
    warning("optim() did not converge: ", opt$message, call. = FALSE)
  }
  if (mu_hat < min(x) || mu_hat > max(x)) {
    warning(
      "Estimated threshold lies outside the tested concentration range; ",
      "it is an extrapolation.",
      call. = FALSE
    )
  }
  # A singular Hessian gives no covariance; the band is then undefined (NA).
  h_mat <- opt$hessian
  if (all(is.finite(h_mat)) && rcond(h_mat) > .Machine$double.eps) {
    cov_mat <- solve(h_mat)
  } else {
    warning(
      "Hessian is singular or non-finite; confidence band is NA.",
      call. = FALSE
    )
    cov_mat <- matrix(NA_real_, 2L, 2L)
  }

  x_grid <- seq(min(x), max(x), length.out = as.integer(n_grid))
  eta <- slope_hat * (x_grid - mu_hat)
  # Gradient of eta = exp(log_slope) * (x_grid - mu) w.r.t. (mu, log_slope):
  d_mu <- -slope_hat
  d_ls <- eta
  var_eta <- pmax(
    0,
    (d_mu^2) *
      cov_mat[1L, 1L] +
      2 * d_mu * d_ls * cov_mat[1L, 2L] +
      (d_ls^2) * cov_mat[2L, 2L]
  )
  se_eta <- sqrt(var_eta)

  z_975 <- stats::qnorm(0.975)
  y_hat <- gamma + (1 - gamma) * stats::plogis(eta)
  y_lo <- gamma + (1 - gamma) * stats::plogis(eta - z_975 * se_eta)
  y_hi <- gamma + (1 - gamma) * stats::plogis(eta + z_975 * se_eta)

  ec50 <- 10^mu_hat

  list(
    curve = data.frame(
      x = 10^x_grid,
      y = y_hat,
      ymin = y_lo,
      ymax = y_hi,
      stringsAsFactors = FALSE
    ),
    mu = mu_hat,
    slope = slope_hat,
    ec50 = ec50,
    gamma = gamma,
    p_threshold = (1 + gamma) / 2
  )
}

unescape_xml <- function(x) {
  x <- gsub("&lt;", "<", x, fixed = TRUE)
  x <- gsub("&gt;", ">", x, fixed = TRUE)
  x <- gsub("&quot;", "\"", x, fixed = TRUE)
  x <- gsub("&apos;", "'", x, fixed = TRUE)
  gsub("&amp;", "&", x, fixed = TRUE)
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

read_xlsx_base <- function(path, sheet = 1L) {
  if (!file.exists(path)) {
    stop("File does not exist: ", path, call. = FALSE)
  }
  tmp <- tempfile("xlsx_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  utils::unzip(path, exdir = tmp)

  shared <- character(0)
  ss_file <- file.path(tmp, "xl", "sharedStrings.xml")
  if (file.exists(ss_file)) {
    ss_xml <- paste(
      readLines(ss_file, warn = FALSE, encoding = "UTF-8"),
      collapse = ""
    )
    si_matches <- regmatches(
      ss_xml,
      gregexpr("<si(?:\\s[^>]*)?>[\\s\\S]*?</si>", ss_xml, perl = TRUE)
    )[[1L]]
    shared <- vapply(
      si_matches,
      function(si) {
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

  col_to_int <- function(col_str) {
    chars <- utf8ToInt(col_str) - 64L
    as.integer(sum(chars * (26^rev(seq_along(chars) - 1L))))
  }

  parsed_rows <- lapply(rows_xml, function(r_xml) {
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
  })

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

prepare_ion_intensities_df <- function(
  input_ions,
  min_width,
  min_area_ion
) {
  raw_ions <- if (is.data.frame(input_ions)) {
    as.data.frame(input_ions, stringsAsFactors = FALSE)
  } else {
    data.table::fread(input_ions, data.table = FALSE)
  }

  area_cols <- grepv(":area", names(raw_ions), fixed = TRUE)
  if (length(area_cols) == 0L) {
    return(data.frame(
      fraction = integer(0),
      id_ion = integer(0),
      intensity_ion = numeric(0),
      stringsAsFactors = FALSE
    ))
  }

  keep_cols <- unique(c(
    intersect(c("id", "rt", "mz"), names(raw_ions)),
    area_cols
  ))
  sub_ions <- unique(raw_ions[, keep_cols, drop = FALSE])

  has_m_tag <- grepl("_M_[0-9]+", area_cols)
  if (!all(has_m_tag)) {
    stop(
      "Cannot read a fraction number from area column(s): ",
      paste(area_cols[!has_m_tag], collapse = ", "),
      ". Expected '_M_<n>' in the sample file name.",
      call. = FALSE
    )
  }
  frac_nums <- as.integer(sub("^.*_M_([0-9]+).*$", "\\1", area_cols))
  # MZmine does not write area columns in fraction order; `min_width` runs
  # must be counted over adjacent fractions.
  frac_ord <- order(frac_nums)
  area_cols <- area_cols[frac_ord]
  frac_nums <- frac_nums[frac_ord]

  n_ions <- nrow(sub_ions)
  n_fracs <- length(area_cols)
  val_mat <- as.matrix(sub_ions[, area_cols, drop = FALSE])
  storage.mode(val_mat) <- "double"

  keep_mask <- matrix(FALSE, nrow = n_ions, ncol = n_fracs)
  for (i in seq_len(n_ions)) {
    row_v <- val_mat[i, ]
    rle_v <- rle(!is.na(row_v))
    run_counts <- rep(rle_v$lengths * rle_v$values, rle_v$lengths)
    keep_mask[i, ] <- (run_counts >= min_width) &
      !is.na(row_v) &
      (row_v >= min_area_ion)
  }

  which_idx <- which(keep_mask, arr.ind = TRUE)
  if (nrow(which_idx) == 0L) {
    return(data.frame(
      fraction = integer(0),
      id_ion = integer(0),
      intensity_ion = numeric(0),
      stringsAsFactors = FALSE
    ))
  }

  vals <- val_mat[keep_mask]

  out <- data.frame(
    fraction = frac_nums[which_idx[, 2L]],
    id_ion = sub_ions$id[which_idx[, 1L]],
    intensity_ion = vals,
    stringsAsFactors = FALSE
  )
  out <- unique(out)
  out[order(out$fraction), , drop = FALSE]
}

prepare_taste_intensities_df <- function(
  input_tastes,
  min_jury,
  imputation_factor,
  complete_grid = FALSE,
  normalize_panelists = FALSE
) {
  raw_tastes <- load_dataset_or_file(input_tastes, "profiles")
  prof <- load_consistent_profiles(
    raw_tastes,
    min_jury = min_jury,
    normalize_panelists = normalize_panelists
  )
  if (nrow(prof) == 0L) {
    return(data.frame(
      fraction = integer(0),
      id_taste = character(0),
      intensity_taste = numeric(0),
      stringsAsFactors = FALSE
    ))
  }

  val <- as.numeric(prof$value)
  val[val == 0] <- NA_real_
  min_v <- min(val, na.rm = TRUE)
  baseline_v <- imputation_factor * min_v
  val[is.na(val)] <- baseline_v
  prof$value <- val

  frac_taste_key <- paste(prof$fraction, prof$taste, sep = "\r")
  sum_val <- stats::ave(prof$value, frac_taste_key, FUN = sum)
  out <- unique(data.frame(
    fraction = as.integer(gsub("fraction_", "", prof$fraction, fixed = TRUE)),
    id_taste = as.character(prof$taste),
    intensity_taste = as.numeric(sum_val),
    n_raters = as.numeric(stats::ave(
      seq_along(prof$jury),
      frac_taste_key,
      FUN = function(i) length(unique(prof$jury[i]))
    )),
    stringsAsFactors = FALSE
  ))

  if (complete_grid) {
    # A juror who tasted a fraction but did not name a descriptor rated it 0,
    # imputed to baseline_v like any other zero rating.
    jury_frac <- unique(raw_tastes[, c("fraction", "jury"), drop = FALSE])
    n_tasters <- table(as.integer(
      gsub("fraction_", "", jury_frac$fraction, fixed = TRUE)
    ))
    grid_df <- expand.grid(
      fraction = sort(unique(out$fraction)),
      id_taste = unique(out$id_taste),
      KEEP.OUT.ATTRS = FALSE,
      stringsAsFactors = FALSE
    )
    out <- merge(
      grid_df,
      out,
      by = c("fraction", "id_taste"),
      all.x = TRUE,
      sort = FALSE
    )
    out$intensity_taste[is.na(out$intensity_taste)] <- 0
    out$n_raters[is.na(out$n_raters)] <- 0
    n_f <- as.numeric(n_tasters[as.character(out$fraction)])
    out$intensity_taste <- out$intensity_taste +
      pmax(0, n_f - out$n_raters) * baseline_v
  }
  out$n_raters <- NULL

  out <- out[order(out$fraction), , drop = FALSE]
  rownames(out) <- NULL
  out
}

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
  do.call(rbind, parts)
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

recode_jury_ids <- function(x) {
  sprintf("jury_%02d", match(x, sort(unique(x))))
}

load_confident_candidates <- function(
  annotation_path,
  mode,
  min_confidence,
  as_df = FALSE
) {
  ann_dt <- data.table::fread(annotation_path)
  ann_dt[, mode := mode]
  best_cand <- .cascade_keep_best_candidates(ann_dt)
  best_cand[, `:=`(
    species = "Swertia chirayita",
    feature_id = as.numeric(feature_id)
  )]
  out <- .cascade_make_confident(best_cand, score = min_confidence)
  if (as_df) {
    as.data.frame(out, stringsAsFactors = FALSE)
  } else {
    out
  }
}
