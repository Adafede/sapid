#' Plot classical vs. chemically informed tasting treemaps
#'
#' Compare relative taste descriptor proportions between the classical tasting
#' of the extract and the chemically informed tasting of its fractions using
#' side-by-side treemaps.
#'
#' @details
#' In the classical tasting a juror gives one intensity rating and any number
#' of free descriptors; the rating is shared equally between that juror's
#' descriptors. Free descriptors in `file_taste_raw` are harmonized with
#' [dictionary_specific] and [dictionary_generic] (with accent folding when
#' needed), and the color palette and shared legend span all descriptors
#' present in either panel. Clauses negated with standard French negation
#' keywords (`pas`, `sans`, `non`, `moins`, `ni`, `aucun`, `aucune`, `ne`,
#' `rien`, `jamais`) are dropped, and fallback to the uppercased raw text
#' applies only to entries without those keywords and with no dictionary
#' taste match. In the informed tasting the intensity of a
#' descriptor in a fraction is the mean rating per juror who tasted the
#' fraction, summed over fractions.
#'
#' The bundled [profiles] were rated on fractions presented at concentrations
#' proportional to their mass, so the ratings already carry the mass and are not
#' weighted by default. `mass_weighted = TRUE`, the published method, counts it
#' twice on these data; it is meant for fractions all tasted at the same
#' concentration. The dilution of `session_03` and the concentration of
#' `session_07` are not corrected.
#'
#' @concept EDAM:topic_3172 Metabolomics
#' @concept EDAM:topic_0092 Data visualisation
#' @concept EDAM:operation_2942 Treemap visualisation
#' @concept EDAM:operation_0337 Visualisation
#' @param file_fractions_mass Optional path or `data.frame` of fraction masses
#'   (defaults to built-in [fractions]), used with `mass_weighted = TRUE`.
#' @param file_taste_raw Optional path or `data.frame` of concentration AFC data
#'   (defaults to built-in [concentration_afc]).
#' @param file_taste_informed Optional path or `data.frame` of fraction sensory
#'   profiles (defaults to built-in [profiles]).
#' @param output Output PDF file path.
#' @param raw_concentration Extract concentration in mg/L whose free
#'   descriptors form the classical tasting panel (default `3.10`).
#' @param min_panelists Minimum number of distinct jurors required to retain a
#'   harmonized taste descriptor (default `2`).
#' @param normalize_panelists Logical; if `TRUE` (default), apply RMS juror
#'   scaling before averaging.
#' @param mass_weighted Logical; if `TRUE`, weight each fraction by its mass
#'   (default `FALSE`).
#'
#' @return Output file path (`output`).
#' @export
#' @examples
#' \donttest{
#' out <- tempfile(fileext = ".pdf")
#' plot_informed_tasting(output = out)
#' }
plot_informed_tasting <- function(
  file_fractions_mass = NULL,
  file_taste_raw = NULL,
  file_taste_informed = NULL,
  output = "./data/figures/figure_chemically_informed_tasting.pdf",
  min_panelists = 2,
  normalize_panelists = TRUE,
  raw_concentration = 3.10,
  mass_weighted = FALSE
) {
  plot_data <- prepare_informed_tasting_plot_data(
    file_fractions_mass = file_fractions_mass,
    file_taste_raw = file_taste_raw,
    file_taste_informed = file_taste_informed,
    min_panelists = min_panelists,
    normalize_panelists = normalize_panelists,
    raw_concentration = raw_concentration,
    mass_weighted = mass_weighted
  )

  build_treemap_panel <- function(df, title, grow = FALSE, show_guide = TRUE) {
    df$value <- df$value * 100
    df$taste <- fct_reorder_base(df$taste, df$value, desc = TRUE)
    df$label <- sprintf("%0.1f%%", df$value)

    df |>
      ggplot2::ggplot(
        mapping = ggplot2::aes(area = value, fill = taste, label = label)
      ) +
      treemapify::geom_treemap(show.legend = show_guide) +
      treemapify::geom_treemap_text(
        place = "centre",
        grow = grow,
        reflow = grow
      ) +
      ggplot2::scale_fill_manual(
        values = plot_data$colors,
        limits = names(plot_data$colors),
        drop = FALSE,
        na.value = "#777777",
        guide = if (show_guide) "legend" else "none"
      ) +
      ggplot2::labs(title = title, fill = "Taste") +
      ggplot2::theme_void() +
      ggplot2::theme(
        legend.text = ggplot2::element_text(color = "#767676"),
        text = ggplot2::element_text(
          face = "bold",
          color = "#767676",
          size = 16
        ),
        plot.margin = ggplot2::margin(8, 8, 8, 8)
      )
  }

  plot_raw <- build_treemap_panel(
    plot_data$taste_raw,
    "Classical tasting",
    grow = TRUE,
    show_guide = FALSE
  )
  plot_informed <- build_treemap_panel(
    plot_data$taste_informed,
    "Chemically informed tasting"
  )

  ensure_dir(dirname(output))
  ggpubr::ggarrange(
    plotlist = list(plot_raw, plot_informed),
    ncol = 2,
    legend = "bottom",
    common.legend = TRUE
  ) |>
    ggplot2::ggsave(
      filename = output,
      width = 10,
      height = 6
    )
  output
}

prepare_informed_tasting_plot_data <- function(
  file_fractions_mass = NULL,
  file_taste_raw = NULL,
  file_taste_informed = NULL,
  min_panelists = 2,
  normalize_panelists = TRUE,
  raw_concentration = 3.10,
  mass_weighted = FALSE
) {
  if (!is_scalar_int_ge(min_panelists, 1L)) {
    stop("'min_panelists' must be a single integer >= 1.", call. = FALSE)
  }
  if (!is_scalar_finite(raw_concentration) || raw_concentration <= 0) {
    stop(
      "'raw_concentration' must be a single positive finite number.",
      call. = FALSE
    )
  }
  raw_conc <- load_dataset_or_file(file_taste_raw, "concentration_afc")
  check_required_cols(
    raw_conc,
    c("concentration", "jury", "taste", "value"),
    "plot_informed_tasting()"
  )
  conc_num <- as_num(raw_conc$concentration)
  conc_sub <- raw_conc[
    !is.na(conc_num) & abs(conc_num - raw_concentration) < 1e-9,
    ,
    drop = FALSE
  ]
  if (nrow(conc_sub) == 0L) {
    stop(
      "No ratings at raw_concentration = ",
      raw_concentration,
      " mg/L.",
      call. = FALSE
    )
  }
  conc_sub$value <- as_num(conc_sub$value)
  if (any(!is.finite(conc_sub$value) | conc_sub$value < 0)) {
    stop(
      "plot_informed_tasting(): raw tasting values must be finite and non-negative.",
      call. = FALSE
    )
  }
  conc_sub <- harmonize_classical_tastes(conc_sub)
  conc_sub <- unique(conc_sub[, c("jury", "taste", "value"), drop = FALSE])
  conc_sub$value <- conc_sub$value /
    stats::ave(conc_sub$value, conc_sub$jury, FUN = length)
  taste_raw <- stats::aggregate(value ~ taste, data = conc_sub, FUN = sum)
  raw_total <- sum(taste_raw$value)
  if (!is.finite(raw_total) || raw_total <= 0) {
    stop(
      "plot_informed_tasting(): total raw tasting intensity must be positive.",
      call. = FALSE
    )
  }
  taste_raw$value <- taste_raw$value / raw_total

  prof_df <- load_dataset_or_file(file_taste_informed, "profiles")
  prof_filtered <- load_consistent_profiles(
    prof_df,
    min_jury = as.integer(min_panelists),
    normalize_panelists = normalize_panelists
  )
  if (nrow(prof_filtered) == 0L) {
    stop(
      "plot_informed_tasting(): no consistent sensory profiles remain.",
      call. = FALSE
    )
  }

  n_tasters <- count_tasters(prof_df)
  prof_filtered$value <- prof_filtered$value /
    as.numeric(n_tasters[as.character(prof_filtered$fraction)])

  if (mass_weighted) {
    prof_filtered <- weight_by_fraction_mass(prof_filtered, file_fractions_mass)
  }
  taste_informed <- stats::aggregate(
    value ~ taste,
    data = prof_filtered,
    FUN = sum
  )

  informed_total <- sum(taste_informed$value)
  if (!is.finite(informed_total) || informed_total <= 0) {
    stop(
      "plot_informed_tasting(): total informed tasting intensity must be positive.",
      call. = FALSE
    )
  }
  taste_informed$value <- taste_informed$value / informed_total
  taste_informed <- taste_informed[
    order(taste_informed$value, decreasing = TRUE),
    ,
    drop = FALSE
  ]
  rownames(taste_informed) <- NULL

  u_tastes <- unique(c(
    as.character(taste_informed$taste),
    as.character(taste_raw$taste)
  ))
  col <- stats::setNames(
    discrete_rainbow_14[pmin(seq_along(u_tastes), length(discrete_rainbow_14))],
    u_tastes
  )

  list(
    taste_raw = taste_raw,
    taste_informed = taste_informed,
    colors = col
  )
}

harmonize_classical_tastes <- function(conc_sub) {
  dict_spec <- load_dataset_or_file(NULL, "dictionary_specific")
  dict_gen <- load_dataset_or_file(NULL, "dictionary_generic")
  known_tastes <- unique(unlist(
    strsplit(
      gsub(
        "_(LOW|HIGH)\\b",
        "",
        c(
          as.character(dict_gen$translated_simple),
          as.character(dict_spec$translated_simple)
        )
      ),
      " +"
    )
  ))
  known_tastes <- known_tastes[!is.na(known_tastes) & nzchar(known_tastes)]

  fold_accents <- function(x) {
    chartr(
      "\u00c0\u00c2\u00c4\u00c7\u00c9\u00c8\u00ca\u00cb\u00ce\u00cf\u00d4\u00d6\u00d9\u00db\u00dc",
      "AAACEEEEIIOOUUU",
      toupper_utf8(x)
    )
  }
  neg_words <- c(
    "MOINS",
    "PAS",
    "SANS",
    "NON",
    "NI",
    "AUCUN",
    "AUCUNE",
    "NE",
    "RIEN",
    "JAMAIS"
  )
  neg_alt <- paste(neg_words, collapse = "|")
  neg_re <- paste0("(?<![[:alnum:]])(", neg_alt, ")(?![[:alnum:]])")
  dict_spec_fold <- dict_spec
  dict_spec_fold$original <- fold_accents(dict_spec_fold$original)
  dict_spec_fold$translated_simple[dict_spec_fold$original == "PAS DE VOL"] <-
    "PAS VOLUME"
  blank_neg <- (is.na(dict_spec_fold$translated_simple) |
    !nzchar(trimws(as.character(dict_spec_fold$translated_simple)))) &
    grepl(neg_re, dict_spec_fold$original, perl = TRUE)
  dict_spec_fold <- dict_spec_fold[!blank_neg, , drop = FALSE]
  dict_gen_fold <- dict_gen
  dict_gen_fold$original <- fold_accents(dict_gen_fold$original)
  dict_gen_compiled <- compile_harmonize_dict(dict_gen_fold, mode = "word")

  pre_neg_alt <- paste(
    setdiff(neg_words, c("AUCUN", "AUCUNE")),
    collapse = "|"
  )
  conj_re <- "(?<![[:alnum:]])(MAIS|PUIS|ET)(?![[:alnum:]])"
  punct_re <- "[,;:.]+"
  weak_re <- paste0(
    "/+|(?:[[:space:]_]+-+[[:space:]_]*|-+[[:space:]_]+)|",
    "-(?=(?:",
    pre_neg_alt,
    ")(?![[:alnum:]]))"
  )

  extract_tastes <- function(word_vec) {
    g <- apply_compiled_dict(dict_gen_compiled, paste(word_vec, collapse = " "))
    gt <- unlist(
      strsplit(gsub("_(LOW|HIGH)\\b", "", as.character(g)), " +")
    )
    gt[gt %in% known_tastes]
  }

  eval_clauses <- function(txt) {
    m <- gregexpr("\\((?:[^()]++|(?0))*\\)", txt, perl = TRUE)
    spans <- regmatches(txt, m)[[1L]]
    nested <- lapply(substr(spans, 2L, nchar(spans) - 1L), eval_clauses)
    if (length(spans)) {
      names(nested) <- sprintf("\x01%d\x02", seq_along(spans))
      regmatches(txt, m) <- list(names(nested))
    }

    st <- new.env(parent = emptyenv())
    st$had_neg <- FALSE
    st$saw_other <- FALSE
    st$saw_bare_aucun <- FALSE
    st$neg_open <- FALSE
    conj_clauses <- strsplit(txt, conj_re, perl = TRUE)[[1L]]
    tastes <- vector("list", length(conj_clauses))
    for (i in seq_along(conj_clauses)) {
      # A conjunction ends the scope of negation. A slash can carry
      # an unsatisfied negation forward to the next descriptor.
      st$neg_open <- FALSE
      st$cl_tastes <- character(0)
      st$can_pop <- FALSE
      st$at_punct_break <- FALSE
      punct_clauses <- strsplit(conj_clauses[[i]], punct_re, perl = TRUE)[[1L]]
      for (s_idx in seq_along(punct_clauses)) {
        if (s_idx > 1L) {
          st$at_punct_break <- TRUE
        }
        parts <- strsplit(punct_clauses[[s_idx]], weak_re, perl = TRUE)[[1L]]
        for (j in seq_along(parts)) {
          eval_taste_segment(
            st,
            parts[[j]],
            nested,
            j == length(parts),
            neg_words,
            extract_tastes
          )
        }
      }
      tastes[[i]] <- st$cl_tastes
    }
    list(
      tastes = unlist(tastes, use.names = FALSE),
      had_neg = st$had_neg,
      bare_aucun = st$saw_bare_aucun && !st$saw_other,
      neg_open = st$neg_open
    )
  }

  raw_up <- trimws(toupper_utf8(conc_sub$taste))
  raw_folded <- fold_accents(raw_up)
  raw_had_neg <- grepl(neg_re, raw_folded, perl = TRUE)
  s1 <- harmonize_terms(dict_spec_fold, raw_folded)
  s1 <- gsub("_(LOW|HIGH)\\b", "", as.character(s1))

  rows <- lapply(seq_len(nrow(conc_sub)), function(i) {
    raw_tok <- raw_up[[i]]
    spec_val <- s1[[i]]
    if (is.na(spec_val) || !nzchar(trimws(spec_val))) {
      return(NULL)
    }
    spec_val <- gsub("[\x01\x02]", " ", spec_val)
    spec_val <- gsub(
      "(?<=[[:alnum:]])(?:\\((?:E|S|ES|NE|NES)\\))+(?![[:alnum:]])",
      "",
      spec_val,
      perl = TRUE
    )
    ev <- eval_clauses(spec_val)
    hits <- unique(ev$tastes)
    if (length(hits) == 0L) {
      if (ev$had_neg || raw_had_neg[[i]]) {
        return(NULL)
      }
      g_raw <- apply_compiled_dict(dict_gen_compiled, spec_val)
      if (is.na(g_raw) || !nzchar(trimws(gsub("[^[:alnum:]]+", " ", g_raw)))) {
        return(NULL)
      }
      hits <- raw_tok
    }
    out_i <- conc_sub[rep.int(i, length(hits)), , drop = FALSE]
    out_i$taste <- hits
    out_i
  })
  res <- do.call(rbind, rows)
  if (is.null(res) || nrow(res) == 0L) {
    stop(
      "plot_informed_tasting(): no harmonized raw tasting descriptors remain.",
      call. = FALSE
    )
  }
  res
}

eval_taste_segment <- function(
  st,
  text,
  nested,
  last,
  neg_words,
  extract_tastes
) {
  separated <- gsub("(\x01\\d+\x02)", " \\1 ", text, perl = TRUE)
  words <- trimws(gsub("[^[:alnum:]\x01\x02]+", " ", separated))
  toks <- strsplit(words, " +")[[1L]]
  if (!length(toks)) {
    return(invisible(NULL))
  }
  st$in_neg <- st$neg_open && !st$at_punct_break
  st$neg_satisfied <- FALSE
  st$had_word <- FALSE
  # Match a phrase as a unit so multi-word dictionary entries survive.
  special <- which(toks %in% c(neg_words, names(nested)))
  start <- 1L
  for (j in c(special, length(toks) + 1L)) {
    if (j > start) {
      st$saw_other <- TRUE
      hits <- extract_tastes(toks[start:(j - 1L)])
      st$can_pop <- !st$in_neg && length(hits) > 0L
      if (st$in_neg) {
        st$neg_satisfied <- st$neg_satisfied || length(hits) > 0L
      } else {
        st$had_word <- TRUE
        st$cl_tastes <- c(st$cl_tastes, hits)
      }
      st$at_punct_break <- FALSE
    }
    if (j > length(toks)) {
      break
    }
    start <- j + 1L
    tk <- toks[[j]]
    sub <- nested[[tk]]
    if (!is.null(sub) && (st$in_neg || !sub$bare_aucun)) {
      merge_taste_parenthesis(st, sub)
      st$at_punct_break <- FALSE
      next
    }

    st$had_neg <- TRUE
    # A trailing "aucun" cancels the preceding taste. Parentheses
    # containing only qualifiers do not interrupt that relationship.
    aucun <- !st$in_neg && (!is.null(sub) || tk %in% c("AUCUN", "AUCUNE"))
    bare <- aucun &&
      all(vapply(
        toks[seq_along(toks) > j],
        function(tok) {
          item <- nested[[tok]]
          !is.null(item) && !length(item$tastes) && !item$had_neg
        },
        logical(1L)
      ))
    pop <- st$can_pop &&
      (bare || !is.null(sub)) &&
      (!st$at_punct_break || (last && bare))
    st$can_pop <- FALSE
    st$at_punct_break <- FALSE
    if (pop) {
      st$saw_other <- TRUE
      st$cl_tastes <- st$cl_tastes[-length(st$cl_tastes)]
      if (is.null(sub)) {
        break
      }
    } else if (bare && st$had_word) {
      st$saw_other <- TRUE
      break
    } else {
      st$in_neg <- TRUE
      st$neg_satisfied <- FALSE
      if (bare && !st$saw_other) {
        st$saw_bare_aucun <- TRUE
        break
      }
      st$saw_other <- TRUE
      st$had_word <- FALSE
    }
  }
  st$neg_open <- st$in_neg && !st$neg_satisfied
}

merge_taste_parenthesis <- function(st, sub) {
  st$had_neg <- st$had_neg || sub$had_neg
  if (st$in_neg) {
    st$can_pop <- FALSE
    if (!st$saw_bare_aucun || length(sub$tastes) || sub$had_neg) {
      st$saw_other <- TRUE
    }
    st$neg_satisfied <- !sub$neg_open &&
      (st$neg_satisfied || length(sub$tastes) > 0L)
  } else {
    st$saw_other <- TRUE
    if (length(sub$tastes) > 0L) {
      st$cl_tastes <- c(st$cl_tastes, sub$tastes)
      st$can_pop <- !sub$had_neg
      st$had_word <- FALSE
    } else if (sub$had_neg || st$at_punct_break) {
      st$can_pop <- FALSE
      st$had_word <- FALSE
    }
    if (sub$neg_open) {
      st$can_pop <- FALSE
      st$had_word <- FALSE
      st$in_neg <- TRUE
      st$neg_satisfied <- FALSE
    }
  }
}

weight_by_fraction_mass <- function(profiles_df, file_fractions_mass) {
  masses <- load_dataset_or_file(file_fractions_mass, "fractions")
  check_required_cols(masses, c("label", "mass"), "plot_informed_tasting()")
  if (nrow(masses) == 0L) {
    stop(
      "plot_informed_tasting(): fraction mass table is empty.",
      call. = FALSE
    )
  }
  mass <- as_num(masses$mass)
  if (any(!is.finite(mass) | mass < 0)) {
    stop(
      "plot_informed_tasting(): fraction masses must be finite and non-negative.",
      call. = FALSE
    )
  }
  fraction <- sub("M_", "fraction_", as.character(masses$label), fixed = TRUE)
  weights <- mass[match(profiles_df$fraction, fraction)]
  no_mass <- unique(profiles_df$fraction[is.na(weights)])
  if (length(no_mass) > 0L) {
    warning(
      "No mass for fraction(s) ",
      paste(no_mass, collapse = ", "),
      "; excluded from the informed tasting.",
      call. = FALSE
    )
  }
  if (all(is.na(weights))) {
    stop(
      "plot_informed_tasting(): no fractions matched mass table.",
      call. = FALSE
    )
  }
  profiles_df$value <- profiles_df$value * weights
  profiles_df[!is.na(weights), , drop = FALSE]
}
