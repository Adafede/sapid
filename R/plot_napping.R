#' Plot napping sensory map and descriptor projections
#'
#' Perform multifactorial sensory map analysis on napping coordinates and
#' associated descriptor word contingencies for a given session using
#' Procrustes Multiple Factor Analysis ([SensoMineR::pmfa()]), Multiple Factor
#' Analysis ([FactoMineR::MFA()]), Hierarchical Clustering on Principal
#' Components ([FactoMineR::HCPC()]), tablecloth plotting
#' ([SensoMineR::nappeplot()]), Individual Differences Scaling
#' ([SensoMineR::indscal()]), and Preference PLS ([FactoMineR::prefpls()]).
#'
#' @details
#' Following standard Napping + Ultra-Flash Profiling methodology (Pagès, 2005),
#' the 2D tablecloth coordinates of each panelist are analyzed as active
#' unstandardized continuous blocks (`type = "c"`), while the descriptor word
#' contingency table is projected as a supplementary scaled block
#' (`type = "s"`, `num.group.sup = n_coord_groups + 1L`); being supplementary,
#' it does not change the MFA axes. Hierarchical
#' clustering on principal components ([FactoMineR::HCPC()]) uses Ward's
#' minimum-variance criterion (`method = "ward"`) to avoid centroid reversals.
#'
#' @concept EDAM:topic_3370 Analytical chemistry
#' @concept EDAM:topic_2269 Statistics and probability
#' @concept EDAM:operation_3432 Clustering
#' @concept EDAM:operation_0337 Visualisation
#' @encoding UTF-8
#' @param input_coordinates Optional path or `data.frame` of napping coordinates
#'   (defaults to built-in [napping_coordinates]).
#' @param input_descriptors Optional path or `data.frame` of napping descriptors
#'   (defaults to built-in [napping_descriptors]).
#' @param sessions Integer session number to analyze (default `2`).
#' @param output Optional PDF file path to capture all diagnostic plots. When
#'   `NULL` in non-interactive sessions, plots are rendered to a temporary PDF
#'   device that is removed on exit so no stray `Rplots*.pdf` files are left
#'   in the working directory.
#' @param seed Optional non-negative integer seed applied around
#'   [SensoMineR::indscal()] for reproducible scaling; the caller's
#'   `.Random.seed` is restored on exit (default `1L`). Pass `NULL` to leave the
#'   RNG state untouched.
#'
#' @return Named list with elements `pmfa`, `mfa`, `hcpc`, and `indscal`
#'   (invisibly).
#' @export
#' @examples
#' \donttest{
#' out <- tempfile(fileext = ".pdf")
#' plot_napping(sessions = 2, output = out)
#' }
plot_napping <- function(
  input_coordinates = NULL,
  input_descriptors = NULL,
  sessions = 2,
  output = NULL,
  seed = 1L
) {
  if (!is.null(seed)) {
    if (!is_scalar_int_ge(seed, 0L)) {
      stop(
        "'seed' must be NULL or a single non-negative integer.",
        call. = FALSE
      )
    }
    seed <- as.integer(seed)
  }

  nap_data <- prepare_napping_data(
    input_coordinates = input_coordinates,
    input_descriptors = input_descriptors,
    sessions = sessions
  )
  df_coord <- nap_data$df_coord
  df_words_cleaned <- nap_data$df_words_cleaned
  nap_tot <- nap_data$nap_tot

  restore_dev <- configure_napping_device(output = output)
  on.exit(restore_dev(), add = TRUE)

  if (!is.null(seed)) {
    has_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    old_seed <- if (has_seed) {
      get(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
    } else {
      NULL
    }
    on.exit(
      {
        if (has_seed) {
          assign(".Random.seed", old_seed, envir = .GlobalEnv)
        } else if (
          exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
        ) {
          rm(".Random.seed", envir = .GlobalEnv)
        }
      },
      add = TRUE
    )
  }

  res_pmfa <- SensoMineR::pmfa(
    matrice = df_coord,
    matrice.illu = df_words_cleaned,
    graph.mfa = FALSE
  )

  n_coord_groups <- ncol(df_coord) / 2
  res_nap <- FactoMineR::MFA(
    base = nap_tot,
    group = c(rep(2, n_coord_groups), ncol(df_words_cleaned)),
    type = c(rep("c", n_coord_groups), "s"),
    num.group.sup = n_coord_groups + 1L,
    ncp = Inf,
    axes = c(1, 2)
  )

  res_hcpc <- FactoMineR::HCPC(
    res = res_nap,
    nb.clust = -1,
    consol = TRUE,
    iter.max = 100,
    metric = "euclidean",
    method = "ward",
    proba = 0.05
  )

  SensoMineR::nappeplot(
    donnee = df_coord,
    numr = 3,
    numc = 4
  )

  if (!is.null(seed)) {
    set.seed(seed)
  }
  res_indscal <- SensoMineR::indscal(
    matrice = df_coord,
    matrice.illu = df_words_cleaned,
    maxit = 100
  )

  FactoMineR::prefpls(
    donnee = cbind.data.frame(res_indscal$points, df_coord),
    choix = "ind"
  )

  FactoMineR::prefpls(
    donnee = cbind.data.frame(res_indscal$points, df_words_cleaned),
    choix = "var"
  )
  invisible(list(
    pmfa = res_pmfa,
    mfa = res_nap,
    hcpc = res_hcpc,
    indscal = res_indscal
  ))
}

configure_napping_device <- function(
  output = NULL,
  is_interactive = interactive()
) {
  if (!is.null(output)) {
    ensure_dir(dirname(output))
  }
  devs_before <- grDevices::dev.list()
  tmp_pdf <- NULL
  use_sink_pdf <- !is.null(output) || !isTRUE(is_interactive)
  old_dev_opt <- NULL
  old_par <- NULL
  if (use_sink_pdf) {
    old_dev_opt <- options(device = function(...) invisible(NULL))
  } else if (!is.null(devs_before)) {
    old_par <- graphics::par(no.readonly = TRUE)
  }
  restore <- function() {
    devs_now <- grDevices::dev.list()
    extra_devs <- rev(setdiff(devs_now, devs_before))
    for (d in extra_devs) {
      if (d %in% grDevices::dev.list()) {
        grDevices::dev.off(d)
      }
    }
    if (!is.null(tmp_pdf) && file.exists(tmp_pdf)) {
      unlink(tmp_pdf)
    }
    if (!is.null(old_par) && !is.null(grDevices::dev.list())) {
      graphics::par(old_par)
    }
    if (!is.null(old_dev_opt)) {
      options(old_dev_opt)
    }
  }
  if (!is.null(output)) {
    grDevices::pdf(file = output, width = 10, height = 8)
  } else if (!isTRUE(is_interactive)) {
    tmp_pdf <- tempfile(fileext = ".pdf")
    grDevices::pdf(file = tmp_pdf, width = 10, height = 8)
  }
  restore
}

prepare_napping_data <- function(
  input_coordinates = NULL,
  input_descriptors = NULL,
  sessions = 2
) {
  if (length(sessions) != 1L || is.na(sessions[1L])) {
    stop(
      "'sessions' must be a single session number, 'All', or 'session_XX'.",
      call. = FALSE
    )
  }
  session_tag <- if (
    is.character(sessions) && grepl("^session_", sessions[1L])
  ) {
    sessions[1L]
  } else if (identical(sessions, "All")) {
    "session_All"
  } else if (is_scalar_finite(sessions) && sessions == floor(sessions)) {
    sprintf("session_%02d", as.integer(sessions[1L]))
  } else {
    stop(
      "'sessions' must be a single session number, 'All', or 'session_XX'.",
      call. = FALSE
    )
  }

  raw_coord <- load_dataset_or_file(input_coordinates, "napping_coordinates")
  check_required_cols(raw_coord, c("fraction", "session"), "plot_napping()")
  df_coord <- raw_coord[raw_coord$session == session_tag, , drop = FALSE]
  if (nrow(df_coord) == 0L) {
    stop(
      "No coordinate rows found for session '",
      session_tag,
      "'.",
      call. = FALSE
    )
  }
  rownames(df_coord) <- strip_fraction_prefix(df_coord$fraction)
  df_coord$fraction <- NULL
  df_coord$session <- NULL

  raw_words <- load_dataset_or_file(input_descriptors, "napping_descriptors")
  check_required_cols(
    raw_words,
    c("fraction", "session", "jury", "taste_intermediate"),
    "plot_napping()"
  )
  table_words_prepared <- raw_words[
    raw_words$session == session_tag,
    ,
    drop = FALSE
  ]
  if (nrow(table_words_prepared) == 0L) {
    stop(
      "No descriptor rows found for session '",
      session_tag,
      "'.",
      call. = FALSE
    )
  }

  file_text_cleaned <- unique(
    table_words_prepared[,
      c("fraction", "session", "jury", "taste_intermediate"),
      drop = FALSE
    ]
  )
  file_text_cleaned$fraction <- strip_fraction_prefix(
    file_text_cleaned$fraction
  )

  words_cleaned <- FactoMineR::textual(
    tab = file_text_cleaned,
    maj.in.min = TRUE,
    sep.word = " ",
    num.text = 4,
    contingence.by = 1
  )
  df_words_cleaned <- data.frame(words_cleaned$cont.table)

  if (ncol(df_coord) %% 2L != 0L) {
    stop(
      "Napping coordinates must come in X/Y column pairs; got ",
      ncol(df_coord),
      " coordinate columns.",
      call. = FALSE
    )
  }
  pair_keep <- logical(ncol(df_coord))
  n_pairs <- ncol(df_coord) %/% 2L
  for (p in seq_len(n_pairs)) {
    c1 <- 2L * p - 1L
    c2 <- 2L * p
    has_1 <- !all(is.na(df_coord[[c1]]))
    has_2 <- !all(is.na(df_coord[[c2]]))
    if (has_1 != has_2) {
      stop(
        "Napping coordinates must come in X/Y column pairs; incomplete pair: ",
        names(df_coord)[c1],
        ", ",
        names(df_coord)[c2],
        ".",
        call. = FALSE
      )
    }
    if (has_1 && has_2) {
      pair_keep[c(c1, c2)] <- TRUE
    }
  }
  df_coord <- df_coord[, pair_keep, drop = FALSE]
  if (ncol(df_coord) == 0L) {
    stop(
      "No complete X/Y coordinate pairs remain for session '",
      session_tag,
      "'.",
      call. = FALSE
    )
  }

  df_words_cleaned <- df_words_cleaned[,
    colSums(df_words_cleaned) != 0,
    drop = FALSE
  ]

  if (nrow(df_coord) != nrow(df_words_cleaned)) {
    stop(
      "Coordinate and descriptor tables have differing number of rows.",
      call. = FALSE
    )
  }
  if (!setequal(rownames(df_coord), rownames(df_words_cleaned))) {
    stop(
      "Coordinate and descriptor tables have mismatched row names.",
      call. = FALSE
    )
  }
  df_words_cleaned <- df_words_cleaned[rownames(df_coord), , drop = FALSE]

  list(
    df_coord = df_coord,
    df_words_cleaned = df_words_cleaned,
    nap_tot = cbind(df_coord, df_words_cleaned)
  )
}
