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
