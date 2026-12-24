start <- Sys.time()

message(
  "This program reruns the analyses whose package defaults differ from ",
  "the methods described in the published article."
)
message("Authors: \n", "AR")

if (!requireNamespace("sapid", quietly = TRUE)) {
  stop("Package 'sapid' must be installed to run this script.", call. = FALSE)
}

# Requires the raw study data under ./data (not distributed with the package).
#
# The settings below follow the article's methods section. Outputs are not
# expected to be identical to the published figures and counts: several bugs
# were fixed after publication (see NEWS.md), e.g. the `min_width` detection
# filter, fraction labels in `cluster_nmr()`, and the treatment of descriptors
# a juror did not name (`complete_grid`). Taste intensities are also means per
# juror, where the article summed over panels of 9 to 12 jurors.

# Article: clustering on square-root peak areas with Canberra distance.
# Package default: `dist_method = "euclidean"`. The excluded range is the one
# of the archived code; it covers only part of the DMSO signal and not water.
sapid::cluster_nmr(
  dist_method = "canberra",
  range_exclude_area = c(2.5, 2.6)
)

# Article: Shapiro-Wilk pretest choosing Pearson or Kendall, then BH.
# Package default: `correlation_method = "kendall"` (no pretest). The article
# does not state the BH family; `"window"` is the per-window screen.
sapid::correlate_ion_taste_intensities(
  correlation_method = "auto",
  fdr_scope = "window"
)

# Article: "p-value < 0.05 and correlation coefficient > 0.95". With the
# default `greiner_kendall = TRUE`, the 0.95 cut applies to sin(pi / 2 * tau)
# for Kendall rows, i.e. tau > 0.798 (see `?sapid::plot_correlations`).
sapid::plot_correlations()

# Article: unadjusted sign test.
# Package default: Pratt signed-rank test with BH adjustment.
sapid::plot_chasselas_modulation(test_method = "sign", p_adjust = "none")

# Article: ratings of the fractions weighted by their mass.
# Package default: `mass_weighted = FALSE`.
sapid::plot_informed_tasting(mass_weighted = TRUE)

end <- Sys.time()

message("Script finished in ", format(end - start))
