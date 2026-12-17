start <- Sys.time()

message("This program calculates ion/taste intensities correlations.")
message("Authors: \n", "AR")

if (!requireNamespace("sapid", quietly = TRUE)) {
  stop("Package 'sapid' must be installed to run this script.", call. = FALSE)
}
# Current package defaults (Kendall for every pair, per-window BH screen).
# The published article used a Shapiro-Wilk pretest choosing Pearson or
# Kendall; see reproduce_publication.R.
sapid::correlate_ion_taste_intensities()

end <- Sys.time()

message("Script finished in ", format(end - start))
