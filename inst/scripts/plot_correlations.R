start <- Sys.time()

message("This program plots correlations.")
message("Authors: \n", "AR")

if (!requireNamespace("sapid", quietly = TRUE)) {
  stop("Package 'sapid' must be installed to run this script.", call. = FALSE)
}
# Screens correlations (per-window BH p < 0.05); with the default Greiner
# transform, `min_corr = 0.95` corresponds to Kendall tau > 0.798.
sapid::plot_correlations()

end <- Sys.time()

message("Script finished in ", format(end - start))
