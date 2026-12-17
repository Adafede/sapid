start <- Sys.time()

message("This program plots chasselas taste modulation.")
message("Authors: \n", "AR")

if (!requireNamespace("sapid", quietly = TRUE)) {
  stop("Package 'sapid' must be installed to run this script.", call. = FALSE)
}
# Current package defaults (Pratt signed-rank test, BH-adjusted). The
# published article used an unadjusted sign test; see
# reproduce_publication.R.
sapid::plot_chasselas_modulation()

end <- Sys.time()

message("Script finished in ", format(end - start))
