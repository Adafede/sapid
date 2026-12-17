start <- Sys.time()

message("This program clusters proton NMR spectra.")
message("Authors: \n", "AR")

if (!requireNamespace("sapid", quietly = TRUE)) {
  stop("Package 'sapid' must be installed to run this script.", call. = FALSE)
}
# Current package defaults (Euclidean distance). The published article used
# Canberra distance; see reproduce_publication.R.
sapid::cluster_nmr()

end <- Sys.time()

message("Script finished in ", format(end - start))
