start <- Sys.time()

pkgload::load_all()

message("This program plots matrices before and after vocabulary curation.")
message("Authors: \n", "AR")
message("Contributors: \n", "...")

plot_matrices()

end <- Sys.time()

message("Script finished in ", format(end - start))
