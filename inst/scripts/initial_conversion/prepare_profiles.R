start <- Sys.time()

message("This program prepares flash profiles results.")
message("Authors: \n", "AR")

if (!requireNamespace("sapid", quietly = TRUE)) {
  stop("Package 'sapid' must be installed to run this script.", call. = FALSE)
}
args <- commandArgs(trailingOnly = TRUE)
input_dir <- if (length(args) >= 1L && nzchar(args[1L])) {
  args[1L]
} else {
  Sys.getenv("SAPID_RAW_DIR", "")
}
if (!nzchar(input_dir)) {
  stop(
    "Provide raw sessions directory via CLI argument or SAPID_RAW_DIR.",
    call. = FALSE
  )
}
sapid::prepare_profiles(input_dir = input_dir)

end <- Sys.time()

message("Script finished in ", format(end - start))
