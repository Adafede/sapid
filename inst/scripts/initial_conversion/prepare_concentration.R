start <- Sys.time()

message("This program prepares working concentration determination.")
message("Authors: \n", "AR")

if (!requireNamespace("sapid", quietly = TRUE)) {
  stop("Package 'sapid' must be installed to run this script.", call. = FALSE)
}
args <- commandArgs(trailingOnly = TRUE)
input_xlsx <- if (length(args) >= 1L && nzchar(args[1L])) {
  args[1L]
} else {
  Sys.getenv("SAPID_CONCENTRATION_XLSX", "")
}
if (!nzchar(input_xlsx)) {
  stop(
    "Provide concentration .xlsx path via CLI argument or SAPID_CONCENTRATION_XLSX.",
    call. = FALSE
  )
}
sapid::prepare_concentration(input_xlsx = input_xlsx)

end <- Sys.time()

message("Script finished in ", format(end - start))
