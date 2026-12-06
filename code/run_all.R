# =============================================================================
# run_all.R
# Runs the three steps of the pipeline in order, each in a fresh R process (as they were run for the paper). From the repository root:
#   Rscript code/run_all.R
# =============================================================================
if (!file.exists(file.path("code", "paths.R"))) stop("Run this script from the repository root:  Rscript code/run_all.R")
rscript <- file.path(R.home("bin"), "Rscript")
steps <- c("01_harmonise_prices.R", "02_harmonise_conflict_economy.R", "03_conflict_economy_analysis.R")
for (s in steps) {
  message("==== ", s, " ====")
  status <- system2(rscript, file.path("code", s))
  if (!identical(status, 0L)) stop(s, " stopped with status ", status, "; see the messages above.")
}
message("Pipeline finished: outputs are in outputs/.")
