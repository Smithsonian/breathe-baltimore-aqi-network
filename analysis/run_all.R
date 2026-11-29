#' ===========================================================================
#' RUN THE FULL WORKFLOW FROM THE REPOSITORY ROOT
#'   Rscript analysis/run_all.R           restricted inputs -> all outputs
#'   Rscript analysis/run_all.R figures   archived outputs -> figures and tables
#' ===========================================================================

args <- commandArgs(trailingOnly = TRUE)
run <- function(f) { message(format(Sys.time(), "%H:%M:%S"), "  ", f); source(f, local = new.env()) }

if (!length(args) || args[1] != "figures") {
  run("analysis/01_calibration.R")       # co-location data, calibration models, validation
  run("analysis/02_site_days.R")         # sensor QC, hourly calibration, site-day datasets
  run("analysis/03_models.R")            # SVI and HOLC models, sensitivity analyses
  run("analysis/04_results_tables.R")    # results tables
  full_run <- TRUE
}
run("analysis/05_figures.R")             # Figs. 3-5, Supplementary Figs. 1, 2, 6-9
run("analysis/07_purpleair_context.R")   # Supplementary Figs. 4-5 (needs the PurpleAir files in DATA_DIR)
system2("python3", "analysis/06_tables_docx.py")   # Supplementary Data Tables 3-11 (.docx)
if (exists("full_run")) writeLines(capture.output(sessionInfo()), "analysis/sessionInfo.txt")   # software versions of the full run
