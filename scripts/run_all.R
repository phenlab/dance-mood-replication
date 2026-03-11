# ===============================================================
# run_all.R — Master pipeline runner
# Sources all scripts in order. Run this to reproduce everything.
#
# Usage (from RStudio with project open):
#   source("scripts/run_all.R")
#
# Or from the R console:
#   setwd("/path/to/Dance_Mood_Replication")
#   source("scripts/run_all.R")
# ===============================================================

cat("\n")
cat("╔══════════════════════════════════════════════════════════════╗\n")
cat("║  Dance Mood Replication — Full Pipeline                     ║\n")
cat("║  Manuscript: Frontiers in Psychology MS 1719704              ║\n")
cat("╚══════════════════════════════════════════════════════════════╝\n")
cat("Started:", format(Sys.time()), "\n\n")

SRC <- file.path(here::here(), "scripts")

run_step <- function(script_name) {
  path <- file.path(SRC, script_name)
  if (!file.exists(path)) stop("Missing script: ", path, call. = FALSE)
  source(path, local = FALSE)  # source into global env
}

run_step("00_setup.R")
run_step("01_load_data.R")
run_step("02_score_panas_c.R")
run_step("03_prepare_analytic_data.R")
run_step("04_descriptives.R")
run_step("05_figures_revised.R")
run_step("06_validate.R")
run_step("07_multilevel_models.R")
run_step("08_tobit_models.R")

cat("\n")
cat("╔══════════════════════════════════════════════════════════════╗\n")
cat("║  Pipeline complete!                                         ║\n")
cat("╚══════════════════════════════════════════════════════════════╝\n")
cat("Finished:", format(Sys.time()), "\n")
cat("Outputs:  ", here::here("outputs"), "\n")
cat("Figures:  ", here::here("Figures"), "\n")
cat("Val log:  ", here::here("outputs", "validation_log.txt"), "\n\n")
