# ===============================================================
# 00_setup.R — Project environment setup
# Dance Mood Replication Project
# Last updated: 2026-03-01
# ===============================================================

options(stringsAsFactors = FALSE)
set.seed(2025)
options(dplyr.width = Inf)
options(tibble.print_max = 50, tibble.print_min = 5)

suppressPackageStartupMessages({
  library(tidyverse)
  library(lubridate)
  library(janitor)
  library(here)
  library(psych)
  library(broom)
})

# ---- Data source toggle ----
# Set TRUE to use deidentified data (safe for GitHub / sharing).
# Set FALSE to use raw Salesforce exports (requires data/ folder with PII).
USE_DEID <- TRUE

# ---- Global paths ----
data_dir    <- here("data")            # Raw PII files (gitignored)
deid_dir    <- here("data_deid")       # Deidentified files (safe to share)
scripts_dir <- here("scripts")
outputs_dir <- here("outputs")
figures_dir <- here("Figures")

for (d in c(outputs_dir, figures_dir)) {
  if (!dir.exists(d)) dir.create(d, recursive = TRUE)
}

# Reference date for study-day ↔ calendar-date conversion
# Day 1 = 2025-02-19 (earliest session in the dataset)
STUDY_REF_DATE <- ymd("2025-02-19")

if (USE_DEID) {
  message("📁 Data source: DEIDENTIFIED (data_deid/)")
  stopifnot(
    "data_deid/ directory not found. Download DEID files first." = dir.exists(deid_dir)
  )
} else {
  message("📁 Data source: RAW (data/)")
}

# ---- Helper functions ----
save_and_preview <- function(df, filename, n = 10) {
  outpath <- file.path(outputs_dir, filename)
  readr::write_csv(df, outpath)
  message("Saved → ", outpath, " (", nrow(df), " rows)")
  invisible(df)
}

safe_cor <- function(x, y) {
  if (length(unique(x)) < 2 || length(unique(y)) < 2) {
    return(tibble(r = NA_real_, p = NA_real_))
  }
  res <- suppressWarnings(cor.test(x, y))
  tibble(r = unname(res$estimate), p = res$p.value)
}

fisher_ci <- function(r, n, level = 0.95) {
  z  <- atanh(r)
  se <- 1 / sqrt(n - 3)
  zc <- qnorm(1 - (1 - level) / 2)
  c(lo = tanh(z - zc * se), hi = tanh(z + zc * se))
}

# Convert study day integer back to calendar date
study_day_to_date <- function(day_int) {
  STUDY_REF_DATE + as.integer(day_int) - 1L
}

message("\n✅ 00_setup.R complete. Packages loaded, paths set.\n")
