#!/usr/bin/env Rscript
# scripts/generate_he_job_duration_spells.R
#
# Refreshes he_job_duration_spells.csv (the higher-ed Vacancy Spells tab) in the app folder from facultydata.csv,
# each institution's IPEDS unit id from salarymap.csv. The logic is edjobs write_job_duration_spells() (2026-12-09).
# The weekly run calls this script after the pipeline. Run from the repo root.

suppressPackageStartupMessages(library(edjobs))
source("state_config.R")
write_job_duration_spells(current_state_config()$app_dir, segments = "he")
