#!/usr/bin/env Rscript
# scripts/generate_job_duration_spells.R
#
# Refreshes job_duration_spells.csv (the K-12 Vacancy Spells tab) in the app folder from k12jobanalysis.csv, each
# district's NCES LEAID from k12_district_registry.csv. The logic is edjobs write_job_duration_spells() (2026-12-09). The weekly run
# calls this script after the pipeline. Run from the repo root.

suppressPackageStartupMessages(library(edjobs))
source("state_config.R")
write_job_duration_spells(current_state_config()$app_dir, leaid_file = "k12_district_registry.csv", segments = "k12")
