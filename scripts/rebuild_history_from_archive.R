#!/usr/bin/env Rscript
# scripts/rebuild_history_from_archive.R
#
# Rebuilds all eleven committed K-12 and higher-ed history files from the raw archives with this state's own
# archive readers (scripts/rebuild_k12_history_from_archive.R, scripts/rebuild_he_history_from_archive.R: OPI rule,
# district crosswalk, name corrections), through edjobs rebuild_history_main() (2026-12-09). The same entry every
# state has, so edjobs reclassify_committed_data() (scripts/reclassify_committed_data.R) runs it in a child process.
#
#   Rscript scripts/rebuild_history_from_archive.R               # rebuild and print row counts
#   Rscript scripts/rebuild_history_from_archive.R --write       # overwrite the committed files
#   Rscript scripts/rebuild_history_from_archive.R --rds <path>  # save the rebuilt tables for another process
#
# Raw archives are never modified. Run from the repo root.

suppressPackageStartupMessages({ library(dplyr); library(edjobs) })
source("state_config.R")
for (f in c("k12_he_classification.R", "opi_reconcile.R", "history_accumulator.R",
            "scripts/rebuild_k12_history_from_archive.R", "scripts/rebuild_he_history_from_archive.R")) source(f)

rebuild_history_main(function() committed_history_files(rebuild_k12_history_from_archive(), rebuild_he_history_from_archive()),
                     app_dir = current_state_config()$app_dir)
