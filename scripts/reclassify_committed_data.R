#!/usr/bin/env Rscript
# scripts/reclassify_committed_data.R
#
# In an edjobs pin PR whose new version changes the classifier (or anything else the history files are built with),
# brings the committed data in line with it, so the pin ships with its data (test-weekly-data-quality.R fails until
# every committed bucket equals what the pinned classifier gives its title). The logic is edjobs
# reclassify_committed_data() (2026-12-09; the same in every state): the previous pin must reproduce the committed
# files (guard), then the pinned edjobs rebuilds them with scripts/rebuild_history_from_archive.R and it reports what
# moved, including every archived title whose bucket moves when an edjobs checkout is at ../edjobs.
#
# Usage (repo root, EDJOBS_VERSION already bumped, the new edjobs installed with pak):
#   Rscript scripts/reclassify_committed_data.R                 # dry run: report only
#   Rscript scripts/reclassify_committed_data.R --apply         # write, then refresh the duration spells
#   ... --base 0.150.0   the previous pin, if not origin/main's
#   ... --skip-guard     only if the guard's difference is understood and wanted
#   ... --edjobs <dir>   the edjobs checkout for the archived-title review (default ../edjobs)

suppressPackageStartupMessages(library(edjobs))
source("state_config.R")
spells <- c("scripts/generate_job_duration_spells.R", "scripts/generate_he_job_duration_spells.R",
            "scripts/build_posting_spells.R")
reclassify_committed_data(apply = script_flag("--apply"), base = script_arg("--base"),
                          skip_guard = script_flag("--skip-guard"), app_dir = current_state_config()$app_dir,
                          after_apply = spells[file.exists(spells)],
                          edjobs_dir = script_arg("--edjobs", "../edjobs"))
