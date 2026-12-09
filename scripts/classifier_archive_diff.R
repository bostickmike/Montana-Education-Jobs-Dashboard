#!/usr/bin/env Rscript
# scripts/classifier_archive_diff.R
#
# The review for any change to the classifier: lists every title in the raw archives whose bucket moves between the
# pinned edjobs (v<EDJOBS_VERSION>, or --base <ref>) and an edjobs working tree (--edjobs, default ../edjobs). Read
# every line of the output: each move should be one you meant. The logic is edjobs classifier_archive_diff()
# (2026-12-09; the same in every state).
#
# Usage (state repo root):
#   Rscript scripts/classifier_archive_diff.R
#   Rscript scripts/classifier_archive_diff.R --edjobs ~/repos/Jobs_Dash_repos/edjobs --base v0.2.0
#   Rscript scripts/classifier_archive_diff.R --also ../Wyoming-Education-Jobs-Dashboard   # another state's archives too
#   Rscript scripts/classifier_archive_diff.R --also ../Wyoming-Education-Jobs-Dashboard --also ../Utah-Education-Jobs-Dashboard
#   Rscript scripts/classifier_archive_diff.R --out moves.csv

suppressPackageStartupMessages(library(edjobs))
classifier_archive_diff(edjobs_dir = script_arg("--edjobs", "../edjobs"), base = script_arg("--base"),
                        also = script_args("--also"), out = script_arg("--out"))
