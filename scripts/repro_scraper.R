# One-command repro for a single scraper, named the way the drift check names sources (a registry district or
# institution, or a written-out call):
#
#   Rscript scripts/repro_scraper.R "<source name>"
#   Rscript scripts/repro_scraper.R "<source name>" --save-text /tmp/page.txt
#
# Prints which fetch_* function the source resolves to and its fixtures, runs those fixture tests, then runs the
# scraper against the live site (the PR live check's path) and prints what it found; for innerText-based chromote
# scrapers it also saves the rendered page text in the form a fixture takes. The logic is edjobs repro_scraper()
# (2026-12-09); this script loads the state's scraper files first.

suppressMessages({ library(edjobs); library(chromote) })
setwd(here::here())
source("state_config.R")
for (f in current_state_config()$autofix$scraper_files) source(f)
source("drift_check.R")

args <- commandArgs(trailingOnly = TRUE)
if (length(args) == 0) stop('usage: Rscript scripts/repro_scraper.R "<source name>" [--save-text PATH]')
repro_scraper(args[1], save_text = script_arg("--save-text", args = args))
