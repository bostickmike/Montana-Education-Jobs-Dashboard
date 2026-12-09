#!/usr/bin/env Rscript
# scripts/probe_district.R
# Probes a school or district URL before adopting it: bot gates, job-board (ATS) and site-builder (CMS) signatures,
# job-like text and links, and the fixture/scaffold commands. The logic is edjobs probe_district() (2026-12-09).
#
# Usage:
#   Rscript scripts/probe_district.R "<URL>"

args <- commandArgs(trailingOnly = TRUE)
if (length(args) == 0) {
  cat("Usage:\n  Rscript scripts/probe_district.R <URL>\n")
  quit(status = 1)
}
suppressPackageStartupMessages(library(edjobs))
probe_district(args[1])
