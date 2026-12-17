# Montana's state configuration for the edjobs package (state_config(), since
# edjobs 0.7.0, phase 4). What package code needs to know about this state, as
# data. Sourced by the pipeline's setup chunk, tests/testthat/helper-setup.R
# and .github/scripts/check_salary_drift.R; set before anything refreshes or
# checks one of MT's own reference tables.
library(edjobs)

# Which function scrapes each registry platform, with which registry columns
# as its arguments (the same call shape Mt_ED_Jobs.Rmd uses);
# edjobs::resolve_scraper_call() reads these for the PR live check,
# scripts/repro_scraper.R and the auto-fix issue. The platforms edjobs scrapes
# (AppliTrack, SchoolSpring, TedK12, Red Rover, Tyler Portico (0.125.0), the CMS families, Google Doc,
# CyberSchool, Apptegy, PeopleAdmin, NEOGOV) come from
# edjobs::default_scraper_specs() (edjobs 0.46.0); MT_SCRAPER_SPECS adds only
# Montana's own scrapers. `session = TRUE`: the scraper's first argument is a
# chromote session. Platforms with no entry (SharesBoard) have no
# single-source live check. test-drift-check.R asserts
# every function named here exists and every registered row resolves.
MT_SCRAPER_SPECS <- scraper_specs(
  BroadviewHeuristic = scraper_spec("fetch_broadview_postings"),
  # Lima's scraper reads the Thrillshare feed its default names; Job_Link is the district's home page, which the
  # Heuristic fallback below would pass (wrong page for the live check and repro until 2026-11-24).
  LimaHeuristic = scraper_spec("fetch_lima_postings"),
  # Reads its openings-PDF link from the rendered page (2026-11-05).
  CJIHeuristic = scraper_spec("fetch_cji_postings", "Job_Link", session = TRUE),
  # Montana Tech's board carries Highlands College's postings under department "Highlands College" (edjobs
  # fetch_jazzhr_postings(), 0.182.0; the reader was this repo's until then). AdpWorkforceNow is edjobs's default spec.
  JazzHR       = scraper_spec("fetch_jazzhr_postings",
                              list("Feed_URL", "Institution", function(row) "Highlands College")),
  # "a:b" in Feed_URL: the two parts (IsolvedHire subdomain:domain_id); with the institution.
  IsolvedHire  = scraper_spec("fetch_isolvedhire_postings", list(function(row) strsplit(row$Feed_URL, ":")[[1]][1],
                                                                 function(row) strsplit(row$Feed_URL, ":")[[1]][2], "Institution")),
  Paycom       = scraper_spec("fetch_paycom_postings",       c("Feed_URL", "Institution")),
  MilesCCHeuristic   = scraper_spec("fetch_miles_cc_postings",   "Feed_URL"),
  DawsonCCHeuristic  = scraper_spec("fetch_dawson_cc_postings",  "Feed_URL"),
  # Job pages read by CSS selectors (edjobs 0.87.0): each one's selectors are its row of
  # css_board_rules.csv, keyed by Institution here; the K-12 registry's own spec below reads District.
  CSSBoard           = css_board_spec(css_board_rules, "Feed_URL", "Town", "Institution"),
  AnCollegeHeuristic = scraper_spec("fetch_ancollege_postings",  "Feed_URL"),
  CDKCHeuristic      = scraper_spec("fetch_cdkc_postings",       "Feed_URL")
)
# The direct boards Mt_ED_Jobs.Rmd reads with edjobs::scrape_registry_platforms() (edjobs 0.92.0, 2026-11-24): one
# group per platform, in the order the per-platform blocks it replaced were combined (direct_dfs), so the combined
# rows come out in the same order. A new platform goes here (test-direct-board-platforms.R checks every registry
# platform is either here or read by its own block: the ATS boards, the Apptegy batch, OPI only).
# Platform "Paused" (2026-12-11): a board that refused our requests is not requested at all until its owner or vendor
# says what access it allows (Mike's decision 12-11: a board that refuses is not retried). The 12 Finalsite boards
# and Whitewater answered HTTP 403 with a Cloudflare challenge from 12-03. A paused district stays a board district: its
# OPI postings follow the empty-board rule (60 days), it keeps the "blocked" badge (k12_district_coverage_tiers()),
# and the drift and silent-source checks skip it. Its parser and fixture tests stay; to resume, set Platform back.
MT_PAUSED_PLATFORM <- "Paused"
# Platform "RobotsTxt" (edjobs ROBOTS_PLATFORM, 2026-12-14): a board whose robots.txt asks crawlers not to read it
# (Mike 2026-12-13: obey robots.txt; measured 12-13: Broadview, Canyon Creek and Sun River Valley's Edlio sites,
# `User-agent: *  Disallow: /`). Not requested; like a paused board its OPI postings still count (MT_ROBOTS_COVERAGE),
# and the drift and silent-source checks skip it. Broadview's own reader (BroadviewHeuristic) stays, unused.
# From 2026-12-16 also Judith Gap (its job list's path is disallowed) and Flathead Valley CC (Paycom's API host
# disallows the posting list and allows no other way to list jobs); their readers and parser tests stay, unused.
MT_ROBOTS_PLATFORM <- edjobs::ROBOTS_PLATFORM
MT_ROBOTS_COVERAGE <- "Board asks automated readers not to read it (robots.txt); OPI postings only"
MT_DIRECT_BOARD_PLATFORMS <- list(
  smartsites = "SmartSites",
  textboard = "TextBoard", milescity = "MilesCityHeuristic", googledoc = "GoogleDoc",
  westvalley = "WestValleyHeuristic", cssboard_k12 = "CSSBoard", cyberschool = c("CyberSchool", "CyberSchoolText"), googlesites = "GoogleSites",
  wordpress = "WordPress", edlio = "Edlio", joomla = "Joomla",
  smithvalley = "SmithValleyHeuristic", moore = "MooreHeuristic", boulder = "BoulderHeuristic",
  monforton = "MonfortonHeuristic", grassrange = "GrassRangeHeuristic", heartbutte = "HeartButteHeuristic",
  jordan = "JordanHeuristic",
  pioneer = "PioneerHeuristic", opheim = "OpheimHeuristic",
  westglacier = "WestGlacierHeuristic", kila = "KilaHeuristic", pleasantvalley = "PleasantValleyHeuristic",
  circle = "CircleHeuristic", cji = "CJIHeuristic", lima = "LimaHeuristic",
  bamboohr = "BambooHR"
)
# The college boards Mt_ED_Jobs.Rmd reads with edjobs::scrape_registry_platforms() (0.94.0, 2026-11-24), in the
# order the per-platform blocks they replaced were combined (he_dfs; Interfolio, UM's faculty board, isn't a
# registry loop and is read in the Rmd after NEOGOV). Miles/Dawson CC, AnCollege and CDKC are heuristic
# scrapers (misc_college_scrapers.R; CDKC's is expected to return nothing most weeks). Stone Child runs Apptegy.
# University of Providence runs ADP Workforce Now and packs "cid:ccId" in Feed_URL; isolved Hire boards pack
# "subdomain:domain_id" there (domain_id is per-institution and not derivable from the subdomain).
MT_HE_PLATFORMS <- list(
  peopleadmin = "PeopleAdmin", jazzhr = "JazzHR", milescc = "MilesCCHeuristic",
  dawsoncc = "DawsonCCHeuristic", isolvedhire = "IsolvedHire", neogov = "Neogov", cssboard = "CSSBoard",
  adp = "AdpWorkforceNow", stonechild = "Apptegy", ancollege = "AnCollegeHeuristic", cdkc = "CDKCHeuristic"
)
# The bespoke Apptegy-session districts (Shelby, Geyser: registry Platform
# "ApptegyBespoke") are dispatched through misc_district_scrapers.R's
# APPTEGY_DISTRICT_SCRAPERS map, keyed by district.
APPTEGY_DISPATCH_FN <- "APPTEGY_DISTRICT_SCRAPERS"
MT_APPTEGY_MAP_SPEC <- scraper_spec(APPTEGY_DISPATCH_FN, "District", session = TRUE, map = TRUE,
                                    defined_in = "misc_district_scrapers.R")
# The registries are read with edjobs::read_k12_registry() / read_he_registry() (edjobs 0.113.0; text columns,
# blanks "", NCES_LEAID as 7-digit text), which find the repository-root file from tests/testthat too.
# The CSS-board and text-board rules (css_board_rules.csv, text_board_rules.csv) are read when a source is looked
# up, by edjobs css_board_rules() / text_board_rules(), which default to these files (0.179.0).

# The K-12 board scrape and build settings (edjobs scrape_k12() + build_k12(), gap 3 slices 2 & 4, 2026-11-28):
# the five board platforms in the order the Rmd bound them, each with its expected columns and the columns it keeps
# (as mt_board_rows() had them), SchoolSpring's per-posting details after its fetch, Tyler Portico's Job_Code, and
# the state's feed/identity/combinedclean hooks for build_k12().
MT_K12_BOARD_COLS <- c("title", "date_posted", "position", "location", "url", "District", "Posting_Source")
mt_k12_feed_step <- function(frames, run_date, registry) {
  direct_df <- dplyr::bind_rows(frames[names(frames) != "opi"])
  opi_df <- frames$opi
  # Stale board ads are flagged before reconcile_opi_with_direct() so a stale ad can't stand in for a current OPI
  # posting, while staying among the board postings close_opi_lost_twins() checks.
  message(sprintf("Stale board ads: %d of %d board posting(s) flagged (not counted).",
                  sum(is_stale_flagged(direct_df$Stale_Reason)), nrow(direct_df)))
  filled_rec <- mt_filled_record()
  filled_why <- filled_record_reason(direct_df, filled_rec, run_date)
  direct_df$Stale_Reason <- ifelse(is_stale_flagged(direct_df$Stale_Reason), direct_df$Stale_Reason, filled_why)
  message(sprintf("Filled per public record: %d board posting(s) flagged (not counted).", sum(!is.na(filled_why))))
  crosswalk <- utils::read.csv(file.path(current_state_config()$app_dir, "mt_district_crosswalk.csv"),
                               stringsAsFactors = FALSE, colClasses = c(LEAID = "character"))
  opi_rec <- reconcile_opi_with_direct(opi_df, direct_df, crosswalk, registry, today = run_date,
                                       filled_record = filled_rec)
  utils::write.csv(opi_rec$qc, "mt_discrepancy_report.csv", row.names = FALSE)
  adoption <- opi_rec$adoption
  if (nrow(adoption) > 0) {
    sites <- opi_rec$opi_keep %>%
      dplyr::filter(!is.na(OPI_Website), nzchar(OPI_Website)) %>%
      dplyr::distinct(District, OPI_Website) %>%
      dplyr::group_by(District) %>%
      dplyr::summarize(Website = paste(OPI_Website, collapse = " ; "), .groups = "drop")
    adoption$Website <- sites$Website[match(adoption$Map_Entity, sites$District)]
  }
  utils::write.csv(adoption, "opi_adoption_candidates.csv", row.names = FALSE)
  direct_df <- opi_rec$direct_df %>% dplyr::mutate(OPI_Counted = TRUE)
  opi_df <- dplyr::bind_rows(opi_rec$opi_keep %>% dplyr::mutate(OPI_Counted = TRUE),
                             opi_rec$opi_dropped %>% dplyr::mutate(OPI_Counted = FALSE)) %>%
    dplyr::select(-dplyr::any_of("OPI_Website"))
  rows <- dplyr::bind_rows(direct_df, opi_df)
  if (!"Close_Date" %in% names(rows)) rows$Close_Date <- rep(NA_character_, nrow(rows))
  list(rows = rows, extras = list(qc = opi_rec$qc, crosswalk = crosswalk))
}
mt_k12_after_identity <- function(df, run_date, registry, feed_extras) {
  df <- df %>%
    dplyr::distinct(Posting_ID, .keep_all = TRUE) %>%
    attach_opi_matched_ids()
  archive_dir <- current_state_config()$k12$archive_dir
  tryCatch({
    prev_files <- sort(list.files(archive_dir, pattern = "^combined_\\d{4}-\\d{2}-\\d{2}\\.csv$"))
    prev_files <- prev_files[prev_files < paste0("combined_", run_date, ".csv")]
    if (length(prev_files) == 0) return(df)
    prev <- opi_links_from_archives(file.path(archive_dir, prev_files), feed_extras$crosswalk, registry)
    out <- close_opi_lost_twins(df, prev)
    n_closed <- attr(out, "opi_twins_closed"); if (is.null(n_closed)) n_closed <- 0L
    message(sprintf("OPI twins closed: %d OPI posting(s) whose board posting (matched in an earlier run, through %s) is gone are not counted.",
                    n_closed, sub("^combined_(.*)\\.csv$", "\\1", utils::tail(prev_files, 1))))
    gone <- out[out$OPI_Drop_Reason %in% OPI_TWIN_CLOSED_REASON, , drop = FALSE]
    qc <- feed_extras$qc
    if (nrow(gone) > 0 && !is.null(qc) && nrow(qc) > 0) {
      qkey <- paste(qc$District, qc$Title, qc$Date_Posted)
      utils::write.csv(qc[!qkey %in% paste(gone$District, gone$title, gone$date_posted), , drop = FALSE],
                       "mt_discrepancy_report.csv", row.names = FALSE)
    }
    out
  }, error = function(e) { message("OPI twin check failed, nothing closed: ", conditionMessage(e)); df })
}
mt_k12_combinedclean_step <- function(archived, oews_wages, registry, config) {
  counted <- archived[archived$OPI_Counted & !is_stale_flagged(archived$Stale_Reason), , drop = FALSE]
  district_county <- registry[, c("District", "County")]
  opi_counties_path <- file.path(config$app_dir, "opi_district_counties.csv")
  tryCatch(write_reference_file(fetch_opi_district_counties(), opi_counties_path),
           error = function(e) log_reference_result(opi_counties_path, "error", conditionMessage(e)))
  opi_counties <- utils::read.csv(opi_counties_path, stringsAsFactors = FALSE)
  mt_k12_combinedclean(counted, oews_wages, district_county, opi_counties)
}
MT_K12_CONFIG <- k12_config(
  platforms = list(applitrack = "AppliTrack", schoolspring = "SchoolSpring", tylerportico = "TylerPortico",
                   tedk12 = "TedK12", redrover = "RedRoverK12"),
  expected_cols = list(AppliTrack = c("title", "position", "position2", "date_posted", "location", "closing_date"),
                       SchoolSpring = c("Title", "Location", "Posted_Date", "Link"),
                       TylerPortico = c("Title", "Location", "Posted_Date", "Link"),
                       TedK12 = c("title", "date_posted", "position", "location", "url"),
                       RedRoverK12 = c("Title", "Location", "Posted_Date", "Posting_ID", "Link")),
  after = list(SchoolSpring = function(df, row) if ("Link" %in% names(df)) add_schoolspring_details(df) else df),
  extra = list(TylerPortico = "Job_Code"),
  keep = list(AppliTrack = c(MT_K12_BOARD_COLS, "Close_Date", POSTED_PAY_COLUMNS),
              SchoolSpring = c(MT_K12_BOARD_COLS, "Close_Date", "Job_Status", POSTED_PAY_COLUMNS),
              TylerPortico = c(MT_K12_BOARD_COLS, "Close_Date", "Job_Code", POSTED_PAY_COLUMNS),
              TedK12 = MT_K12_BOARD_COLS,
              RedRoverK12 = c(MT_K12_BOARD_COLS, POSTED_PAY_COLUMNS)),
  feed_step = mt_k12_feed_step,
  text_cols = c("title", "position", "location", "url", "District", "Posting_Source"),
  fill_locations = TRUE,
  # OPI's town is kept (measured 2026-11-28: rewriting would alter 35 OPI towns, some wrongly).
  correct_feed_locations = FALSE,
  identity = function(df) add_k12_posting_identity(df),
  after_identity = mt_k12_after_identity,
  combinedclean = mt_k12_combinedclean_step,
  history_id_col = "Posting_ID")

# The college run's settings (edjobs run_he(), gap 3 slice 1a, 2026-11-28; Mike's option A): the registry's platform
# groups, JazzHR's columns, the Neogov board shared by several colleges, UM's Interfolio faculty board (not a
# registry row), the order the frames are bound (the archive's row order, Interfolio after Neogov), the campus
# departments that place a posting, and the name corrections.
UM_INTERFOLIO_TENANT <- "53871"
UM_INTERFOLIO_SOURCE <- "University of Montana (Interfolio faculty)"
mt_interfolio_frame <- function(registry, scrape = safe_scrape) {
  df <- scrape(UM_INTERFOLIO_SOURCE, scrape_fn = function() fetch_interfolio_postings(UM_INTERFOLIO_TENANT),
                    expected_cols = c("Title", "Location", "Posted_Date", "Link"))
  if (nrow(df) > 0) {
    df$Institution <- "University of Montana"
    df <- assign_shared_board_institutions(df, "ummissoula", registry, location_col = "Unit")
    df$Unit <- NULL
  }
  df
}
MT_HE_CONFIG <- he_config(
  platforms = MT_HE_PLATFORMS,
  expected_cols = list(JazzHR = c("Title", "Location", "Posted_Date", "Link", "Institution")),
  after = list(Neogov = function(df, row) assign_shared_board_institutions(df, row$Feed_URL, read_he_registry())),
  extra_sources = list(interfolio = mt_interfolio_frame),
  frame_order = c("peopleadmin", "jazzhr", "milescc", "dawsoncc", "isolvedhire", "neogov", "interfolio",
                  "cssboard", "adp", "stonechild", "ancollege", "cdkc"),
  campus_departments = "he_campus_departments.csv",
  canonicalize = function(x) canonicalize_he_institution(x),
  # No IPEDS unitid of its own: reported inside the University of Montana's figures (ipeds_unitids.R).
  ipeds_gaps = "Missoula College")

set_state_config(state_config(
  state = "Montana", fips = "30", app_dir = "Mt_Ed_Jobs", he = MT_HE_CONFIG, k12 = MT_K12_CONFIG,
  feed = list(short_name = "OPI", label = "OPI Jobs for Teachers (statewide)",
              url = "https://apps.opi.mt.gov/mtjobsforteachers/frmJobListingPublic.aspx",
              discrepancy_file = "mt_discrepancy_report.csv",
              # The pre-flight canary (edjobs 0.52.0): words the page must show; apps.opi.mt.gov needs the GoDaddy R1
              # bundle (opi_ca_bundle(), direct_api_scrapers.R).
              signature = c("TeacherSearch", "Montana"), cainfo = "certs/opi_godaddy_r1.pem"),
  # How the weekly checks name a K-12 row's source (edjobs 0.51.0): OPI's rows are one source; archives from
  # before Posting_Source (2026-08-18) can't be split that way and are left out. Floor 2 (Mike, 2026-11-13).
  k12_source_names = function(df) if (!"Posting_Source" %in% names(df)) NULL else collapse_statewide_feed_names(df),
  drift_min_mean = 2,
  # The first archive that counts toward the drift check's per-source
  # baselines: earlier runs predate fixes that changed the counts.
  drift_baseline_from = "2026-08-06",
  # The boards' own time zone: the day a presence check counts for, a JSON-LD date's local day (edjobs 0.44.0).
  timezone = "America/Denver",
  # Census names counties "Gallatin County, Montana"; Montana's files say "Gallatin County" (edjobs 0.47.0,
  # refresh_county_context()).
  county_suffix = ", Montana",
  # The weekly salary check (edjobs 0.57.0): each source's coverage against last run's committed file. Value bounds are
  # generous (DLI 2022-23 teacher averages $52k-$67k; IPEDS faculty $25.6k at Blackfeet CC to $99k; OPI general fund
  # $2.1M Big Sandy to $134.2M Billings): they catch a misread digit, not real variation. DLI has published one
  # edition only, so there's no K-12 year-over-year pair.
  salary_checks = salary_checks(
    coverage = data.frame(
      name = c("K-12 teacher avg salary (MT DLI)", "K-12 teacher FTE (CCD)", "K-12 General Fund expenditure (OPI Finance)",
               "HE avg faculty salary (IPEDS)", "HE fall enrollment FTE (IPEDS)", "HE 5-year enrollment trend (IPEDS)",
               "HE Pell Grant recipient share (FSA)"),
      file = rep(c("salarymap2.csv", "salarymap.csv"), c(3, 4)),
      column = c("Teacher_Avg_Salary", "Teachers_Total_FTE", "Total_General_Fund_Expenditure", "Faculty_Avg_Salary",
                 "Enrollment", "Enrollment_Change_Pct", "Pell_Recipient_Share")),
    # The general fund is checked per enrolled student (edjobs 0.58.0, Mike 2026-11-20): since the 11-10 registry growth
    # the $500k floor flagged 13 real districts of 4-46 students every week ($7k-$27k a student; statewide $6.3k-$30.4k
    # on 11-19), while a misread digit gives ~$950 or ~$96k a student at any size. The dollar range is kept only for
    # rows with no CCD enrollment. claude-notes/2026-11-20_mt-general-fund-bound.md.
    # 10th percentile floor $15,000 (2026-11-27): Swan River's real $16,900 (9 teachers, DLI 2022-23) was the one row
    # under $20,000 and flagged every run; a dropped digit (~$25k+ read as ~$2.5k) still falls below it.
    bounds = data.frame(
      name = c("K-12 teacher avg salary (MT DLI)", "K-12 teacher 10th pctile salary (MT DLI)",
               "K-12 teacher 90th pctile salary (MT DLI)", "K-12 General Fund expenditure per student (OPI Finance / CCD)",
               "K-12 General Fund expenditure (OPI Finance; no CCD enrollment)", "HE avg faculty salary (IPEDS)"),
      file = rep(c("salarymap2.csv", "salarymap.csv"), c(5, 1)),
      column = c("Teacher_Avg_Salary", "Teacher_Salary_10th_Pctile", "Teacher_Salary_90th_Pctile",
                 "Total_General_Fund_Expenditure", "Total_General_Fund_Expenditure", "Faculty_Avg_Salary"),
      per = c(NA, NA, NA, "Enrollment", NA, NA), unless = c(NA, NA, NA, NA, "Enrollment", NA),
      min_ok = c(25000, 15000, 25000, 3000, 500000, 15000), max_ok = c(150000, 150000, 175000, 60000, 250000000, 150000)),
    yoy = data.frame(file = "salarymap.csv", current = "Faculty_Avg_Salary", prior = "Faculty_Avg_Salary_Y1Ago")),
  scraper_sources = list(
    scraper_registry(read_k12_registry, "District", "k12_district_registry.csv",
      # CSSBoard districts (since 2026-11-24) and TextBoard districts (2026-11-25): the page, City and rule keyed by District.
      specs = scraper_specs(ApptegyBespoke = MT_APPTEGY_MAP_SPEC,
                            CSSBoard = css_board_spec(css_board_rules, "Job_Link", "City", "District"),
                            TextBoard = text_board_spec(text_board_rules, "Job_Link", "City", "District"),
                            defaults = MT_SCRAPER_SPECS),
      # Every other K-12 "<Name>Heuristic" platform is fetch_<lowercase name>_postings(Job_Link).
      fallback = function(platform, row) {
        if (grepl("Heuristic$", platform)) {
          scraper_spec(paste0("fetch_", tolower(sub("Heuristic$", "", platform)), "_postings"), "Job_Link")
        }
      }),
    scraper_registry(read_he_registry, "Institution", "he_institution_registry.csv",
      # The one HE Apptegy site (Stone Child College), in place of the K-12 family routine.
      specs = scraper_specs(Apptegy = scraper_spec("fetch_stonechild_postings", "Feed_URL", session = TRUE),
                            defaults = MT_SCRAPER_SPECS)),
    # Private schools whose own board is read but which have no registry row (no NCES LEAID): one board, three
    # schools (fetch_st_labre_postings(), direct_api_scrapers.R).
    scraper_calls(stats::setNames(rep(list(list(fn = "fetch_st_labre_postings", args = list(),
                                                platform = "trakstar", url = "https://stlabre.hire.trakstar.com/")), 3),
                                  c("St Labre Indian H S", "St Charles Mission School", "Pretty Eagle Catholic Academy")),
                  "fetch_st_labre_postings() in direct_api_scrapers.R (St. Labre's Trakstar board)")
  ),
  # The auto-fix issue: scraper files read as text; fixture names here don't
  # carry the district, so a source's fixtures are found from its tests.
  autofix = list(scraper_files = c("direct_api_scrapers.R", "misc_district_scrapers.R", "misc_college_scrapers.R"),
                 fixtures_by = "tests"),
  # MT's own reference tables (the shared ones are edjobs::REFERENCE_TABLE_RULES).
  reference_tables = list(
    opi_district_counties = list(name = "OPI district counties", required = c("OPI_District", "County"),
                                 bounds = list(), year_col = NA, max_age = NA),
    # NCES CCD districts -> registry district / OPI-only map entity
    # (opi_reconcile.R). Coordinates must fall inside Montana.
    mt_district_crosswalk = list(name = "MT district crosswalk (CCD)",
                                 required = c("OPI_District", "Map_Entity", "Latitude", "Longitude"),
                                 bounds = list(Latitude = c(44.3, 49.1), Longitude = c(-116.1, -104.0)),
                                 year_col = "CCD_Year", max_age = 4)
  )
))
