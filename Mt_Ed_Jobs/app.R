library(shiny)
library(bslib)
library(shinyWidgets)
library(tidyverse)
library(DT)
library(data.table)
library(leaflet)
library(plotly)
library(scales)
library(stringr)
library(readxl)
library(shinycssloaders)
# Shared helpers (pay and date text, sparklines, trends, job search, first-seen fill): bostickmike/edjobs at the
# version in ../EDJOBS_VERSION (package phase 6, 2026-11-16). The deploy manifest records it as a GitHub package.
library(edjobs)
FEEDBACK_REPO_DEFAULT <- "bostickmike/Montana-Education-Jobs-Dashboard"
# Listing Duration tabs: FALSE shows the table only (as since 11-14). TRUE shows the Kaplan-Meier medians, charts and
# table from listing_durations_*.csv (edjobs 0.163.0). Turn on only after the agreed checks pass (Mike 12-03; ledger,
# "Real posting dates, rest of step 5").
LISTING_DURATIONS_LIVE <- FALSE

#--------------------------------------------------
# Schema guard -- ported from Wyoming's app.R verbatim (state-agnostic). Any
# dataset actually missing an expected column gets that column backfilled
# with NA so downstream mutate/select references don't hard-crash the whole
# app, and the problem is recorded in DATA_LOAD_ISSUES for a visible
# Home-tab banner instead of a silent blank field or an opaque stack trace.
#--------------------------------------------------
DATA_LOAD_ISSUES <- character(0)
# validate_and_pad_schema() (edjobs) reports a file's missing columns through this.
note_load_issue <- function(msg) DATA_LOAD_ISSUES <<- c(DATA_LOAD_ISSUES, msg)

# Where the data files are read from (edjobs 0.174.0): the set the weekly run published on the repo's `data` branch,
# downloaded when the app starts, else this app's bundled copy, whole (published_app_dir(); the footer then says
# which date it shows). Every data file below is read through data_file().
DATA_DIR <- published_app_dir("bostickmike/Montana-Education-Jobs-Dashboard")
data_file <- function(f) file.path(DATA_DIR, f)

# The tables every state reads the same way (edjobs read_dashboard_tables(), 0.156.0): first_seen_table,
# qcew_school_pay, the weekly and job-type totals, data_dictionary, he_job_duration_spells, henowsum_he,
# he_history, k12_recent / he_recent, he_new_this_week, he_faculty_current_counts and source_dates.
list2env(read_dashboard_tables(app_dir = DATA_DIR, on_missing = note_load_issue), environment())


POSTED_LISTED_NOTE <- paste0(
  "Posted / listed is the date the posting gives. Where the job board gives none, it shows the first week this ",
  "dashboard found the posting (\"First seen\"), or \"On the board since at least\" when the posting was already up ",
  "the first time this dashboard checked that board. ")

# OPI postings dated before the July 1 that began the school year of the run (Archive_Date), from September 1. OPI keeps "Open Until
# Filled" postings up after they're filled; the dashboard can't tell which, so it still counts them and labels them.
OPI_SOURCE <- "OPI Jobs for Teachers (statewide)"
OLD_OPI_LABEL <- " \u00b7 may be filled"
school_year_start <- function(run_date) {
  run_date <- as.Date(run_date)
  yr <- as.integer(format(run_date, "%Y")) - (as.integer(format(run_date, "%m")) < 7)
  as.Date(paste0(yr, "-07-01"))
}
# Only once the school year is under way (runs from September 1): in July and August, spring postings for the
# coming year are the ones most likely still open (about 70% of OPI rows in the 08-25 and 09-15 archives were dated
# before July 1).
is_old_opi_posting <- function(source, date_posted, run_date) {
  posted <- as.Date(as.character(date_posted), format = "%Y-%m-%d")
  run_date <- as.Date(as.character(run_date), format = "%Y-%m-%d")
  start <- school_year_start(run_date)
  under_way <- !is.na(run_date) & run_date >= start + 62  # July 1 + 62 days = September 1
  !is.na(source) & source == OPI_SOURCE & !is.na(posted) & under_way & posted < start
}
old_opi_note <- function(n) {
  if (n == 0) return("")
  paste0(n, " OPI posting", if (n == 1) " is" else "s are", " dated before July 1, before this school year began. ",
         "OPI still lists them, so they count, but OPI's \"Open Until Filled\" postings often stay up after the job ",
         "is filled, so their date is marked \"may be filled\".")
}




# Map pay bands. Each posting is compared in its own unit -- an hourly wage
# is never turned into an annual one -- so day rates, stipends and per-credit
# pay appear only under "All".
PAY_BANDS <- list(
  hour_lt18  = list(unit = "hour", lo = 0,     hi = 18,    label = "under $18/hr"),
  hour_18_25 = list(unit = "hour", lo = 18,    hi = 25,    label = "$18\u201325/hr"),
  hour_25p   = list(unit = "hour", lo = 25,    hi = Inf,   label = "$25+/hr"),
  year_lt50  = list(unit = "year", lo = 0,     hi = 50000, label = "under $50k/yr"),
  year_50_60 = list(unit = "year", lo = 50000, hi = 60000, label = "$50\u201360k/yr"),
  year_60p   = list(unit = "year", lo = 60000, hi = Inf,   label = "$60k+/yr")
)


#--------------------------------------------------
# Load K-12 data
#--------------------------------------------------
combineddata <- read.csv(data_file("combinedclean.csv"), fileEncoding = "UTF-8")
# An employer's map row can cover several posting names (opi_only_districts.csv
# Posting_Names: "Northern Cheyenne Trib HS / North Cheyenne Trib Elem" are the
# Northern Cheyenne Tribal School). Its postings carry the row's name, so the
# map dot, the Jobs table and "View matching jobs" agree. Display only: the
# data files keep OPI's names.
employer_names <- character(0)
if (file.exists(data_file("opi_only_districts.csv"))) {
  .oo <- read.csv(data_file("opi_only_districts.csv"), fileEncoding = "UTF-8", stringsAsFactors = FALSE)
  if ("Posting_Names" %in% names(.oo)) {
    .oo <- .oo[!is.na(.oo$Posting_Names) & nzchar(.oo$Posting_Names), , drop = FALSE]
    .parts <- strsplit(.oo$Posting_Names, " / ", fixed = TRUE)
    employer_names <- setNames(rep(.oo$District, lengths(.parts)), unlist(.parts))
  }
}
relabel_employer <- function(d) ifelse(d %in% names(employer_names), unname(employer_names[d]), d)
combineddata$District <- relabel_employer(combineddata$District)
# Posted-pay columns are optional (absent from files written before the
# pipeline captured pay) -- padded here rather than in validate_and_pad_schema(),
# which would flag their absence as a schema problem on the Home tab.
# The BLS estimate columns (Est_*) are optional the same way.
for (col in c("Feed_District", "Also_On_Feed", "Pay_Min", "Pay_Max", "Pay_Unit", "Pay_Text",
              "Est_Pay", "Est_Pay_Unit", "Est_Occupation", "Est_Area", "Est_Year", "Role_Hint", "Board_Unchanged_Since")) {
  if (!col %in% names(combineddata)) combineddata[[col]] <- NA
}
oews_year <- na.omit(combineddata$Est_Year)[1]
combineddata <- combineddata %>%
  validate_and_pad_schema(c("District", "title", "position", "location", "date_posted", "url", "Archive_Date",
                            "Posting_Source", "Posting_Identity_Method", "Posting_ID"),
                          "combinedclean.csv", on_missing = note_load_issue) %>%
  mutate(`Posted Pay` = format_posted_pay(Pay_Min, Pay_Max, Pay_Unit),
         `Typical pay (BLS est.)` = format_bls_estimate(Est_Pay, Est_Pay_Unit, Est_Occupation, Est_Area, !is.na(Pay_Min)),
         # Home page job-type tables: TRUE unless edjobs classify_work_schedule() marks the posting as a substitute,
         # extra duty, part-time, student or temporary job (the same call as the pipeline's
         # k12_jobtype_weekly_totals.csv, so the counts agree).
         .Not_Marked = is.na(classify_work_schedule(title, k12_position = position, role_hint = Role_Hint)),
         # "Last seen on its board" (edjobs 0.168.0): the daily presence check's key and the run date.
         .Link_Key = k12_link_posting_id(url), .Run_Date = Archive_Date) %>%
  select(District, title, position, location, `Posted Pay`, `Typical pay (BLS est.)`, date_posted, url, Archive_Date,
         Posting_Source, Posting_Identity_Method, Posting_ID, Also_On_Feed, Pay_Min, Pay_Max, Pay_Unit, Est_Pay, Est_Pay_Unit,
         .Not_Marked, .Link_Key, .Run_Date, Board_Unchanged_Since) %>%
  # A direct posting OPI also lists (counted once, from our scrape).
  mutate(Posting_Source = ifelse(Also_On_Feed %in% c(TRUE, "TRUE"), paste0(Posting_Source, " \u00b7 also on OPI"), Posting_Source)) %>%
  distinct(Posting_ID, .keep_all = TRUE) %>%
  mutate(District = str_squish(as.character(District))) %>%
  mutate(.old_opi = is_old_opi_posting(Posting_Source, date_posted, Archive_Date)) %>%
  mutate(date_posted = format_posted_or_listed_date(date_posted)) %>%
  mutate(date_posted = fill_first_seen(date_posted, District, title, url, "K-12", lookup = first_seen_table)) %>%
  # An undated posting on a board whose postings haven't changed in 8+ weeks (edjobs 0.170.0; Mike 12-05, option B).
  mutate(date_posted = note_board_unchanged(date_posted, Board_Unchanged_Since)) %>%
  select(-Board_Unchanged_Since) %>%
  # An OPI posting from before this school year (posted before July 1; flagged above, before the date is
  # reformatted) still counts, since OPI still lists it, but many such postings are filled and left up
  # (claude-notes/2026-11-22_opi-spring): say so after its date, so the column sorts as before.
  mutate(date_posted = ifelse(.old_opi, paste0(date_posted, OLD_OPI_LABEL), date_posted)) %>%
  arrange(District, title) %>%
  mutate(url = paste0('<a href="', url, '" target="_blank">', url, '</a>')) %>%
  rename(Title = title, Position = position, Location = location,
         `Posted / listed` = date_posted, Link = url,
         Source = Posting_Source, `Identity method` = Posting_Identity_Method)

mapdata2_k12 <- read.csv(data_file("salarymap2.csv"), fileEncoding = "UTF-8")
# The districts whose board blocked the latest update's request (Data_Coverage = BLOCKED_COVERAGE, set by the
# pipeline, edjobs 0.160.0), named on the Home tab's coverage card.
blocked_note <- blocked_boards_note(mapdata2_k12, "only postings on OPI's statewide board are counted for %s")
# Optional columns (absent before the first run that writes them, 2026-11-09):
# padded here rather than in validate_and_pad_schema(), which would flag their
# absence as a data problem on the Home tab.
# Child_Poverty_Low / _High: Census's approximate 90% range (edjobs 0.27.0, first written by the run after 2026-11-15).
# CCD_Year: padded here too, since the mutate() below reads it (full review 2026-11-27, 2.5).
for (col in c("Child_Poverty_Basis", "Free_Reduced_Lunch_Share", "FRL_Year", "Child_Poverty_Low", "Child_Poverty_High",
               "Median_Household_Income_MOE", "Median_Gross_Rent_MOE", "Mining_Employment_Share_MOE", "CCD_Year")) {
  if (!col %in% names(mapdata2_k12)) mapdata2_k12[[col]] <- NA
}
mapdata2_k12 <- mapdata2_k12 %>%
  validate_and_pad_schema(c("District", "County", "Latitude", "Longitude", "Job_Link",
                             "Teacher_Count", "Teacher_Salary_10th_Pctile", "Teacher_Avg_Salary",
                             "Teacher_Salary_90th_Pctile", "Salary_Year", "Salary_Source",
                             "Teachers_Total_FTE", "Enrollment",
                             "Median_Household_Income", "Median_Gross_Rent", "Mining_Employment_Share",
                             "Population_Change_Pct", "ACS_Year", "Child_Poverty_Rate", "SAIPE_Year",
                             "Total_General_Fund_Expenditure", "Finance_FY", "Finance_Source",
                             "Data_Coverage"),
                           "salarymap2.csv", on_missing = note_load_issue) %>%
  rename(Name = District) %>%
  # CCD_Year is text: other employers' private-school rows carry "2023-24".
  mutate(Finance_FY = as.character(Finance_FY), CCD_Year = as.character(CCD_Year))

# Districts we don't scrape whose postings come from OPI's statewide board
# this week (opi_only_districts.csv, opi_reconcile.R): same context columns
# where a statewide source covers them, Data_Coverage = OPI_ONLY_COVERAGE
# (shown as the popup badge). Optional: absent before the first run that
# writes it.
OPI_ONLY_COVERAGE <- "Postings via OPI's statewide board"
if (file.exists(data_file("opi_only_districts.csv"))) {
  opi_only_k12 <- read.csv(data_file("opi_only_districts.csv"), fileEncoding = "UTF-8", stringsAsFactors = FALSE)
  if (nrow(opi_only_k12) > 0) {
    # A row's own coverage stands: St. Labre's three schools are "Full" (their Trakstar board is read, 2026-11-23);
    # only a row without one gets the OPI badge (full review 2026-11-27: all were overwritten).
    if (!"Data_Coverage" %in% names(opi_only_k12)) opi_only_k12$Data_Coverage <- NA_character_
    mapdata2_k12 <- bind_rows(
      mapdata2_k12,
      opi_only_k12 %>%
        rename(Name = District) %>%
        mutate(Finance_FY = as.character(Finance_FY), CCD_Year = as.character(CCD_Year),
               Data_Coverage = coalesce(na_if(trimws(Data_Coverage), ""), OPI_ONLY_COVERAGE)) %>%
        select(any_of(names(mapdata2_k12)))
    )
  }
}


# District salary lookup for the Jobs Table
k12_salary_lookup <- mapdata2_k12 %>%
  select(Name, Teacher_Avg_Salary, Teacher_Salary_10th_Pctile, Teacher_Salary_90th_Pctile) %>%
  mutate(
    `District Avg Salary` = ifelse(
      is.na(Teacher_Avg_Salary),
      "—",
      scales::dollar(Teacher_Avg_Salary, accuracy = 1)
    ),
    `Salary Band (10th-90th)` = ifelse(
      is.na(Teacher_Salary_10th_Pctile) | is.na(Teacher_Salary_90th_Pctile),
      "—",
      paste0(scales::dollar(Teacher_Salary_10th_Pctile, accuracy = 1), " – ", scales::dollar(Teacher_Salary_90th_Pctile, accuracy = 1))
    )
  )

combineddata <- combineddata %>%
  # District is the registry district, an OPI-only district (pipeline,
  # opi_reconcile.R) or a non-district employer (no salary row).
  left_join(k12_salary_lookup, by = c("District" = "Name")) %>%
  # MT DLI publishes teacher compensation only, so these columns describe
  # teaching postings and stay blank on paraprofessional, bus driver, coach,
  # etc. rows rather than implying those jobs pay the teacher average.
  mutate(
    .is_teacher_row = Position %in% c("Teacher", "Part-Time Teacher"),
    `Teacher Avg Salary` = ifelse(.is_teacher_row, `District Avg Salary`, "—"),
    `Teacher Salary Band (10th-90th)` = ifelse(.is_teacher_row, `Salary Band (10th-90th)`, "—"),
    # Figure for the map's pay bands: posted pay, else the district teacher
    # average on a teaching posting, else the BLS estimate.
    .fallback_value = ifelse(.is_teacher_row & !is.na(Teacher_Avg_Salary), Teacher_Avg_Salary, Est_Pay),
    .fallback_unit = ifelse(.is_teacher_row & !is.na(Teacher_Avg_Salary), "year", Est_Pay_Unit),
    .Pay_Value = posting_pay_value(Pay_Min, Pay_Max, Pay_Unit, .fallback_value, .fallback_unit)$value,
    .Pay_Unit = posting_pay_value(Pay_Min, Pay_Max, Pay_Unit, .fallback_value, .fallback_unit)$unit
  ) %>%
  select(District, Title, Position, Location, `Posted Pay`, `Typical pay (BLS est.)`, `Teacher Avg Salary`,
         `Teacher Salary Band (10th-90th)`, `Posted / listed`, Link, Source, `Identity method`, Posting_ID,
         .Pay_Value, .Pay_Unit, .Not_Marked, .Link_Key, .Run_Date)

# Weekly ALL-category posting totals per district/institution -- powers the
# sparkline trend next to each entity's raw count on the Top Hiring tables.
# Twice-weekly runs (2026-11-17): every history file the charts read is rolled up to each ISO week's last run
# (latest_snapshot_per_week()), so a chart has one point a week and "new this week" compares with a week ago.
# k12_district_weekly_totals, job_duration_spells, k12nowsum, k12_history and k12_teacher_current_counts: edjobs
# k12_history_tables() (0.158.0); relabel_employer() merges the tribal schools' rows.
list2env(k12_history_tables(app_dir = DATA_DIR, on_missing = note_load_issue, relabel = relabel_employer), environment())




k12sum <- read.csv(data_file("allsum.csv"), fileEncoding = "UTF-8") %>%
  validate_and_pad_schema(c("Broad_Category", "Archive_Date", "District", "sum"), "allsum.csv", on_missing = note_load_issue) %>%
  mutate(District = relabel_employer(str_squish(as.character(District)))) %>%
  group_by(Broad_Category, Archive_Date, District) %>%
  summarise(sum = sum(sum), .groups = "drop") %>%
  mutate(
         Broad_Category = dplyr::recode(Broad_Category,
                                        "English Language Arts Secondary" = "Engl. LA",
                                        "Secondary Social Studies" = "Soc. St.",
                                        "Special Education - General" = "SpEd - General",
                                        "Special Education - Resource/Life Skills" = "SpEd - Resource/LS",
                                        "CTE - Trades, Ag & Technical" = "CTE - Trades/Ag",
                                        "CTE - Business & Family Sciences" = "CTE - Biz/Family")) %>%
  filter(Broad_Category != "Other")

k12sum$Archive_Date <- as.Date(k12sum$Archive_Date)
k12sum <- latest_snapshot_per_week(k12sum)

# A week with zero postings for a category is simply absent from the source
# aggregation, not an explicit 0 -- geom_line() would silently connect
# through the gap. tidyr::complete() fills every combination with a real 0.
k12sum <- k12sum %>%
  tidyr::complete(Broad_Category, Archive_Date, District, fill = list(sum = 0))



#--------------------------------------------------
# Load Higher Ed data
#--------------------------------------------------
# The college Jobs table: edjobs he_jobs_table() (0.158.0; column types from every row of hedata.xlsx).
ccdata <- he_jobs_table(app_dir = DATA_DIR, first_seen_table = first_seen_table, on_missing = note_load_issue)
he_faculty_counts <- summarize_he_faculty_postings(ccdata$Title)

mapdata2_he <- read.csv(data_file("salarymap.csv"))
# ACS margins of error (edjobs 0.28.0): optional until the first run writes them.
for (col in c("Median_Household_Income_MOE", "Median_Gross_Rent_MOE", "Mining_Employment_Share_MOE")) if (!col %in% names(mapdata2_he)) mapdata2_he[[col]] <- NA_real_
mapdata2_he <- mapdata2_he %>%
  validate_and_pad_schema(c("Name", "Longitude", "Latitude", "Link", "Faculty_Avg_Salary",
                             "Faculty_Avg_Salary_Professor", "Faculty_Count", "Salary_Year",
                             "Salary_Source", "Faculty_Avg_Salary_Y1Ago", "Faculty_Avg_Salary_Y2Ago",
                             "County", "Median_Household_Income", "Median_Gross_Rent",
                             "Mining_Employment_Share", "Population_Change_Pct", "ACS_Year",
                             "Enrollment", "Enrollment_Change_Pct", "Pell_Recipient_Share", "Pell_Year"),
                           "salarymap.csv", on_missing = note_load_issue) %>%
  mutate(Salary_Year = as.character(Salary_Year), Pell_Year = as.character(Pell_Year))

# Institution faculty salary lookup for the Higher Ed Jobs Table
he_salary_lookup <- he_salary_lookup_table(mapdata2_he)

list2env(place_he_campuses(ccdata), environment())  # .Map_Name, he_campus_points, he_unplaced_n (edjobs 0.157.0)
# Postings shown at the main campus because they name no town in the state
# (a department or building, several sites, "United States", another state).
he_place_note <- if (any(!is.na(ccdata$Place_Basis))) paste0(
  "College postings are shown at the town the posting names (a branch campus, outreach center or field office). ",
  format(he_unplaced_n, big.mark = ","), " of ", format(nrow(ccdata), big.mark = ","),
  " current college postings don't name one Montana town (the job board gives a department, a building or no place, ",
  "or the job covers several sites or is out of state) and are shown at the institution's main campus.") else ""

ccdata <- ccdata %>%
  left_join(he_salary_lookup, by = c("Institution" = "Name")) %>%
  # Figure for the map's pay bands: posted pay, else the institution's IPEDS
  # faculty average on a full-time faculty posting, else its IPEDS average
  # for the posting's staff category.
  mutate(
    .faculty_avg = Appointment == "Faculty/instructor (non-adjunct)" & !is.na(Faculty_Avg_Salary),
    .fallback_value = ifelse(.faculty_avg, Faculty_Avg_Salary, Est_Pay),
    .fallback_unit = ifelse(.faculty_avg, "year", Est_Pay_Unit),
    .Pay_Value = posting_pay_value(Pay_Min, Pay_Max, Pay_Unit, .fallback_value, .fallback_unit)$value,
    .Pay_Unit = posting_pay_value(Pay_Min, Pay_Max, Pay_Unit, .fallback_value, .fallback_unit)$unit
  ) %>%
  select(Institution, Title, Location, Appointment, `Posted Pay`, `Typical pay (est.)`, `Avg. Salary, Full-Time Instructional Staff (IPEDS)`,
         `Posted / listed`, Link, .Pay_Value, .Pay_Unit, .Map_Name, .Job_Type, .Not_Marked)

hesum_he <- read.csv(data_file("allsum_he.csv")) %>%
  validate_and_pad_schema(c("Category", "Archive_Date", "Institution", "Job_Type", "sum"), "allsum_he.csv", on_missing = note_load_issue) %>%
  filter(Category != "Uncategorized")

hesum_he$Archive_Date <- as.Date(hesum_he$Archive_Date)
hesum_he <- latest_snapshot_per_week(hesum_he)

hesum_he <- hesum_he %>%
  tidyr::complete(Category, Archive_Date, Institution, Job_Type, fill = list(sum = 0))
he_dates <- sort(unique(hesum_he$Archive_Date))
hesum_he$Category <- as.factor(hesum_he$Category)

list2env(trend_aggregates(k12sum, hesum_he), environment())  # last_refreshed_date, k12sum_agg, hesum_he_agg

k12_timeline_value <- bounded_timeline_value(k12sum$Archive_Date)
he_timeline_value <- bounded_timeline_value(hesum_he$Archive_Date, days = WINDOW_WEEKS * 7)

#--------------------------------------------------
# Collapsed categories: edjobs k12_collapse_map / he_collapse_map (0.155.0), keyed on the
# classifier's own category values.
#--------------------------------------------------

k12nowsum_agg <- k12nowsum %>%
  mutate(Broad_Category = dplyr::recode(Broad_Category, !!!k12_collapse_map)) %>%
  group_by(Broad_Category, District) %>%
  summarize(Sum = sum(Sum), .groups = "drop")

henowsum_he_agg <- henowsum_he %>%
  mutate(Category = dplyr::recode(Category, !!!he_collapse_map)) %>%
  group_by(Category, Institution, Job_Type) %>%
  summarize(Sum = sum(Sum), .groups = "drop")

#--------------------------------------------------
# HE job-type colors (the category palettes are edjobs exports, 0.155.0).
#--------------------------------------------------

HE_JOB_TYPE_COLORS <- c(
  "Faculty/instructor (non-adjunct)" = "#2a78d6",
  "Adjunct/Part-Time"  = "#eb6834"
)

#--------------------------------------------------
# "New this week" -- row-level history, diffed against the previous
# archived run.
#--------------------------------------------------

k12_new_this_week <- find_k12_new_postings(k12_history)

if (!is.null(k12_recent)) k12_new_this_week <- find_k12_new_postings(k12_recent %>% mutate(District = relabel_employer(District)))

#--------------------------------------------------
# Combined map dataset -- one row per K-12 district or HE institution
# registered in this project's registries, merging each entity's
# location/salary reference data with a live current-openings count.
# Data_Coverage: "Full" (a structured job-board platform), "Partial" (a monitor
# of the district's own site) or OPI_ONLY_COVERAGE. There's no
# merged-entity vacancy-rate case (each Montana HE institution has its own
# independent IPEDS unitid) -- both of those pieces of Wyoming's app.R are
# simply absent below rather than adapted.
#--------------------------------------------------
list2env(k12_map_counts(combineddata, k12_new_this_week), environment())  # k12_current_counts, _sample_titles, _weekly_new

# Vacancy rate needs a minimum FTE (edjobs VACANCY_RATE_MIN_FTE, 10) to be a meaningful comparison. Since
# staffing comes from the crosswalk for every district (2026-11-09), 34 small
# districts (under 10 FTE) show no rate, and a district with 10-20 FTE can show
# a high one from a handful of postings (Frazer: 10 of 15).

DLI_SALARY_SOURCE_URL <- "https://lmi.mt.gov/Publications/index"

# The Districts tab's pay and budget columns, their map popup lines, the compare plot's bars and the footnote's
# state paragraphs (edjobs district_spec(), step 7 slice 3 part 3, 2026-11-21).
# Teacher_Avg_Salary and its 10th/90th percentile band (MT DLI Teacher Compensation Report), not a base salary plus
# prior year: see METHODS.md, "Pay", for why this is a different metric.
DISTRICT_SPEC <- district_spec(
  columns = list(
    district_column("Teacher Avg Salary (%s)", value = "Teacher_Avg_Salary", year_col = "Salary_Year",
                    year_fallback = "current year", card = "Teacher Avg Salary:"),
    district_column("Teacher Salary Range (10th-90th %ile)", range = c("Teacher_Salary_10th_Pctile", "Teacher_Salary_90th_Pctile"),
                    card = "Salary Band (10th-90th):"),
    district_column("Annual General Fund Budget (FY%s)", value = "Total_General_Fund_Expenditure", year_col = "Finance_FY",
                    year_fallback = "current fiscal year", card = "General Fund Budget:", card_section = "budget")
  ),
  popup_lines = list(
    district_popup_line("Teacher avg salary", "Teacher_Avg_Salary",
                        range = c("Teacher_Salary_10th_Pctile", "Teacher_Salary_90th_Pctile"), year_col = "Salary_Year")
  ),
  compare_bars = c("Teacher Avg Salary (MT DLI)" = "Teacher_Avg_Salary",
                   "County Median Household Income" = "Median_Household_Income"),
  compare_y_title = "Annual Compensation ($)",
  source_notes = list(
    district_source_note("Salary data:", "Salary_Source", year_col = "Salary_Year", url = DLI_SALARY_SOURCE_URL,
                         url_text = "lmi.mt.gov",
                         after = ". Average salary and 10th/90th percentile pay range (reflecting starting to senior teacher pay) — not a contract base salary."),
    district_source_note("General Fund expenditure:", "Finance_Source", year_col = "Finance_FY", year_format = "(FY%s).",
                         after = "This is total day-to-day operating spending, not per-pupil or per-teacher spending.")
  ),
  saipe_scope_note = ". District-level. For districts split between an elementary and a high-school district, this pools the two: children 5-17 in poverty summed over both districts, divided by their children 5-17 summed.",
  saipe_standin_note = "A private or tribal school has no Census poverty estimate of its own; it shows its surrounding district's estimate (marked \"Surrounding district\").",
  other_employers_note = helpText(
    "Employers that aren't public school districts are on the map too: special-education cooperatives and a",
    "hospital school (NCES Common Core of Data), the Northern Cheyenne Tribal School (CCD's Bureau of Indian",
    "Education schools) and private schools, whose teacher and student counts come from the NCES Private School",
    "Universe Survey, 2023-24 -- the newest edition, older than the public-district figures. No public source",
    "reports their teacher pay or budgets, so those stay blank.",
    tags$a(href = "https://nces.ed.gov/surveys/pss/", target = "_blank", "nces.ed.gov/surveys/pss")
  ),
  page_length = 18
)


# Map rows (edjobs k12_map_rows() / he_map_rows(), slice 4): Montana's own columns are its DLI teacher pay and OPI
# finance; its map has no Vacancy_Rate_Shared.
map_k12 <- k12_map_rows(mapdata2_k12, k12_current_counts, k12_sample_titles, k12_weekly_new, k12_teacher_current_counts,
                        columns = c("Teacher_Count", "Teacher_Salary_10th_Pctile", "Teacher_Avg_Salary",
                                    "Teacher_Salary_90th_Pctile", "Total_General_Fund_Expenditure", "Finance_FY",
                                    "Finance_Source"),
                        vacancy_rate_shared = FALSE)

# Current counts, sample titles and new-this-week counts per map dot; new-this-week postings are counted on the dot
# their current posting is on.
list2env(he_map_counts(ccdata, he_new_this_week), environment())  # he_current_counts, _sample_titles, _weekly_new

# Data_Coverage NA, not "Full": some Montana colleges are read by page scrapers (misc_college_scrapers.R), and the
# popup shows no badge for NA.
map_he <- he_map_rows(mapdata2_he, he_current_counts, he_sample_titles, he_weekly_new, he_faculty_current_counts,
                      vacancy_rate_shared = FALSE, data_coverage = NA_character_)

# One dot per branch campus or site with current postings: its own count,
# new-this-week and sample titles, its town's county context (the ACS figures
# a district in that county shows), and no institution-wide figures (salary,
# vacancy rate, enrollment), which stay on the main campus dot.
he_county_context <- he_county_context_table(map_k12, map_he)
# Data_Coverage NA, not "Full": some Montana colleges are read by page scrapers (misc_college_scrapers.R), and
# the popup shows no badge for NA.
map_he_campus <- he_campus_map_rows(he_campus_points, mapdata2_he, he_current_counts, he_sample_titles,
                                    he_weekly_new, he_county_context, data_coverage = NA_character_, vacancy_rate_shared = FALSE)
list2env(add_he_campus_dots(map_he, map_he_campus), environment())  # he_other_site_counts; map_he with the campus dots

list2env(map_scales(map_k12, map_he), environment())  # combined_map_data, vacancy_rate_domain, vacancy_rate_palette

map_county_choices <- county_choices(combined_map_data, "Montana")

#--------------------------------------------------
# UI (bslib / Bootstrap 5)
#--------------------------------------------------
# Each page's value is the old shinydashboard tabName, so the map's "View N matching jobs" link (nav_select) and the
# boot smoke test's set_inputs(sidebar_tabs = ...) keep working unchanged.
data_sources_footer <- sources_footer(
  "each employer's own job board (every posting links to it) and the Office of Public Instruction's Montana job board.",
  source_dates,
  published_data_note(DATA_DIR),
  tags$p(paste0("NCES Private School Universe Survey, 2023-24", footer_retrieved("NCES PSS", source_dates), ".")),
  tags$p(paste0("Montana Department of Labor & Industry, Labor Market Information, teacher pay from OPI's GEMS data", footer_retrieved("MT DLI", source_dates),
                "; Office of Public Instruction, school finance data files", footer_retrieved("OPI finance", source_dates), "."))
)

# The page frame, header CSS/JS and navbar are edjobs's dashboard_page() (slice 4).
ui <- dashboard_page(
  "Montana", footer = data_sources_footer,

  # ------------------ Global Introduction ------------------
  # Home tab: edjobs's home_tab_panel() (step 7 slice 2b), with Montana's K-12 coverage card.
  home_tab_panel("Montana", "each district's own job board, read twice a week, and the Office of Public Instruction's Montana job board.",
    last_refreshed_date, "Created by Mike Bostick",
    extra = dash_card(
      "Montana K-12 coverage", class = "border-warning",
      tags$p(
        "The K-12 Jobs Table combines postings from the job boards of ", sum(map_k12$Data_Coverage != OPI_ONLY_COVERAGE, na.rm = TRUE),
        " directly tracked districts and schools with Montana OPI's statewide Jobs for Teachers feed. ",
        "A job on both counts once: an OPI posting is checked, posting by posting, against the district's own board, and one that is the same opening ",
        "isn't counted again (the district's posting is marked \u201calso on OPI\u201d). OPI postings the district's board doesn't list count from OPI \u2014 ",
        "many districts post their teaching jobs only there \u2014 as do OPI postings for districts this dashboard doesn't read directly."
      ),
      tags$p(
        "OPI is a valuable statewide source, but its publication rules and coverage have not been independently verified as a complete census of Montana vacancies. ",
        "A job absent from this dashboard is not evidence that no vacancy exists."
      ),
      tags$p(
        class = "mb-0",
        "Districts this dashboard doesn't read directly appear on the Map and the Districts tab when they post on OPI, marked \u201c", OPI_ONLY_COVERAGE, "\u201d, with NCES location and staffing and the same salary, finance and Census context where those sources cover them. ",
        "Private and tribal schools, co-ops and other employers that post on OPI appear there too, marked the same way unless this dashboard reads their own board."
      ),
      # Boards that blocked the latest update's request (edjobs 0.160.0, BLOCKED_COVERAGE in salarymap2.csv): named
      # here until they answer again (Mike, 2026-12-03: keep them, tried every update, and say so).
      if (nzchar(blocked_note)) tags$p(class = "small text-muted mt-2 mb-0", blocked_note),
      tags$p(
        class = "small text-muted mt-2 mb-0",
        "Not included: Arrowhead Elementary School District #75 (Pray), whose website blocks automated requests; its openings are on ",
        tags$a(href = "https://arrowheadk8.com/careers/", target = "_blank", "its own careers page", .noWS = "after"), "."
      )
    )),

  # Map tab: the layout, filters and shared text are edjobs's map_tab_panel(); this is Montana's own text.
  map_tab_panel(
    "Montana",
    about = list(
      p("The map shows the ", sum(map_k12$Data_Coverage != OPI_ONLY_COVERAGE, na.rm = TRUE), " districts and schools whose job boards this dashboard reads, ",
        sum(map_k12$Data_Coverage == OPI_ONLY_COVERAGE, na.rm = TRUE), " districts and other employers it doesn't read that posted on OPI's statewide board in the latest update, and ",
        n_distinct(mapdata2_he$Name), " colleges (a branch campus or site with current postings gets its own marker)."),
      p("The K-12 Jobs Table also includes OPI's statewide \"Jobs for Teachers\" feed, but OPI coverage is not independently verified as a complete census of Montana vacancies. OPI postings are matched to districts through the district each posting's OPI page names; districts this dashboard doesn't read directly are mapped from those postings."),
      p("Circle size reflects current openings; color reflects teacher/faculty vacancy rate where available. Click a marker to jump to its filtered Jobs Table.")
    ),
    partial_note = paste0("A red \"Partial\" badge means that district's postings come from an automated monitor of the district's own site rather than a structured job-board platform (AppliTrack, SchoolSpring, TedK12, Tyler Portico, Red Rover) -- its current-openings count may be less complete or slower to reflect changes than a platform-monitored district's count. A \"", BLOCKED_COVERAGE, "\" badge means the district's own site refused the latest update's automated request, so only its postings on OPI's statewide board are counted until the site answers again."),
    map_note = "Shows the directly tracked districts and colleges, plus districts this dashboard doesn't read directly that post on OPI this week (marked in their popup). Circle size = current openings; color = vacancy rate. ",
    county_choices = map_county_choices, pay_bands = PAY_BANDS, he_place_note = he_place_note
  ),

  # ------------------ K-12 ------------------
  nav_menu(
    "K-12", icon = icon("school"),
    # K-12 Jobs tab: the layout and filters are edjobs's jobs_tab_panel(); this is Montana's pay note.
    jobs_tab_panel("k12", pay_note = list(POSTED_LISTED_NOTE, board_unchanged_note(sum(grepl("board unchanged since", combineddata$`Posted / listed`, ignore.case = TRUE))), " ", 
      old_opi_note(sum(endsWith(combineddata$`Posted / listed`, OLD_OPI_LABEL), na.rm = TRUE)), " ", paste0("Posted Pay is the pay the job posting itself states (hourly, daily, annual, or a season stipend, as written); blank where the posting gives no figure. ",
        "Typical pay (BLS est.) fills in where the posting states none: the Bureau of Labor Statistics' ",
        if (!is.na(oews_year)) paste0("May ", oews_year, " ") else "",
        "median pay for that role in the posting's region (hover for the role and area; OEWS, all employers, not just schools), so treat it as a regional estimate, not this job's offer. "),
        "Teacher salary columns reflect MT DLI Teacher Compensation data (Source: OPI GEMS) and are shown on teaching postings only; Montana publishes no district-level pay data for paraprofessional, bus driver, or other classified roles. OPI Jobs for Teachers rows show the district named on the posting's OPI page; Location keeps OPI's raw city."), last_seen = TRUE),
    # K-12 Districts tab: edjobs's k12_districts_panel() (step 7 slice 2b); this state's text and salary card.
    k12_districts_panel(sort(unique(mapdata2_k12$Name)), c("Billings Public Schools", "Kalispell Public Schools"),
      openings_note = "postings in this week's scrape (all job types) and those new since last week. Posting Data says where they come from: the district's own board, a monitor of its own site (Partial), or only OPI's statewide board (also where the district's board blocked the latest update).",
      directory_notes = tagList(
        p(tags$strong("Teacher pay: "), "average salary and the 10th-90th percentile range (Montana Department of Labor & Industry, from OPI's GEMS data). ", tags$strong("General Fund Budget: "), "the district's General Fund expenditure (OPI school finance data files)."),
        p(tags$strong("County, poverty and lunch: "), "county median household income, median rent, mining/energy share of jobs and 5-year population change (Census American Community Survey 5-year estimates, with 90% margins of error); school-age children in poverty (Census SAIPE), with its approximate 90% range; share of students eligible for free or reduced-price lunch (NCES Common Core of Data).")),
      directory_source = "see each group above; full definitions in the District Profiles download's (?) on the Data tab.",
      compare_blurb = "Select up to four school districts to evaluate staffing demand, DLI compensation benchmarks, and community demographics side-by-side.",
      salary_card = dash_card("Teacher Avg Salary & County Median Income", info = help_popover("Teacher pay and county income",
          p(tags$strong("Teacher Avg Salary: "), "the average salary of the district's teachers, for the school system the Montana Department of Labor & Industry reports it under (blank where it suppresses the figure or no system matches)."),
          p(tags$strong("County Median Income: "), "median household income in the district's county."),
          source = "Montana Department of Labor & Industry, Labor Market Information, teacher pay from OPI's GEMS data; Census American Community Survey 5-year estimates."),
        withSpinner(plotlyOutput("k12_compare_salary_plot", height = "360px"))),
      openings_source = "each district's own job board, and the Office of Public Instruction's Montana job board."),
    # K-12 Trends tab: edjobs's k12_trends_panel() (step 7 slice 2b). Montana adds its slider label and, under the multi-year chart (Mike 11-17: it explains the chart's earlier weeks), how OPI postings are de-duplicated against district boards (opi_reconcile.R, scripts/reconcile_opi_history.R; 2026-11-03).
    k12_trends_panel(k12nowsum, k12sum, k12_timeline_value, slider_label = TRUE,
      counting_note = tagList(
        tags$strong("How postings are counted: "),
        "a job listed on both a district's own board and Montana OPI's statewide board counts once. ",
        "Since November 3, 2026 each OPI posting is checked against the district's board using its description; ",
        "earlier weeks were recomputed the same way but from OPI's subject titles alone, so they may include roughly 30 ",
        "postings a week that OPI listed twice. ",
        # Stale board ads (edjobs flag_stale_board_postings(), 2026-11-24; history restated 2026-11-26; METHODS.md "Old board ads").
        "Board ads posted (or closing) before the July 1 that began the previous school year aren't counted, in any week shown (each week by its own date), except substitute pools and jobs districts advertise all year (bus drivers, paraprofessionals, custodians, food service, coaches).")),
    k12_spells_panel(durations_live = LISTING_DURATIONS_LIVE)
  ),

  # ------------------ Higher Ed ------------------
  nav_menu(
    "Higher Ed", icon = icon("building-columns"),
    # Higher Ed Jobs tab: the layout and filters are edjobs's jobs_tab_panel(); this is Montana's pay note.
    jobs_tab_panel("he", pay_note = list(POSTED_LISTED_NOTE, "Posted Pay is the pay the job posting itself states (hourly, annual, or per credit hour, as written); blank where the posting gives no figure. Typical pay (est.) fills in for staff postings that state none: the college's average pay for its full-time staff in that job category (IPEDS; hover for the category), not this job's offer. Avg. Salary, Full-Time Instructional Staff is the college's IPEDS average for full-time instructional staff on 9- to 12-month contracts, all ranks (via the Urban Institute), not this job's offer.")),
    # Higher Ed Colleges tab: edjobs's he_colleges_panel() (step 7 slice 2b); Montana's Salaries and County notes.
    he_colleges_panel(sort(unique(mapdata2_he$Name)), c("Montana State University", "University of Montana"),
      salaries_note = "IPEDS average salary of full-time instructional staff on 9- to 12-month contracts, all ranks.",
      county_note = "the college's county's median income, rent, mining/energy share of jobs and population trend (Census American Community Survey 5-year estimates)."),
    # Higher Ed Trends tab: edjobs's he_trends_panel() (step 7 slice 2b).
    he_trends_panel(henowsum_he, hesum_he, he_timeline_value),
    he_spells_panel(durations_live = LISTING_DURATIONS_LIVE)
  ),

  # ------------------ Data & community ------------------
  # Data tab: the layout and the text both states share are edjobs's data_tab_panel(); this is Montana's own text.
  data_tab_panel(
    tiles = list(
      data_tile("download_active_k12",
                "All current public school job openings in Montana with standardized titles, positions, locations, links, and district salary benchmarks.",
                sources = "each district's own job board and the Office of Public Instruction's Montana job board; Typical pay: BLS Occupational Employment and Wage Statistics; teacher salary columns: Montana Department of Labor & Industry."),
      data_tile("download_history_k12",
                paste0("Every teaching posting in every update since August 2026", rows_phrase(download_rows(data_file("k12jobanalysis.csv"))),
                       ", with subject categories. Teaching jobs only.")),
      data_tile("download_spells",
                "Each posting's first and last week on the boards this dashboard tracks, days listed, and subject flags (STEM, SPED, etc.). Not a time-to-fill measure: see the note on the Listing Duration tab."),
      data_tile("download_district_benchmarks",
                "District-level profiles: MT DLI salaries (10th/avg/90th), NCES teacher FTE & enrollment, student-to-teacher ratios, and Census poverty/rent.",
                heading = "District Profiles",
                sources = "Montana Department of Labor & Industry (teacher pay); OPI school finance data files; NCES Common Core of Data (via the Urban Institute); Census American Community Survey 5-year estimates and SAIPE."),
      data_tile("download_weekly_totals",
                paste0("Open posting counts per district at each update (twice a week), all job types",
                       rows_phrase(download_rows(data_file("k12_district_weekly_totals.csv"), latest_week = TRUE), "observations"),
                       ". Postings, not vacancies."),
                label = "Weekly Totals (CSV)"),
      data_tile("download_history_he",
                "Every faculty and adjunct posting in every update since August 2026 (no staff postings), across the Montana University System, community, tribal and private colleges."),
      data_tile("download_he_spells"),
      data_tile("download_he_benchmarks"),
      data_tile("download_he_weekly_totals",
                "Open posting counts per college at each update (twice a week), all job types. Postings, not vacancies."),
      data_tile("download_dictionary")
    ),
    dictionary = data_dictionary,
    provenance_rows = list(
      data_provenance_row(layer = "K-12 Active Vacancies",
                          source = "District job boards (AppliTrack, SchoolSpring, TedK12, Tyler Portico, Red Rover, district websites) + Montana OPI Jobs for Teachers",
                          cadence = "Twice weekly", badge = "success",
                          description = paste0("Postings on the job boards of ", sum(map_k12$Data_Coverage != OPI_ONLY_COVERAGE, na.rm = TRUE),
                                               " Montana districts and schools and on OPI's statewide board (which also covers districts without a board, co-ops and private and tribal schools), with a job listed on both counted once, board ads from before the previous school year left out (except substitute pools and jobs advertised all year), categorized, and linked to the posting.")),
      data_provenance_row(layer = "K-12 Historical Archive", source = "This project's archive (August 2026 onward)", cadence = "Twice weekly",
                          description = "Every update's postings, kept as raw snapshots and as the history files on this tab, for hiring over the school year by subject and place."),
      data_provenance_row(layer = "K-12 Teacher Compensation",
                          source = "Montana Dept of Labor & Industry (DLI) / OPI GEMS Certified Staff Collection", cadence = "Annual / Periodic",
                          description = paste0("Teacher pay (10th percentile, average and 90th percentile) from DLI's Teacher Compensation Report, its nine regional reports; ",
                                               sum(!is.na(mapdata2_k12$Teacher_Avg_Salary)), " districts on the map have a figure (blank where DLI suppresses it or no school system matches).")),
      data_provenance_row("ccd_staffing", layer = "District Staffing & Enrollment"),
      data_provenance_row("ipeds_pay",
                          description = "Average salaries of full-time instructional staff on 9- to 12-month contracts (all ranks and full professor rank) for Montana University System campuses and community, tribal and private colleges."),
      data_provenance_row("county"),
      data_provenance_row("student_need")
    ),
    citation = "Bostick, M. (2026). Montana Education Jobs Dashboard: Longitudinal Staffing Demand, Compensation, and Socioeconomic Context. ",
    repo_url = "https://github.com/bostickmike/Montana-Education-Jobs-Dashboard"
  ),

  nav_spacer(),
  feedback_nav_item(FEEDBACK_REPO_DEFAULT)
)


#--------------------------------------------------
# Server
#--------------------------------------------------
server <- function(input, output, session) {
  # Outputs and observers both states share (edjobs dashboard_server_shared(), step 7 slice 1, 2026-11-21). This
  # state's own blocks follow and read the reactives it returns.
  shared <- dashboard_server_shared(input, output, session,
                                    data = mget(dashboard_server_data_names(), inherits = TRUE),
                                    state_name = "Montana", feedback_repo = FEEDBACK_REPO_DEFAULT,
                                    timezone = "America/Denver",
                                    map_view = list(lng = -111.5, lat = 46.8, zoom = 7), he_page_length = 6,
                                    district_spec = DISTRICT_SPEC, durations_live = LISTING_DURATIONS_LIVE,
                                    presence_repo = "bostickmike/Montana-Education-Jobs-Dashboard")
  k12_not_marked_only <- shared$k12_not_marked_only
  selected_district <- shared$selected_district
  selected_k12_query <- shared$selected_k12_query
  selected_k12_type <- shared$selected_k12_type
  selected_pay_band <- shared$selected_pay_band
  map_filtered <- shared$map_filtered
  filtered_hesum <- shared$filtered_hesum

}

shinyApp(ui = ui, server = server)
