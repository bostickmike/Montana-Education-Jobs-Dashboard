# Loads the real app.R (with the real committed CSVs) into an isolated
# environment and exercises its reactives directly via shiny::testServer,
# rather than mocking data. Ported from the Wyoming Education Jobs
# Dashboard's test-app-reactives.R, adapted to Montana's actual app.R:
# reactive/output/input IDs here were verified by reading Mt_Ed_Jobs/app.R in
# full rather than assumed to match Wyoming's (most of them do carry over
# unchanged, since app.R's server-side structure was ported near-verbatim,
# but the data shape underneath -- columns, and two whole features -- did
# not). See the skip notes below for what was deliberately left out.
#
# Deliberately NOT ported from Wyoming's version, because Montana's app.R has
# no equivalent (confirmed by reading app.R, not assumed):
#   - Sheridan/Gillette shared-vacancy-rate tests -- Montana's map_he has no
#     merged-entity/Vacancy_Rate_Shared case at all (see app.R's comment
#     above combined_map_data: "no merged-entity vacancy-rate case (each
#     Montana HE institution has its own independent IPEDS unitid)").
#   - Superintendent-salary tests -- Montana has no superintendent salary
#     source; its K-12 salary shape is DLI's Teacher_Avg_Salary plus a
#     10th/90th percentile band, not WSBA's base-salary-plus-prior-year pair.
#
# Data_Coverage WAS added 2026-09-04 (k12_district_coverage_tiers() in
# misc_district_scrapers.R) -- see the test below. Montana's shape differs
# from Wyoming's on purpose: Wyoming hardcodes Data_Coverage = "Full" for
# every HE row (every HE institution there is on a genuine structured
# platform), but Montana has real heuristic HE scrapers too
# (misc_college_scrapers.R), so hardcoding "Full" for HE here would
# misrepresent about 10 of 23 institutions -- HE rows carry Data_Coverage =
# NA instead (no HE tier designed yet), not "Full".

skip_if_not_installed("shiny")

load_app <- function() {
  app_dir <- here::here("Mt_Ed_Jobs")
  skip_if_not(dir.exists(app_dir), "Mt_Ed_Jobs/ not found -- skipping app tests")
  old_wd <- setwd(app_dir)
  on.exit(setwd(old_wd), add = TRUE)

  env <- new.env()
  suppressMessages(sys.source("app.R", envir = env))
  env
}

# Copies the real Mt_Ed_Jobs/ app folder into a scratch tempdir, applies
# corrupt_fn to one file in the copy (not the real committed data), then
# loads app.R from there -- for testing the schema guard's behavior when a
# dataset is actually broken, without touching anything real.
load_app_with_corrupted_file <- function(file_name, corrupt_fn) {
  app_dir <- here::here("Mt_Ed_Jobs")
  skip_if_not(dir.exists(app_dir), "Mt_Ed_Jobs/ not found -- skipping app tests")

  scratch_dir <- withr::local_tempdir()
  file.copy(list.files(app_dir, full.names = TRUE), scratch_dir, recursive = TRUE)
  corrupt_fn(file.path(scratch_dir, file_name))

  old_wd <- setwd(scratch_dir)
  on.exit(setwd(old_wd), add = TRUE)

  env <- new.env()
  suppressMessages(sys.source("app.R", envir = env))
  env
}

test_that("HE longitudinal 'Total' view is not double-counted", {
  # Same shape of bug as Wyoming's original HE double-counting regression:
  # filtered_hesum() returns the entire hesum_he table (Total row + every
  # institution's row) whenever "Total" is selected, and he_windowed() must
  # drop the Total row before he_longitudinal_plot sums -- otherwise every
  # category is inflated exactly 2x.
  env <- load_app()

  shiny::testServer(env$server, {
    session$setInputs(
      inst_trend = "Total",
      he_category = sort(unique(env$hesum_he$Category)),
      he_scroll = c(min(env$hesum_he$Archive_Date), max(env$hesum_he$Archive_Date)),
      he_chart_type = "all",
      he_detail_level_trends = "detail"
    )

    windowed <- shared$he_windowed()
    expect_true(all(windowed$Institution != "Total"))

    latest_date <- max(windowed$Archive_Date)
    observed <- windowed %>%
      dplyr::filter(Archive_Date == latest_date) %>%
      dplyr::group_by(Category) %>%
      dplyr::summarize(sum = sum(sum), .groups = "drop")

    # hesum_he carries a Job_Type column (Instructor/Teacher/Faculty vs.
    # Adjunct/Part-Time Faculty); "All Jobs" mode sums across it, so the
    # expected total does too.
    expected <- env$hesum_he %>%
      dplyr::filter(Archive_Date == latest_date, Institution == "Total") %>%
      dplyr::group_by(Category) %>%
      dplyr::summarize(sum = sum(sum), .groups = "drop")

    merged <- dplyr::inner_join(observed, expected, by = "Category", suffix = c("_observed", "_expected"))
    expect_gt(nrow(merged), 0)
    expect_equal(merged$sum_observed, merged$sum_expected)
  })
})

test_that("K-12 longitudinal 'Total' view is not double-counted", {
  # Same shape of bug is structurally possible here too (filtered_k12sum()
  # also returns everything unfiltered for "Total") -- df_windowed() already
  # guards against it; this pins that guard in place.
  env <- load_app()

  shiny::testServer(env$server, {
    session$setInputs(
      district_trend = "Total",
      broad_category = sort(unique(env$k12sum$Broad_Category)),
      k12_scroll = c(min(env$k12sum$Archive_Date), max(env$k12sum$Archive_Date)),
      k12_detail_level_trends = "detail"
    )

    windowed <- shared$df_windowed()
    expect_true(all(windowed$Broad_Category %in% unique(env$k12sum$Broad_Category)))

    latest_date <- max(windowed$Archive_Date)
    observed <- windowed %>%
      dplyr::filter(Archive_Date == latest_date) %>%
      dplyr::group_by(Broad_Category) %>%
      dplyr::summarize(sum = sum(sum), .groups = "drop")

    expected <- env$k12sum %>%
      dplyr::filter(Archive_Date == latest_date, District == "Total") %>%
      dplyr::group_by(Broad_Category) %>%
      dplyr::summarize(sum = sum(sum), .groups = "drop")

    merged <- dplyr::inner_join(observed, expected, by = "Broad_Category", suffix = c("_observed", "_expected"))
    expect_gt(nrow(merged), 0)
    expect_equal(merged$sum_observed, merged$sum_expected)
  })
})

test_that("HE and K-12 reactives don't error across every institution/district", {
  env <- load_app()

  shiny::testServer(env$server, {
    for (inst in sort(unique(env$hesum_he$Institution))) {
      session$setInputs(inst_trend = inst, he_category = sort(unique(env$hesum_he$Category)),
                         he_scroll = c(min(env$hesum_he$Archive_Date), max(env$hesum_he$Archive_Date)),
                         he_chart_type = "all", he_detail_level_trends = "detail")
      expect_no_error(shared$he_windowed())
      expect_no_error(output$he_longitudinal_plot)
    }
    for (inst in sort(unique(env$henowsum_he$Institution))) {
      session$setInputs(
        inst_current = inst,
        he_detail_level_current = "detail",
        he_current_appointment = "all"
      )
      expect_no_error(output$he_current_trends_table)
    }

    for (d in sort(unique(env$k12sum$District))) {
      session$setInputs(district_trend = d, broad_category = sort(unique(env$k12sum$Broad_Category)),
                         k12_scroll = c(min(env$k12sum$Archive_Date), max(env$k12sum$Archive_Date)),
                         k12_detail_level_trends = "detail")
      expect_no_error(shared$df_windowed())
      expect_no_error(output$k12_longitudinal_plot)
    }
    for (d in sort(unique(env$k12nowsum$District))) {
      session$setInputs(district_current = d, k12_detail_level_current = "detail")
      expect_no_error(output$k12_current_trends_table)
    }
  })
})

test_that("Data_Coverage is carried through to combined_map_data, Full for real-platform K-12 districts, NA for HE", {
  # Regression for the disclosure feature added 2026-09-04: which platform a
  # district is scraped from used to live only in a registry column and code
  # comments, invisible to anyone using the dashboard. Montana's own shape
  # (see the header comment at the top of this file): K-12 rows are always
  # "Full" or "Partial", never NA; HE rows are always NA (no tier designed
  # for HE yet) -- the inverse of Wyoming's hardcoded HE "Full".
  env <- load_app()
  expect_true("Data_Coverage" %in% names(env$combined_map_data))

  k12 <- env$combined_map_data[env$combined_map_data$Type == "K-12 District", ]
  skip_if(nrow(k12) == 0, "no K-12 rows in committed data -- skipping")
  expect_false(any(is.na(k12$Data_Coverage)))
  # Districts we don't scrape that posted on OPI (opi_only_districts.csv)
  # carry their own label instead.
  # A district whose board refused automated requests carries edjobs::BLOCKED_COVERAGE (edjobs 0.160.0;
  # first seen in the rehearsal of 2026-12-05, so the 12-07 run would have failed here).
  # A board whose robots.txt disallows readers carries MT_ROBOTS_COVERAGE (state_config.R, edjobs 0.201.0; first in
  # the 12-14 run's data).
  expect_true(all(k12$Data_Coverage %in% c("Full", "Partial", env$OPI_ONLY_COVERAGE, edjobs::BLOCKED_COVERAGE,
                                           MT_ROBOTS_COVERAGE)))
  # A registry district carries it only when it has no board of its own (Platform "OPIOnly", e.g. Ulm).
  opi_only <- k12[k12$Data_Coverage == env$OPI_ONLY_COVERAGE, ]
  reg <- read.csv(here::here("k12_district_registry.csv"), stringsAsFactors = FALSE)
  expect_false(any(opi_only$Name %in% reg$District[reg$Platform != "OPIOnly"]))
  expect_true(all(reg$District[reg$Platform == "OPIOnly"] %in% opi_only$Name))

  he <- env$combined_map_data[env$combined_map_data$Type == "Higher Ed Institution", ]
  skip_if(nrow(he) == 0, "no HE rows in committed data -- skipping")
  # NA, except a college whose board robots.txt disallows (boards_not_read.csv; Flathead Valley CC, 2026-12-16).
  expect_true(all(is.na(he$Data_Coverage) | he$Data_Coverage == edjobs::ROBOTS_COVERAGE))

  k12_partial <- k12[k12$Data_Coverage == "Partial", ]
  skip_if(nrow(k12_partial) == 0, "no partial-coverage K-12 rows in committed data -- skipping")
  expect_true(nrow(k12_partial) > 0)
})

test_that("clean committed data produces no schema-guard issues", {
  env <- load_app()
  expect_equal(env$DATA_LOAD_ISSUES, character(0))
})

test_that("a dataset missing an expected column degrades instead of crashing app.R, and names the source", {
  # Regression for the "if something breaks, the dashboard should alert you
  # which data source is broken" pattern (ported from Wyoming) --
  # validate_and_pad_schema() is what turns a missing column into a padded
  # NA field plus a recorded issue, instead of app.R crashing at load time
  # with a bare "object 'Teachers_Total_FTE' not found" that names nothing.
  env <- load_app_with_corrupted_file("salarymap2.csv", function(path) {
    df <- read.csv(path)
    df$Teachers_Total_FTE <- NULL
    write.csv(df, path, row.names = FALSE)
  })

  expect_length(env$DATA_LOAD_ISSUES, 1)
  expect_match(env$DATA_LOAD_ISSUES, "salarymap2\\.csv is missing expected column\\(s\\): Teachers_Total_FTE")
  # The rest of the app still built successfully -- the missing column was
  # padded with NA rather than left absent, so downstream code that
  # references it by name (Vacancy_Rate's calculation) didn't hard-error.
  expect_true(is.data.frame(env$combined_map_data))
  expect_true(nrow(env$combined_map_data) > 0)
})

test_that("the Home-tab data-issue banner renders when there are load issues, and stays hidden when there aren't", {
  env <- load_app()
  shiny::testServer(env$server, {
    # req(FALSE) inside renderUI surfaces as a shiny.silent.error when the
    # output is accessed directly in testServer (rather than just quietly
    # returning NULL, as it would when rendered normally in a browser) --
    # that's the correct "nothing to show" signal here.
    expect_error(output$data_load_issues_banner, class = "shiny.silent.error")
  })

  broken_env <- load_app_with_corrupted_file("salarymap2.csv", function(path) {
    df <- read.csv(path)
    df$Teachers_Total_FTE <- NULL
    write.csv(df, path, row.names = FALSE)
  })
  shiny::testServer(broken_env$server, {
    expect_no_error(output$data_load_issues_banner)
    expect_false(is.null(output$data_load_issues_banner))
  })
})

test_that("Students_Per_Teacher is computed for both K-12 districts (vs. Teachers_Total_FTE) and HE institutions (vs. Faculty_Count)", {
  env <- load_app()
  expect_true(all(c("Enrollment", "Students_Per_Teacher") %in% names(env$combined_map_data)))

  he <- env$combined_map_data[env$combined_map_data$Type == "Higher Ed Institution", ]
  skip_if(nrow(he) == 0, "no HE rows in committed data -- skipping")
  expect_true(any(!is.na(he$Students_Per_Teacher)))
  he_values <- he$Students_Per_Teacher[!is.na(he$Students_Per_Teacher)]
  # Loose sanity range, not a tight real-world one -- just catching a
  # units/sign error, not asserting what a plausible ratio looks like.
  expect_true(all(he_values > 0 & he_values < 100))

  k12_with_fte <- env$combined_map_data[env$combined_map_data$Type == "K-12 District" &
                                           !is.na(env$combined_map_data$Vacancy_Denominator) &
                                           env$combined_map_data$Vacancy_Denominator > 0, ]
  skip_if(nrow(k12_with_fte) == 0, "no K-12 rows with teacher FTE in committed data -- skipping")
  expect_true(any(!is.na(k12_with_fte$Students_Per_Teacher)))
  # Loose sanity range -- real Montana districts in the committed data run
  # roughly 9-18 students per teacher; this bound exists to catch a
  # units/column mixup, not to assert what a plausible ratio looks like.
  real_values <- k12_with_fte$Students_Per_Teacher[!is.na(k12_with_fte$Students_Per_Teacher)]
  expect_true(all(real_values > 0 & real_values < 100))
})

test_that("Enrollment_Change_Pct is a real institution-level 5-year trend for HE, and NA (not missing) for K-12", {
  # Montana has real IPEDS enrollment-trend data for HE
  # (edjobs::fetch_ipeds_he_enrollment()) but no district-level enrollment-trend pull
  # for K-12 -- map_k12's mutate() hardcodes Enrollment_Change_Pct to
  # NA_real_ rather than leaving the column absent, distinct from
  # Population_Change_Pct (county-level, real for K-12 via the Census join).
  env <- load_app()
  expect_true("Enrollment_Change_Pct" %in% names(env$combined_map_data))

  he <- env$combined_map_data[env$combined_map_data$Type == "Higher Ed Institution", ]
  skip_if(nrow(he) == 0, "no HE rows in committed data -- skipping")
  expect_true(any(!is.na(he$Enrollment_Change_Pct)))
  # Loose sanity range -- a real 5-year FTE swing of more than 90% at any
  # Montana public HE institution would be implausible and more likely a
  # units error than genuine enrollment collapse/boom.
  he_values <- he$Enrollment_Change_Pct[!is.na(he$Enrollment_Change_Pct)]
  expect_true(all(he_values > -0.9 & he_values < 0.9))
  # Not every institution moved the same direction (real data, not a
  # hardcoded sign).
  expect_true(any(he_values > 0) && any(he_values < 0))

  k12 <- env$combined_map_data[env$combined_map_data$Type == "K-12 District", ]
  skip_if(nrow(k12) == 0, "no K-12 rows in committed data -- skipping")
  expect_true(all(is.na(k12$Enrollment_Change_Pct)))
})

test_that("Pell_Recipient_Share is real for HE (FSA) and NA (not missing) for K-12 (no SAIPE equivalent)", {
  # HE analogue of Child_Poverty_Rate (SAIPE, K-12-only) -- a different
  # federal program since SAIPE has no HE equivalent. map_he's salarymap.csv
  # join supplies real values; map_k12's mutate() hardcodes NA_real_.
  env <- load_app()
  expect_true(all(c("Pell_Recipient_Share", "Pell_Year") %in% names(env$combined_map_data)))

  he <- env$combined_map_data[env$combined_map_data$Type == "Higher Ed Institution", ]
  skip_if(nrow(he) == 0, "no HE rows in committed data -- skipping")
  expect_true(any(!is.na(he$Pell_Recipient_Share)))
  he_values <- he$Pell_Recipient_Share[!is.na(he$Pell_Recipient_Share)]
  expect_true(all(he_values > 0 & he_values < 1))

  k12 <- env$combined_map_data[env$combined_map_data$Type == "K-12 District", ]
  skip_if(nrow(k12) == 0, "no K-12 rows in committed data -- skipping")
  expect_true(all(is.na(k12$Pell_Recipient_Share)))
})

test_that("county-level Census context is present for both K-12 and HE, and sibling entities in the same county share values", {
  # Real per-county figures on both K-12 and HE rows (HE joined via
  # salarymap.csv's County column). Two entities that sit in the same county
  # must show the EXACT same county-level figures, not two different ones --
  # this is a county-level join, not an entity-level one.
  #
  # Unlike Wyoming (whose 9 public HE institutions each sit in a different
  # county, so WY's version of this test instead asserts no two HE rows
  # share a county), Montana genuinely has multiple HE institutions sharing
  # a county -- e.g. Great Falls College MSU and University of Providence
  # both sit in Cascade County; Montana Tech and Highlands College both sit
  # in Silver Bow County. So the HE check here mirrors the K-12 sibling
  # check (same-county rows must agree), not a uniqueness assertion.
  env <- load_app()
  census_cols <- c("Median_Household_Income", "Median_Gross_Rent", "Mining_Employment_Share", "Population_Change_Pct")
  expect_true(all(census_cols %in% names(env$combined_map_data)))

  he <- env$combined_map_data[env$combined_map_data$Type == "Higher Ed Institution", ]
  skip_if(nrow(he) == 0, "no HE rows in committed data -- skipping")
  expect_true(any(!is.na(he$Median_Household_Income)))

  he_with_income <- he[!is.na(he$Median_Household_Income), ]
  he_county_counts <- table(he_with_income$County)
  he_shared_counties <- names(he_county_counts[he_county_counts >= 2])
  skip_if(length(he_shared_counties) == 0, "no county with 2+ mapped HE institutions in committed data -- skipping")
  for (cty in he_shared_counties) {
    siblings <- he_with_income[he_with_income$County == cty, ]
    expect_equal(length(unique(siblings$Median_Household_Income)), 1)
  }

  k12 <- env$combined_map_data[env$combined_map_data$Type == "K-12 District", ]
  skip_if(nrow(k12) == 0, "no K-12 rows in committed data -- skipping")
  expect_true(any(!is.na(k12$Median_Household_Income)))

  siblings <- k12[k12$County == k12$County[which(!is.na(k12$Median_Household_Income))[1]] &
                    !is.na(k12$Median_Household_Income), ]
  skip_if(nrow(siblings) < 2, "no county with 2+ mapped K-12 districts in committed data -- skipping")
  expect_equal(length(unique(siblings$Median_Household_Income)), 1)
  expect_equal(length(unique(siblings$Mining_Employment_Share)), 1)
})

test_that("Child_Poverty_Rate is district-level (unlike the county-level Census columns), so sibling districts can genuinely differ", {
  # Unlike Median_Household_Income etc. (real county-level joins, correctly
  # identical for sibling districts), Child_Poverty_Rate is a real
  # DISTRICT-level SAIPE figure and two districts in the same county are NOT
  # expected to share it -- confirmed with real committed data (Bozeman
  # Public Schools and Belgrade School District 44 are both Gallatin County
  # but report different real child poverty rates: ~4.6% vs ~5.4%). Also
  # present (NA) on HE rows -- no HE analogue of SAIPE.
  env <- load_app()
  expect_true("Child_Poverty_Rate" %in% names(env$combined_map_data))

  he <- env$combined_map_data[env$combined_map_data$Type == "Higher Ed Institution", ]
  skip_if(nrow(he) == 0, "no HE rows in committed data -- skipping")
  expect_true(all(is.na(he$Child_Poverty_Rate)))

  k12 <- env$combined_map_data[env$combined_map_data$Type == "K-12 District", ]
  k12_with_rate <- k12[!is.na(k12$Child_Poverty_Rate), ]
  skip_if(nrow(k12_with_rate) == 0, "no K-12 rows with a child poverty rate in committed data -- skipping")
  expect_true(all(k12_with_rate$Child_Poverty_Rate >= 0 & k12_with_rate$Child_Poverty_Rate <= 1))

  gallatin <- k12_with_rate[k12_with_rate$County == "Gallatin County", ]
  skip_if(nrow(gallatin) < 2, "fewer than 2 mapped Gallatin County districts with a rate in committed data -- skipping")
  expect_true(length(unique(gallatin$Child_Poverty_Rate)) > 1)
})

test_that("HE Vacancy_Numerator counts only full-time faculty postings, not adjunct/part-time ones", {
  # Regression: he_faculty_current_counts used to count every current HE
  # posting (both Job_Types) into the vacancy-rate numerator, but
  # Faculty_Count (the denominator) is IPEDS's full-time-only figure --
  # mixing in adjunct/part-time postings overstated the rate. Confirmed
  # live impact before the fix: Flathead Valley Community College's
  # numerator dropped from 17 (all types) to 3 (full-time only).
  env <- load_app()
  facultydata <- read.csv(here::here("Mt_Ed_Jobs", "facultydata.csv"), fileEncoding = "UTF-8")
  facultydata <- facultydata[facultydata$Job_Type %in%
    c("Instructor/Teacher/Faculty", "Adjunct/Part-Time Faculty"), ]
  latest <- max(as.Date(facultydata$Archive_Date))
  latest_rows <- facultydata[as.Date(facultydata$Archive_Date) == latest, ]

  institutions <- unique(latest_rows$Institution)
  ft_only_count <- function(inst) sum(latest_rows$Institution == inst &
                                         latest_rows$Job_Type == "Instructor/Teacher/Faculty")
  all_type_count <- function(inst) sum(latest_rows$Institution == inst)

  # Real, committed data: at least one institution must have more adjunct
  # postings than full-time ones for this test to actually exercise the
  # fix, not just trivially pass because the two counts always agreed.
  differing <- Filter(function(inst) ft_only_count(inst) != all_type_count(inst), institutions)
  skip_if(length(differing) == 0,
          "no institution in committed data currently has both full-time and adjunct postings -- skipping")

  he <- env$combined_map_data[env$combined_map_data$Type == "Higher Ed Institution", ]
  for (inst in differing) {
    row <- he[he$Name == inst, ]
    skip_if(nrow(row) == 0, paste(inst, "not present in committed map data -- skipping"))
    expect_equal(row$Vacancy_Numerator, ft_only_count(inst), info = paste("institution:", inst))
  }
})

test_that("K-12 and HE comparator reactives and presets execute cleanly", {
  env <- load_app()
  shiny::testServer(env$server, {
    # Initial state tests
    session$setInputs(k12_compare_districts = c("Billings Public Schools", "Kalispell Public Schools"))
    expect_no_error(output$k12_compare_cards)
    expect_no_error(output$k12_compare_salary_plot)
    expect_no_error(output$k12_compare_enrollment_plot)
    expect_no_error(output$k12_compare_openings_plot)
    expect_no_error(output$k12_compare_jobs_table)
    # renderPlotly() shows an error in the page rather than raising it, so build the charts themselves.
    enrollment <- plotly::plotly_build(shared$k12_compare_bar_plot("Enrollment", "Students enrolled", "#34495e", ""))
    openings <- plotly::plotly_build(shared$k12_compare_bar_plot("CurrentCount", "Active openings", "#e74c3c", ""))
    expect_equal(length(enrollment$x$data[[1]]$y), 2)
    expect_equal(as.character(enrollment$x$data[[1]]$x), as.character(openings$x$data[[1]]$x))

    # Empty state handling
    session$setInputs(k12_compare_districts = character(0))
    expect_no_error(output$k12_compare_cards)
    expect_no_error(output$k12_compare_salary_plot)
    expect_no_error(output$k12_compare_enrollment_plot)
    expect_no_error(output$k12_compare_openings_plot)
    expect_no_error(output$k12_compare_jobs_table)

    # Preset button triggers
    session$setInputs(k12_comp_preset_top = 1)
    session$setInputs(k12_comp_preset_largest = 1)
    session$setInputs(k12_comp_preset_clear = 1)

    # HE comparator
    session$setInputs(he_compare_insts = c("Montana State University", "University of Montana"))
    expect_no_error(output$he_compare_cards)
    expect_no_error(output$he_compare_salary_plot)
    expect_no_error(output$he_compare_openings_plot)
    expect_no_error(output$he_compare_jobs_table)

    session$setInputs(he_compare_insts = character(0))
    expect_no_error(output$he_compare_cards)
    expect_no_error(output$he_compare_salary_plot)
    expect_no_error(output$he_compare_openings_plot)
    expect_no_error(output$he_compare_jobs_table)

    session$setInputs(he_comp_preset_top = 1)
    session$setInputs(he_comp_preset_clear = 1)
  })
})

test_that("Map multi-dimensional filters and reset reactive controls function without error", {
  env <- load_app()
  shiny::testServer(env$server, {
    # Default state
    session$setInputs(
      map_types = c("K-12 District", "Higher Ed Institution"),
      map_county = "all",
      map_salary_tier = "all",
      map_urgency = "all"
    )
    initial_df <- map_filtered()
    expect_true(nrow(initial_df) > 0)
    # A college not read (robots.txt) stays on the map with no figures: NA, not 0.
    expect_true(all(initial_df$CurrentCount > 0 | (is.na(initial_df$CurrentCount) & initial_df$Data_Coverage %in% edjobs::ROBOTS_COVERAGE)))
    expect_no_error(output$map_filter_count)

    # Employer Type filter: K-12 only
    session$setInputs(map_types = c("K-12 District"))
    k12_only <- map_filtered()
    expect_true(nrow(k12_only) > 0)
    expect_true(all(k12_only$Type == "K-12 District"))

    # Employer Type filter: Higher Ed only
    session$setInputs(map_types = c("Higher Ed Institution"))
    he_only <- map_filtered()
    expect_true(nrow(he_only) > 0)
    expect_true(all(he_only$Type == "Higher Ed Institution"))

    # County filter: Missoula County
    missoula_county <- grep("Missoula", env$map_county_choices, value = TRUE)[1]
    session$setInputs(
      map_types = c("K-12 District", "Higher Ed Institution"),
      map_county = missoula_county
    )
    missoula_df <- map_filtered()
    expect_true(nrow(missoula_df) > 0)
    expect_true(all(missoula_df$County == missoula_county))

    # Pay bands: each dot keeps only its postings in the band (compared in
    # their own unit), and its count is exactly those postings.
    for (band in names(env$PAY_BANDS)) {
      session$setInputs(map_county = "all", map_salary_tier = band)
      b <- map_filtered()
      expect_true(all(b$SearchActive & b$DisplayCount > 0 & b$DisplayCount <= b$CurrentCount), info = band)
      k12_dots <- b[b$Type == "K-12 District", ]
      in_band <- env$combineddata[edjobs::in_pay_band(env$combineddata$.Pay_Value, env$combineddata$.Pay_Unit, band, env$PAY_BANDS), ]
      expect_equal(sum(k12_dots$DisplayCount), sum(in_band$District %in% k12_dots$Name), info = band)
    }
    # The low annual band reaches paraprofessional postings -- the old filter's
    # one teacher figure per district never put them there.
    low_annual <- names(env$PAY_BANDS)[vapply(env$PAY_BANDS, function(b) b$unit == "year" && b$lo == 0, logical(1))]
    low <- env$combineddata[edjobs::in_pay_band(env$combineddata$.Pay_Value, env$combineddata$.Pay_Unit, low_annual, env$PAY_BANDS), ]
    expect_gt(sum(low$Position == "Paraprofessional"), 0)

    # Posting volume filters
    session$setInputs(map_salary_tier = "all", map_urgency = "5_plus")
    v5 <- map_filtered()
    expect_true(nrow(v5) > 0)
    expect_true(all(v5$CurrentCount >= 5))

    session$setInputs(map_urgency = "2_plus")
    v2 <- map_filtered()
    expect_true(nrow(v2) > 0)
    expect_true(all(v2$CurrentCount >= 2))

    # "Has new" keeps exactly the places with a new posting. Compared with the unfiltered map rather than asking for
    # at least one row: with two updates a week, a few quiet days can leave none (WY, 11-20 to 11-23: 53 teaching
    # postings, none new), and the suite runs before each weekly run.
    session$setInputs(map_urgency = "all")
    v_all <- map_filtered()
    session$setInputs(map_urgency = "has_new")
    v_new <- map_filtered()
    expect_setequal(v_new$Name, v_all$Name[which(v_all$WeeklyNew > 0)])
    expect_true(all(v_new$WeeklyNew > 0))

    # Empty match state
    session$setInputs(map_types = character(0))
    empty_df <- map_filtered()
    expect_equal(nrow(empty_df), 0)
    expect_no_error(output$map_filter_count)

    # Reset trigger
    session$setInputs(map_filter_reset = 1)

    # Keyword / Position / Subject search on map
    session$setInputs(
      map_types = c("K-12 District", "Higher Ed Institution"),
      map_county = "all",
      map_salary_tier = "all",
      map_urgency = "all",
      map_search_keyword = "special ed"
    )
    sped_df <- map_filtered()
    expect_true(nrow(sped_df) > 0)
    expect_true(all(sped_df$MatchingCount > 0))
    expect_true(all(sped_df$SearchActive))
    expect_equal(sped_df$SearchQuery[1], "special ed")
    expect_no_error(output$map_filter_count)

    # Search for mathematics
    session$setInputs(map_search_keyword = "mathematics")
    math_df <- map_filtered()
    expect_true(nrow(math_df) > 0)
    expect_true(all(math_df$MatchingCount > 0))
    expect_true(all(math_df$SearchActive))
    expect_no_error(output$map_filter_count)

    # Search suggestion chip triggers execute cleanly
    expect_no_error(session$setInputs(map_chip_math = 1))
    expect_no_error(session$setInputs(map_chip_sped = 1))
    expect_no_error(session$setInputs(map_chip_clear = 1))

    # Zero match search query
    session$setInputs(map_search_keyword = "astronaut nonesuch 999xyz")
    zero_match_df <- map_filtered()
    expect_equal(nrow(zero_match_df), 0)
    expect_no_error(output$map_filter_count)

    # Clear query restores all
    session$setInputs(map_search_keyword = "")
    restored_df <- map_filtered()
    expect_equal(nrow(restored_df), nrow(initial_df))
    expect_false(restored_df$SearchActive[1])
  })
})

test_that("K-12 and HE quick filter buttons and new postings tables evaluate cleanly", {
  env <- load_app()
  shiny::testServer(env$server, {
    # Default: All Active Postings
    session$setInputs(k12_quick_filter = "all")
    expect_no_error(output$k12_jobs)

    # Filter to New This Week
    session$setInputs(k12_quick_filter = "new")
    expect_no_error(output$k12_jobs)

    # HE Default: All Active Postings
    session$setInputs(he_quick_filter = "all", he_table_appointment = "all")
    expect_no_error(output$he_jobs)

    # HE Filter to New This Week
    session$setInputs(he_quick_filter = "new")
    expect_no_error(output$he_jobs)

  })
})

test_that("map popup 'View matching jobs' carries the map search to the Jobs table", {
  env <- load_app()
  query <- "special ed"
  searchable <- paste(dplyr::coalesce(env$combineddata$Title, ""), dplyr::coalesce(env$combineddata$Position, ""))
  hits <- env$combineddata[match_job_query(searchable, query), , drop = FALSE]
  skip_if(nrow(hits) == 0, "no current postings match the test query")
  district <- names(sort(table(hits$District), decreasing = TRUE))[1]
  expected <- sum(hits$District == district)

  shiny::testServer(env$server, {
    session$setInputs(map_popup_view_jobs = list(entity = district, query = utils::URLencode(query, reserved = TRUE)))
    expect_equal(selected_district(), district)
    expect_equal(selected_k12_query(), query)
    df <- env$combineddata[env$combineddata$District == district, , drop = FALSE]
    shown <- df[match_job_query(paste(dplyr::coalesce(df$Title, ""), dplyr::coalesce(df$Position, "")), selected_k12_query()), ]
    expect_equal(nrow(shown), expected)

    # Any other route to the Jobs tab (home-page employer links) drops the map search.
    session$setInputs(popup_view_jobs = district)
    expect_null(selected_k12_query())
  })
})


test_that("a college posting placed at another town gets its own map dot, and the counts still add up", {
  # Campus dots (edjobs place_he_postings(), 2026-11-16): one posting moved to a made-up town in a real county.
  inst <- NULL
  env <- load_app_with_corrupted_file("hedata.xlsx", function(path) {
    h <- as.data.frame(readxl::read_excel(path))
    inst <<- h$Institution[1]
    h$Campus_Town <- NA_character_; h$Campus_County <- NA_character_
    h$Campus_Latitude <- NA_real_; h$Campus_Longitude <- NA_real_; h$Place_Basis <- "main"
    h$Campus_Town[1] <- "Testville"; h$Place_Basis[1] <- "other_town"
    h$Campus_County[1] <- utils::read.csv(file.path(dirname(path), "salarymap.csv"))$County[1]
    h$Campus_Latitude[1] <- 45; h$Campus_Longitude[1] <- -107
    h$Place_Basis[2] <- "no_town"
    writexl::write_xlsx(h, path)
  })
  m <- env$combined_map_data
  he <- m[m$Type == "Higher Ed Institution", ]
  campus <- he[he$Name == paste0(inst, " (Testville)"), ]
  expect_equal(nrow(campus), 1)
  expect_equal(campus$CurrentCount, 1L)
  expect_equal(campus$Campus_Of, inst)
  expect_true(is.na(campus$Vacancy_Rate))
  expect_false(is.na(campus$Median_Household_Income))
  expect_equal(sum(he$CurrentCount), nrow(env$ccdata))
  expect_equal(he$CurrentCount[he$Name == inst], sum(env$ccdata$Institution == inst) - 1L)
  expect_match(he$Campus_Note[he$Name == inst], "Plus 1 opening at other campuses")
  expect_false(anyDuplicated(m$Name) > 0)
  expect_match(env$he_place_note, paste0("^College postings .* 1 of ", nrow(env$ccdata), " current"))

  shiny::testServer(env$server, {
    session$setInputs(map_popup_view_jobs = list(entity = campus$Name, query = "", band = ""))
    expect_equal(shared$selected_institution(), campus$Name)
  })
})

test_that("Home job-type tables agree with the pipeline's per-run totals, and a click filters the Jobs table", {
  # Plan 2026-11-17_home-job-types-plan.md, piece C: the app's .Not_Marked flag and the pipeline's
  # k12_/he_jobtype_weekly_totals.csv make the same edjobs call, so this week's counts must match the latest run.
  env <- load_app()
  k12_latest <- env$k12_jobtype_weekly_totals %>% dplyr::filter(Archive_Date == max(Archive_Date))
  app_k12 <- table(env$combineddata$Position[env$combineddata$.Not_Marked])
  expect_equal(as.integer(app_k12[k12_latest$Job_Type[k12_latest$n_not_marked > 0]]),
               as.integer(k12_latest$n_not_marked[k12_latest$n_not_marked > 0]))
  he_latest <- env$he_jobtype_weekly_totals %>% dplyr::filter(Archive_Date == max(Archive_Date))
  expect_equal(sum(env$ccdata$.Not_Marked), sum(he_latest$n_not_marked))
  expect_false(any(c(".Not_Marked", ".Job_Type") %in% names(env$combineddata %>% dplyr::select(-dplyr::any_of(get("HIDDEN_COLS", envir = env))))))

  shiny::testServer(env$server, {
    for (id in c("top_k12_job_types", "top_he_job_types", "top_k12_districts", "top_he_institutions")) {
      expect_true(nzchar(output[[id]]), info = id)
    }
    top_type <- names(sort(app_k12, decreasing = TRUE))[1]
    expect_match(output$top_k12_job_types, top_type, fixed = TRUE)
    session$setInputs(jobtype_view_k12 = top_type)
    expect_equal(selected_k12_type(), top_type)
    expect_null(selected_district())
    expect_match(output$k12_filter_status$html, top_type, fixed = TRUE)
    # An employer link drops the type filter.
    session$setInputs(popup_view_jobs = env$combineddata$District[1])
    expect_null(selected_k12_type())
    he_type <- names(sort(table(env$ccdata$.Job_Type[env$ccdata$.Not_Marked]), decreasing = TRUE))[1]
    session$setInputs(jobtype_view_he = he_type)
    expect_equal(shared$selected_he_type(), he_type)
  })
})

test_that("Home switch: tables, sparklines and the Jobs links count the same postings, on and off", {
  # Plan 2026-11-18_sparkline-basis/PLAN.md: the district/college totals carry n_not_marked from the same edjobs call
  # as the app's .Not_Marked, so this week's per-employer counts match the latest run's, both ways.
  env <- load_app()
  latest <- function(t) t[t$Archive_Date == max(t$Archive_Date), ]
  k12_t <- latest(env$k12_district_weekly_totals)
  app_all <- table(env$combineddata$District)
  app_nm <- table(env$combineddata$District[env$combineddata$.Not_Marked])
  expect_equal(sum(k12_t$n_not_marked), sum(env$combineddata$.Not_Marked))
  expect_equal(as.integer(app_nm[k12_t$District[k12_t$n_not_marked > 0]]), as.integer(k12_t$n_not_marked[k12_t$n_not_marked > 0]))
  expect_true(all(k12_t$n_not_marked <= k12_t$n))
  he_t <- latest(env$he_institution_weekly_totals)
  expect_equal(sum(he_t$n_not_marked), sum(env$ccdata$.Not_Marked))
  expect_false(anyNA(env$k12_district_weekly_totals$n_not_marked))
  expect_false(anyNA(env$he_institution_weekly_totals$n_not_marked))

  cell <- function(html, name, n) grepl(paste0(">", gsub("([.()|+?*^$\\[\\]{}\\\\])", "\\\\\\1", name, perl = TRUE),
                                              "</a> </td>\\s*<td[^>]*> *", n, " *</td>"), html, perl = TRUE)
  top1 <- function(tab) { o <- sort(tab, decreasing = TRUE); list(name = names(o)[1], n = as.integer(o[1])) }
  shiny::testServer(env$server, {
    # Default (switch not yet sent by the browser = on): not-marked counts and sparkline column.
    expect_true(shared$home_not_marked())
    expect_equal(shared$home_count_col(), "n_not_marked")
    t_on <- top1(app_nm)
    expect_true(cell(output$top_k12_districts, t_on$name, t_on$n), info = t_on$name)
    session$setInputs(popup_view_jobs = t_on$name)
    expect_equal(selected_district(), t_on$name)
    expect_true(k12_not_marked_only())
    expect_match(output$k12_filter_status$html, "excluding substitutes", fixed = TRUE)
    type_on <- names(sort(table(env$combineddata$Position[env$combineddata$.Not_Marked]), decreasing = TRUE))[1]
    session$setInputs(jobtype_view_k12 = type_on)
    expect_true(k12_not_marked_only())
    session$setInputs(clear_k12_type = 1)
    expect_false(k12_not_marked_only())

    # Off: every posting, the n column, and the links open the unfiltered Jobs table.
    session$setInputs(home_not_marked = FALSE)
    expect_equal(shared$home_count_col(), "n")
    t_off <- top1(app_all)
    expect_true(cell(output$top_k12_districts, t_off$name, t_off$n), info = t_off$name)
    he_off <- top1(table(env$ccdata$Institution))
    expect_true(cell(output$top_he_institutions, he_off$name, he_off$n), info = he_off$name)
    type_off <- names(sort(table(env$combineddata$Position), decreasing = TRUE))[1]
    expect_match(output$top_k12_job_types, gsub("/", "/<wbr>", type_off, fixed = TRUE), fixed = TRUE)
    session$setInputs(jobtype_view_k12 = type_off)
    expect_false(k12_not_marked_only())
    expect_false(grepl("excluding", output$k12_filter_status$html, fixed = TRUE))
    session$setInputs(popup_view_jobs = t_off$name)
    expect_false(k12_not_marked_only())
    he_type <- names(sort(table(env$ccdata$.Job_Type), decreasing = TRUE))[1]
    session$setInputs(jobtype_view_he = he_type)
    expect_false(shared$he_not_marked_only())

    # Back on; a map popup link never carries the switch.
    session$setInputs(home_not_marked = TRUE)
    session$setInputs(jobtype_view_he = he_type)
    expect_true(shared$he_not_marked_only())
    expect_match(output$he_filter_status$html, "excluding adjunct", fixed = TRUE)
    session$setInputs(map_popup_view_jobs = list(entity = t_on$name, query = "", band = ""))
    expect_false(k12_not_marked_only())
    expect_false(shared$he_not_marked_only())
  })
})

test_that("OPI postings from before this school year are labeled, still counted, and noted", {
  # claude-notes/2026-11-22_opi-spring: OPI keeps "Open Until Filled" postings up after they're filled; the
  # dashboard counts them (OPI still lists them) but labels them (Mike 11-23, option 2).
  env <- load_app()
  expect_equal(env$school_year_start(as.Date(c("2026-11-19", "2027-03-02", "2026-07-01", "2026-06-30"))),
               as.Date(c("2026-07-01", "2026-07-01", "2026-07-01", "2025-07-01")))
  expect_equal(env$is_old_opi_posting(
    c(env$OPI_SOURCE, env$OPI_SOURCE, env$OPI_SOURCE, "Billings district site (direct board)", env$OPI_SOURCE, NA),
    c("2026-06-30", "2026-07-01", "", "2026-05-01", NA, "2026-05-01"),
    "2026-11-19"),
    c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
  # Not in July and August: spring postings for the coming year are likely still open then.
  expect_false(env$is_old_opi_posting(env$OPI_SOURCE, "2026-05-01", "2026-08-31"))
  expect_true(env$is_old_opi_posting(env$OPI_SOURCE, "2026-05-01", "2026-09-01"))
  # Each value is read as ISO on its own: a non-ISO first value doesn't blank the rest.
  expect_equal(env$is_old_opi_posting(env$OPI_SOURCE, c("11/13/2026", "2026-05-01"), "2026-11-19"), c(FALSE, TRUE))

  raw <- read.csv(here::here("Mt_Ed_Jobs", "combinedclean.csv"), colClasses = "character")
  raw <- raw[!duplicated(raw$Posting_ID), ]
  expected <- sum(env$is_old_opi_posting(raw$Posting_Source, raw$date_posted, raw$Archive_Date))
  labeled <- endsWith(env$combineddata$`Posted / listed`, env$OLD_OPI_LABEL)
  expect_equal(sum(labeled), expected)
  # Labeled, not dropped: every row is still in the table.
  expect_equal(nrow(env$combineddata), nrow(raw))
  expect_true(all(env$combineddata$Source[labeled] == env$OPI_SOURCE))
  # The label follows the date the column already showed ("2026-05-29", "Listed since 2026-05-26").
  expect_true(all(grepl("\\d{4}-\\d{2}-\\d{2} \u00b7 may be filled$", env$combineddata$`Posted / listed`[labeled])))
  expect_match(env$old_opi_note(expected), paste0("^", expected, " OPI postings"))
  expect_identical(env$old_opi_note(0), "")
})
