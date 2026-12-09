# OPI Jobs for Teachers vs. this project's direct scrapes (Montana only).
#
# The rule (user's, 2026-11-02, refined 2026-11-03): the direct scrape is
# trusted; OPI fills gaps and serves as quality control. De-duplication is
# per posting, not per district: a district's board often lists only some of
# its jobs (37 districts post their teaching jobs only on OPI), so an OPI
# posting is dropped only when it is the same opening as a specific board
# posting. A missed match double counts that job; the matcher is measured
# against hand-labeled postings (test-opi-matcher.R).
#
#   1. OPI posting at a district we scrape that is the same opening as a
#      specific posting on its board (match_opi_postings(), opi_matcher.R)
#      -> not a separate row; the board posting is flagged Also_On_OPI.
#   2. OPI posting at a district we scrape with no matching board posting ->
#      counted (decided posting by posting, user's rule 2026-11-03: many
#      districts post certified jobs only on OPI); listed in the QC report.
#   OPI's own repeat listings of one job (same district, same description)
#   count once.
#   3. OPI posting at a real public district we don't scrape -> counted,
#      labeled with that district (one map entity per town), and listed as an
#      adoption candidate (a direct scrape to set up).
#   4. Our scrape of a district returned nothing this week -> its OPI
#      postings fill in (relabeled to the registry district) and are listed in
#      the QC report too (likely a broken scraper).
#   5. A registry district with no board of its own (Platform "OPIOnly") ->
#      its OPI postings count under the registry district, not reported.
#   Employers outside CCD (private and tribal schools, co-ops) -> counted,
#      labeled with OPI's employer name, no map entity.
#
# Which district an OPI posting belongs to comes from its detail page's
# district name (OPI_District), which uses the same naming as NCES CCD's
# lea_name. build_mt_district_crosswalk() ties every CCD district to the
# registry district whose job board covers it, or to none. Rows without
# OPI_District (a failed detail fetch; raw archives before 2026-11-01) fall
# back to the town, conservatively: a town with any registry district counts
# as covered.

suppressMessages({
  library(dplyr)
})
# The posting-level matcher (opi_matcher.R).
if (!exists("match_opi_postings", mode = "function")) {
  source(if (file.exists("opi_matcher.R")) "opi_matcher.R" else here::here("opi_matcher.R"))
}

# Data_Coverage label of the OPI-only map entities (app.R shows it as the
# popup badge and in the District Summary's "Posting Data" column).
OPI_ONLY_COVERAGE <- "Postings via OPI's statewide board"
OPI_STATEWIDE_BOARD_URL <- "https://apps.opi.mt.gov/mtjobsforteachers/frmJobListingPublic.aspx"

# Board names OPI's detail pages use for public districts that CCD names
# differently (same pairs as opi_finance_scraper.R's OPI_DISTRICT_ALIASES,
# but pointing at CCD's lea_name).
OPI_CCD_ALIASES <- c(
  "Broadview K-12" = "Broadview H S",
  "Ophir K-12" = "Big Sky School K-12",
  "St. Ignatius HS" = "St Ignatius K-12 Schools",
  "Phillipsburg HS" = "Philipsburg K-12 Schools"
)

# OPI locations that name exactly one employer, for postings with no detail-page
# district (every archive before 2026-11-01, and a failed detail fetch since).
# Taken from the 2026-11-03 archive, where the same postings carry both OPI's
# location and its district; only places with one possible employer are listed
# (Box Elder, Eureka, Troy, Fairfield and "Itinerant" each have two or more, so
# they stay with the town rule). Keys are the location before any comma, in
# lower case with punctuation as spaces; values are OPI district names.
OPI_LEGACY_LOCATIONS <- c(
  "busby" = "Northern Cheyenne Trib HS",
  "vida" = "Vida Elem",
  "841 bear canyon road" = "LaMotte Elem",
  "10 miles north of troy" = "McCormick Elem",
  "wilsall" = "Shields Valley Elem",
  "montana city" = "Montana City Elem"
)

# Employers outside CCD whose own board is read directly (no registry row: no NCES LEAID). OPI's employer name ->
# the District their board postings carry. Their OPI postings are matched against that board posting by posting,
# like a registry district's (St. Labre's Trakstar board, fetch_st_labre_postings(), 2026-11-23).
OPI_NON_CCD_BOARDS <- c("St Labre Indian H S" = "St Labre Indian H S")

# District names reduced to the town/name part: "Bigfork H S", "Bigfork Elem"
# and "Bigfork School District 38" all -> "bigfork".
mt_district_stem <- function(x) {
  x <- tolower(as.character(x))
  x <- gsub("[^a-z0-9 ]+", " ", x)
  x <- gsub("\\b(elem|elementary|h s|hs|high|school|schools|schls|k 12|k12|public|pub|district|dist|co|county|unified|joint|sd|no|[0-9]+)\\b", " ", x)
  trimws(gsub("\\s+", " ", x))
}

is_high_school_lea <- function(x) grepl("\\bH ?S\\b|High School", x)

# One row per regular CCD district (agency_type 1, with schools). Columns:
# LEAID, OPI_District (CCD lea_name = OPI's naming), City, County, Latitude,
# Longitude, Teachers_Total_FTE, Enrollment, Registry_District (NA = we don't
# scrape it), Match_Rule, Map_Entity (registry name, or the OPI-only town
# group's name).
build_mt_district_crosswalk <- function(ccd_df, registry, split_map) {
  ccd <- ccd_df %>%
    filter(agency_type == 1, !is.na(number_of_schools), number_of_schools >= 1) %>%
    transmute(LEAID = as.character(leaid), OPI_District = trimws(lea_name),
              City = trimws(city_location), County = trimws(county_name),
              Latitude = as.numeric(latitude), Longitude = as.numeric(longitude),
              Teachers_Total_FTE = ifelse(is.na(teachers_total_fte) | teachers_total_fte < 0, NA_real_, teachers_total_fte),
              Enrollment = ifelse(is.na(enrollment) | enrollment < 0, NA_real_, enrollment))

  claim <- rbind(
    data.frame(OPI_District = ccd$OPI_District[match(as.character(registry$NCES_LEAID), ccd$LEAID)],
               Registry_District = registry$District, stringsAsFactors = FALSE),
    data.frame(OPI_District = unlist(split_map, use.names = FALSE),
               Registry_District = rep(names(split_map), lengths(split_map)), stringsAsFactors = FALSE)
  )
  claim <- unique(claim[!is.na(claim$OPI_District), , drop = FALSE])
  claim$City <- tolower(ccd$City[match(claim$OPI_District, ccd$OPI_District)])
  claim$Stem <- mt_district_stem(claim$OPI_District)

  # The registry's NCES id claims its own CCD row by LEAID, not by that row's
  # name: two districts are "Cottonwood Elem" (Gallatin and Hill), and a name
  # match let the registry's Hill County board claim Gallatin's (2026-11-09).
  # The hand split maps (names only) claim the rest by name.
  by_id <- registry$District[match(ccd$LEAID, as.character(registry$NCES_LEAID))]
  split_claim <- data.frame(OPI_District = unlist(split_map, use.names = FALSE),
                            Registry_District = rep(names(split_map), lengths(split_map)), stringsAsFactors = FALSE)
  by_name <- split_claim$Registry_District[match(ccd$OPI_District, split_claim$OPI_District)]
  ccd$Registry_District <- dplyr::coalesce(by_id, by_name)
  ccd$Match_Rule <- ifelse(is.na(ccd$Registry_District), NA_character_, "registry NCES id")
  for (i in which(is.na(ccd$Registry_District))) {
    same_city <- claim[claim$City %in% tolower(ccd$City[i]), , drop = FALSE]
    if (nrow(same_city) == 0) next
    stem <- mt_district_stem(ccd$OPI_District[i])
    hit <- same_city[nzchar(stem) & same_city$Stem == stem, , drop = FALSE]
    if (nrow(hit) > 0 && length(unique(hit$Registry_District)) == 1) {
      ccd$Registry_District[i] <- hit$Registry_District[1]
      ccd$Match_Rule[i] <- "same town and name"
      next
    }
    # A county/district high school in a town whose one registry district has
    # no high school of its own ("Custer County H S" with Miles City). A town
    # whose registry district already has one (Box Elder: Rocky Boy H S) is
    # left alone.
    if (is_high_school_lea(ccd$OPI_District[i]) && length(unique(same_city$Registry_District)) == 1 &&
        !any(is_high_school_lea(same_city$OPI_District))) {
      ccd$Registry_District[i] <- same_city$Registry_District[1]
      ccd$Match_Rule[i] <- "high school in a scraped town"
    }
  }

  # Districts we don't scrape: one map entity per town and name ("Box Elder
  # Elem" + "Box Elder H S" -> "Box Elder Elem / Box Elder H S").
  ccd$Map_Entity <- ccd$Registry_District
  free <- is.na(ccd$Registry_District)
  group_key <- paste(tolower(ccd$City), mt_district_stem(ccd$OPI_District))
  for (g in unique(group_key[free])) {
    idx <- which(free & group_key == g)
    ccd$Map_Entity[idx] <- paste(sort(ccd$OPI_District[idx]), collapse = " / ")
  }
  # A name CCD gives two districts ("Cottonwood Elem", Gallatin and Hill)
  # can't identify one from OPI's name alone. Keep the registry district's
  # row when there is one (so its OPI postings count as covered and are
  # never added next to our own scrape); otherwise drop the name.
  ambiguous <- ccd$OPI_District %in% ccd$OPI_District[duplicated(ccd$OPI_District)]
  keep_claimed <- ambiguous & !is.na(ccd$Registry_District) & ccd$Match_Rule == "registry NCES id"
  ccd <- ccd[!ambiguous | keep_claimed, , drop = FALSE]
  ccd <- ccd[!duplicated(ccd$OPI_District), , drop = FALSE]
  ccd[order(ccd$OPI_District), , drop = FALSE]
}

# Each registry district's CCD districts, from the crosswalk, for the map
# context sources that join by district (CCD staffing, OPI finance, SAIPE).
# The hand maps (MT_CCD_LEA_MAP etc.) were confirmed one district at a time but
# stopped at 33; the crosswalk covers every registry district it can tie to
# CCD (2026-11-09: 200 of 201, 110 with one district and 90 with an Elem + H S
# pair) and reproduces the hand maps exactly where both exist (FTE,
# enrollment, poverty rate and finance totals, 32 of 32). Hand entries win.
# crosswalk_lea_names(): CCD lea_names, which OPI's finance file uses too.
crosswalk_lea_names <- function(crosswalk, hand_map = list()) {
  r <- crosswalk[!is.na(crosswalk$Registry_District) & !is.na(crosswalk$OPI_District), , drop = FALSE]
  from_xw <- lapply(split(r$OPI_District, r$Registry_District), function(x) sort(unique(x)))
  c(hand_map, from_xw[setdiff(names(from_xw), names(hand_map))])
}

# crosswalk_counties(): each registry district's counties (normally one), for
# a source with no LEAID that names two districts alike ("Cottonwood Elem",
# Gallatin and Hill): OPI finance.
crosswalk_counties <- function(crosswalk) {
  r <- crosswalk[!is.na(crosswalk$Registry_District) & !is.na(crosswalk$County), , drop = FALSE]
  lapply(split(r$County, r$Registry_District), function(x) sort(unique(x)))
}

# crosswalk_leaids(): the same districts' NCES LEAIDs, for sources whose
# names differ from CCD's (SAIPE); districts in `exclude` are left out (the
# source's own hand map covers them).
crosswalk_leaids <- function(crosswalk, exclude = character(0)) {
  r <- crosswalk[!is.na(crosswalk$Registry_District) & !is.na(crosswalk$LEAID), , drop = FALSE]
  r <- r[!(r$Registry_District %in% exclude), , drop = FALSE]
  lapply(split(as.character(r$LEAID), r$Registry_District), function(x) sort(unique(x)))
}

# The crosswalk row for each OPI posting: by its detail page's district
# (aliases applied), else by town. Returns Registry_District, Map_Entity,
# In_CCD and Assign_Method per row.
assign_opi_districts <- function(opi_df, crosswalk, registry) {
  n <- nrow(opi_df)
  name <- if ("OPI_District" %in% names(opi_df)) trimws(as.character(opi_df$OPI_District)) else rep(NA_character_, n)
  name[!is.na(name) & !nzchar(name)] <- NA_character_
  norm <- function(x) trimws(gsub("[^a-z0-9]+", " ", gsub("\\bsaint\\b", "st", tolower(as.character(x)))))
  loc_key <- norm(sub(",.*$", "", if ("location" %in% names(opi_df)) opi_df$location else rep(NA_character_, n)))
  legacy <- is.na(name) & loc_key %in% names(OPI_LEGACY_LOCATIONS)
  name[legacy] <- unname(OPI_LEGACY_LOCATIONS[loc_key[legacy]])
  aliased <- ifelse(!is.na(name) & name %in% names(OPI_CCD_ALIASES), OPI_CCD_ALIASES[name], name)
  hit <- match(aliased, crosswalk$OPI_District)

  out <- data.frame(Registry_District = crosswalk$Registry_District[hit],
                    Map_Entity = crosswalk$Map_Entity[hit],
                    In_CCD = !is.na(hit),
                    Assign_Method = ifelse(!is.na(hit), "OPI district",
                                           ifelse(!is.na(name), "OPI district (not a CCD district)", NA_character_)),
                    OPI_District_Used = name,
                    stringsAsFactors = FALSE)
  own_board <- is.na(hit) & !is.na(name) & name %in% names(OPI_NON_CCD_BOARDS)
  out$Registry_District[own_board] <- unname(OPI_NON_CCD_BOARDS[name[own_board]])
  out$Map_Entity[own_board] <- out$Registry_District[own_board]
  out$Assign_Method[own_board] <- "OPI district (not a CCD district; its own board is read)"
  out$Assign_Method[legacy] <- paste(out$Assign_Method[legacy], "(from OPI location)")

  # No detail-page district: fall back to the town. Conservative on purpose:
  # a town with any registry district counts as that district's (so an OPI
  # posting can't be counted next to it), and a town with several resolves
  # to the most specific registry City match.
  town_rows <- which(is.na(name))
  if (length(town_rows) > 0) {
    # "Saint Ignatius" in OPI's location, "St. Ignatius" in the registry.
    reg_city <- norm(registry$City)
    xw_city <- norm(crosswalk$City)
    for (i in town_rows) {
      loc <- paste0(" ", norm(sub(",.*$", "", opi_df$location[i])), " ")
      reg_hits <- which(nzchar(reg_city) & vapply(reg_city, function(c) grepl(paste0(" ", c, " "), loc, fixed = TRUE), logical(1)))
      if (length(reg_hits) > 0) {
        reg_hits <- reg_hits[nchar(reg_city[reg_hits]) == max(nchar(reg_city[reg_hits]))]
        out$Registry_District[i] <- registry$District[reg_hits[1]]
        out$Map_Entity[i] <- registry$District[reg_hits[1]]
        out$In_CCD[i] <- TRUE
        out$Assign_Method[i] <- "town"
        next
      }
      xw_hits <- which(nzchar(xw_city) & vapply(xw_city, function(c) grepl(paste0(" ", c, " "), loc, fixed = TRUE), logical(1)))
      entities <- unique(crosswalk$Map_Entity[xw_hits])
      if (length(entities) == 1) {
        out$Map_Entity[i] <- entities
        out$In_CCD[i] <- TRUE
        out$Assign_Method[i] <- "town"
      } else {
        out$In_CCD[i] <- FALSE
        out$Assign_Method[i] <- "unresolved town"
      }
    }
  }
  out
}

# Registry districts with no job board of their own (Platform "OPIOnly"): kept in the registry for their map row,
# name and history, but nothing is scraped; their postings come from OPI's statewide board.
OPI_ONLY_PLATFORM <- "OPIOnly"
opi_only_registry_districts <- function(registry) {
  if (is.null(registry) || !all(c("District", "Platform") %in% names(registry))) return(character(0))
  registry$District[registry$Platform %in% OPI_ONLY_PLATFORM]
}

# Registry districts whose board returned rows this run, every one a standing substitute pool
# (edjobs STANDING_POOL_PATTERN: "Substitute Teacher", "Guest Teachers (substitutes)", "Custodial substitutes").
# A long-term substitute is a real fixed-term opening ("Long Term Substitute - Kindergarten", Olney-Bissell),
# not a pool. Districts whose page sends teaching jobs to OPI are never pool-only: their board's silence says
# nothing about a teaching posting (OPI_BOARD_DEFERS_TO_OPI).
OPI_STALE_POOL_REASON <- "stale OPI listing, district board lists only substitute pools"
# Employers whose own board has been checked to carry every opening, teaching and support alike, so an OPI posting
# over 60 days old that isn't on it has closed (Mike, 2026-11-23: a short list, one employer at a time after a check,
# not a rule for every board: 48 such postings at 24 other boards that list teacher jobs were left counting on the 11-23 archive). Quoted
# with what the check found.
OPI_STALE_COMPLETE_REASON <- "stale OPI listing, not on the employer's own board (which lists every opening)"
OPI_BOARD_IS_COMPLETE <- c(
  # https://stlabre.hire.trakstar.com/, read 2026-11-23: 38 openings (teachers, aides, coaches, cooks, clerks, dorm
  # staff) across its three schools; of St. Labre's six June OPI postings, the three still on the board match it
  # and the other three (HS Art, Career Counselor, VoTech/VoAg) are gone from it.
  "St Labre Indian H S" = "38 openings of every kind on 2026-11-23; 3 of its 6 OPI postings gone from it",
  # https://www.applitrack.com/billings/onlineapp/default.aspx: 53 to 75 openings every run since 2026-08-18, 13 to 21
  # teaching and 8 to 16 support. Its three June OPI postings (Math, Skyview assistant principal, West High social
  # studies) are gone from it; the district's July personnel report lists the math hire
  # (claude-notes/2026-11-26_spring-opi-filled/, checked 2026-11-26).
  "Billings Public Schools" = "teaching and support openings every run; its 3 June OPI postings gone from it, the math one hired in July",
  # https://svalleyk12.org/district/employment, read 2026-11-26: teachers (Early Literacy/Math, K-12 Art), a para,
  # maintenance and an occupational therapist. Its two June OPI postings (Special Education, 5th grade) are gone from
  # it, and the 2026-08-03 board minutes approve both contracts (same notes folder).
  "Shields Valley Public Schools" = "teaching and support openings; its 2 June OPI postings gone from it, both hired 2026-08-03"
)
# Postings a public record shows as filled (edjobs filled_record(), 0.103.0): one row per posting, each with its source.
MT_FILLED_RECORD_FILE <- "filled_postings_record.csv"
mt_filled_record <- function(file = MT_FILLED_RECORD_FILE) {
  path <- if (file.exists(file)) file else here::here(file)
  edjobs::filled_record(path)
}
OPI_LONG_TERM_SUB_PATTERN <- "(?i)long[- ]?term|\\bLTS\\b"
# Registry districts whose own job page says its teaching (or all) openings are on OPI's board, quoted as read.
OPI_BOARD_DEFERS_TO_OPI <- c(
  # https://www.independent.k12.mt.us/job-openings, read 2026-11-23
  "Independent School" = "For Certified Teaching Positions, check OPI's Jobs for Montana Teachers website",
  # https://sites.google.com/a/elysianschool.org/ely23/employment, read 2026-11-23
  "Elysian School District #23" = "For a complete list of our current openings please visit OPI's website"
)
pool_only_board_districts <- function(direct_df, defers_to_opi = names(OPI_BOARD_DEFERS_TO_OPI)) {
  if (is.null(direct_df) || nrow(direct_df) == 0 || !all(c("District", "title") %in% names(direct_df))) return(character(0))
  d <- direct_df[!is.na(direct_df$District), , drop = FALSE]
  if (nrow(d) == 0) return(character(0))
  t <- as.character(d$title)
  pool <- grepl(edjobs::STANDING_POOL_PATTERN, t, perl = TRUE) & !grepl(OPI_LONG_TERM_SUB_PATTERN, t, perl = TRUE)
  all_pool <- tapply(pool, d$District, all)
  setdiff(names(all_pool)[all_pool], defers_to_opi)
}

# TRUE where a posted date (ISO or OPI's m/d/Y) is more than 60 days before
# `today`; unknown dates are not stale.
opi_listing_is_stale <- function(date_posted, today, days = 60) {
  x <- trimws(as.character(date_posted))
  d <- suppressWarnings(as.Date(x, format = "%Y-%m-%d"))
  d2 <- suppressWarnings(as.Date(x, format = "%m/%d/%Y"))
  d[is.na(d)] <- d2[is.na(d)]
  !is.na(d) & d < (as.Date(today) - days)
}

# TRUE for an OPI row that repeats an earlier row's job: same entity (district /
# map entity / employer) and the same description (first 300 characters of
# its letters and digits). Rows without a description (archives before
# 2026-11-03) are never collapsed, since two real openings can share a title
# and date.
opi_duplicate_listing <- function(opi_df, entity) {
  d <- if ("OPI_Description" %in% names(opi_df)) as.character(opi_df$OPI_Description) else rep(NA_character_, nrow(opi_df))
  # Letters and digits only: OPI's repeat listings differ in stray
  # punctuation ("PE teacher. We may" vs "PE teacher We may", Richey).
  key <- substr(gsub(" +", " ", trimws(gsub("[^a-z0-9]+", " ", tolower(d)))), 1, 300)
  has <- !is.na(d) & nchar(key) >= 40
  out <- rep(FALSE, nrow(opi_df))
  out[has] <- duplicated(paste(entity, key)[has])
  out
}


# Applies the rule above to one week. Returns:
#   opi_keep  -- OPI rows that count (cases 3, 4, non-district employers),
#                District set to the registry district / map entity / OPI's
#                employer name
#   opi_dropped -- OPI rows at districts we scrape (cases 1, 2), District set
#                to that registry district; kept in the raw archive with
#                OPI_Counted = FALSE, never counted
#   direct_df -- direct rows, with Also_On_OPI
#   qc        -- OPI rows at districts we scrape that didn't match a direct
#                posting, plus fallback rows (cases 2 and 4)
#   adoption  -- OPI-only districts this week (case 3), with posting counts
# matchable: the board rows an OPI posting may be matched to. By default every
# row not flagged as a stale board ad (edjobs flag_stale_board_postings(),
# `Stale_Reason`; 2026-11-24): a district's 2024 "High School Principal" ad,
# still listed, mustn't stand in for its current OPI posting of the job. The
# flagged rows still count as the board having returned postings (an empty or
# pool-only board is judged on every row).
reconcile_opi_with_direct <- function(opi_df, direct_df, crosswalk, registry, today = Sys.Date(),
                                      stale_fallback = TRUE, complete_boards = names(OPI_BOARD_IS_COMPLETE),
                                      matchable = NULL, filled_record = NULL) {
  if (is.null(matchable)) {
    matchable <- if ("Stale_Reason" %in% names(direct_df)) !edjobs::is_stale_flagged(direct_df$Stale_Reason) else rep(TRUE, nrow(direct_df))
  }
  direct_df$Also_On_OPI <- rep(FALSE, nrow(direct_df))
  empty_qc <- data.frame(District = character(0), OPI_District = character(0), Title = character(0),
                         Date_Posted = character(0), Location = character(0), Discrepancy_Type = character(0),
                         Detected_Date = character(0), stringsAsFactors = FALSE)
  empty_adoption <- data.frame(Map_Entity = character(0), OPI_Districts = character(0), City = character(0),
                               County = character(0), Postings = integer(0), stringsAsFactors = FALSE)
  if (nrow(opi_df) == 0) {
    return(list(opi_keep = opi_df, opi_dropped = opi_df, direct_df = direct_df, qc = empty_qc,
                adoption = empty_adoption))
  }

  a <- assign_opi_districts(opi_df, crosswalk, registry)
  scraped <- !is.na(a$Registry_District)
  direct_active <- unique(direct_df$District[!is.na(direct_df$District)])
  # Listed on OPI over 60 days before the run: likely a stale listing.
  stale <- opi_listing_is_stale(opi_df$date_posted, today)
  # Our scrape returned nothing: OPI fills in, but only with recent postings
  # -- a correct zero (a district with no openings) shouldn't be replaced by
  # OPI listings nobody took down (Seeley Lake, 2026-11-02). Off for archived
  # weeks (stale_fallback = FALSE, opi_rule_for_archive()): judged against
  # today's registry, an old week's "empty scrape" is mostly a district not
  # adopted yet, whose spring postings were still open in August.
  active <- scraped & a$Registry_District %in% direct_active
  # A registry district with no job board of its own (Platform "OPIOnly": Ulm, whose site has none, 2026-11-21)
  # posts only on OPI, so an empty "scrape" there says nothing: its OPI postings count as they are, with no
  # 60-day limit and no "check the scraper" QC line.
  no_board <- scraped & a$Registry_District %in% opi_only_registry_districts(registry)
  empty_board <- scraped & !active & !no_board
  # A board that returned only standing substitute pools ("Substitute Teacher", "Guest Teachers (substitutes)")
  # says nothing about whether a teaching or para job is still open, so for the 60-day rule it counts as empty
  # (Mike, 2026-11-23; Hellgate's page: "NO current positions open ... Para Educators. Updated 9/15/26", while
  # its June OPI para postings still counted; Seeley Lake, the 60-day rule's own case, had gained a
  # "Substitute (All Areas)" row). The OPI posting must still fail to match a board row.
  pool_only <- scraped & active & a$Registry_District %in% pool_only_board_districts(direct_df)
  # OPI lists one job more than once (elementary and high-school district,
  # two schools): same district, same description -> one posting.
  dup <- opi_duplicate_listing(opi_df, ifelse(!is.na(a$Map_Entity), a$Map_Entity, as.character(opi_df$District)))

  # Posting by posting (user's rule, 2026-11-03): at a district whose board
  # returned postings, an OPI posting is dropped only when it is the same
  # opening as a specific board posting (match_opi_postings(),
  # opi_matcher.R); every other OPI posting counts.
  m <- rep(NA_integer_, nrow(opi_df))
  if (any(active & !dup)) {
    idx <- which(active & !dup)
    pick <- which(matchable %in% TRUE)
    m[idx] <- pick[match_opi_postings(opi_df[idx, , drop = FALSE], a$Registry_District[idx], direct_df[pick, , drop = FALSE])]
  }
  direct_df$Also_On_OPI[m[!is.na(m)]] <- TRUE
  # Which board row each OPI posting matched (.opi_matched_row -> the board
  # row's .board_row); attach_opi_matched_ids() turns it into the board
  # posting's Posting_ID once identities exist, for close_opi_lost_twins().
  direct_df$.board_row <- seq_len(nrow(direct_df))
  matched <- !is.na(m)
  stale_pool <- pool_only & !matched & !dup & stale & stale_fallback
  stale_complete <- active & !matched & !dup & stale & stale_fallback & !pool_only &
    a$Registry_District %in% complete_boards
  stale_empty <- (empty_board & stale & stale_fallback) | stale_pool | stale_complete
  # A posting a public record shows as filled (filled_postings_record.csv, edjobs filled_record(); 2026-11-26):
  # matched on the district it counts under, its OPI title and posted date, until the entry's Until date.
  filled_why <- if (is.null(filled_record) || nrow(opi_df) == 0) rep(NA_character_, nrow(opi_df)) else {
    under <- ifelse(!is.na(a$Registry_District), a$Registry_District,
                    ifelse(!is.na(a$Map_Entity), a$Map_Entity, as.character(opi_df$District)))
    edjobs::filled_record_reason(data.frame(District = under, title = as.character(opi_df$title),
                                            date_posted = substr(as.character(opi_df$date_posted), 1, 10),
                                            stringsAsFactors = FALSE), filled_record, today)
  }
  filled <- !is.na(filled_why) & !dup & !matched & !stale_empty
  covered <- dup | matched | stale_empty | filled  # not counted
  fallback <- empty_board & !covered               # counted: the board was empty
  unmatched <- active & !covered                   # counted: not on the district's board

  qc_rows <- unmatched | fallback | stale_empty
  qc <- if (any(qc_rows)) {
    data.frame(District = a$Registry_District[qc_rows],
               OPI_District = if ("OPI_District" %in% names(opi_df)) as.character(opi_df$OPI_District[qc_rows]) else NA_character_,
               Title = as.character(opi_df$title[qc_rows]),
               Date_Posted = as.character(opi_df$date_posted[qc_rows]),
               Location = as.character(opi_df$location[qc_rows]),
               Discrepancy_Type = ifelse(fallback[qc_rows],
                                         "Direct scrape returned no postings; OPI used instead (check the scraper)",
                                         ifelse(stale_complete[qc_rows],
                                                "Potential ghost posting on OPI (posted over 60 days ago; not on the employer's own board, which lists every opening; not used)",
                                         ifelse(stale_pool[qc_rows],
                                                "Potential ghost posting on OPI (posted over 60 days ago; the district's board lists only substitute pools, not used)",
                                         ifelse(stale_empty[qc_rows],
                                                "Potential ghost posting on OPI (posted over 60 days ago; our scrape returned nothing, not used)",
                                                ifelse(stale[qc_rows],
                                                       "On OPI, not on our scrape, counted from OPI (posted over 60 days ago)",
                                                       "On OPI, not on our scrape, counted from OPI (scraper miss or posted only on OPI)"))))),
               Detected_Date = as.character(today), stringsAsFactors = FALSE)
  } else empty_qc

  keep <- !covered
  opi_dropped <- opi_df[covered, , drop = FALSE]
  opi_dropped$District <- ifelse(!is.na(a$Registry_District), a$Registry_District,
                                 ifelse(!is.na(a$Map_Entity), a$Map_Entity, as.character(opi_df$District)))[covered]
  opi_dropped$OPI_Drop_Reason <- ifelse(filled, filled_why, ifelse(dup, "OPI duplicate listing", ifelse(matched, "same opening on district board",
                                        ifelse(stale_complete, OPI_STALE_COMPLETE_REASON,
                                        ifelse(stale_pool, OPI_STALE_POOL_REASON,
                                               "stale OPI listing, district board empty")))))[covered]
  opi_dropped$Also_On_OPI <- rep(FALSE, nrow(opi_dropped))
  opi_dropped$.opi_matched_row <- m[covered]
  opi_keep <- opi_df[keep, , drop = FALSE]
  label <- ifelse(!is.na(a$Registry_District), a$Registry_District, ifelse(!is.na(a$Map_Entity), a$Map_Entity,
                  ifelse(!is.na(a$Assign_Method) & startsWith(a$Assign_Method, "OPI district (not a CCD district)"),
                         a$OPI_District_Used, as.character(opi_df$District))))
  opi_keep$District <- label[keep]
  opi_keep$Also_On_OPI <- rep(FALSE, nrow(opi_keep))

  only <- !scraped & !is.na(a$Map_Entity)
  adoption <- if (any(only)) {
    data.frame(Map_Entity = a$Map_Entity[only],
               OPI_District = if ("OPI_District" %in% names(opi_df)) as.character(opi_df$OPI_District[only]) else NA_character_,
               stringsAsFactors = FALSE) %>%
      group_by(Map_Entity) %>%
      summarize(OPI_Districts = paste(sort(unique(na.omit(OPI_District))), collapse = " / "),
                Postings = n(), .groups = "drop") %>%
      mutate(City = crosswalk$City[match(Map_Entity, crosswalk$Map_Entity)],
             County = crosswalk$County[match(Map_Entity, crosswalk$Map_Entity)]) %>%
      select(Map_Entity, OPI_Districts, City, County, Postings) %>%
      arrange(desc(Postings), Map_Entity) %>%
      as.data.frame()
  } else empty_adoption

  list(opi_keep = opi_keep, opi_dropped = opi_dropped, direct_df = direct_df, qc = qc, adoption = adoption)
}

# ---- OPI postings whose board twin closed (Mike, 2026-11-10) ----
# Standard (11-09): a posting is open while a candidate can still apply. Every
# OPI apply route goes through the district (its board, its website, its
# office), so once the district takes down its own posting of the job, the
# OPI copy is closed too: 5 of 5 such postings checked live on 2026-11-10
# (claude-notes/2026-11-10_opi-matcher-11-10-check.md). The link is the one
# the matcher made in an earlier run; it is kept in the raw archive as
# OPI_Matched_Posting_ID and carried forward once the posting is closed.
OPI_TWIN_CLOSED_REASON <- "board posting closed (matched earlier)"

# After add_k12_posting_identity(): each OPI row the reconcile matched gets the
# Posting_ID of the board posting it matched; the helper columns go.
attach_opi_matched_ids <- function(df) {
  row_of <- if (".opi_matched_row" %in% names(df)) df$.opi_matched_row else rep(NA_integer_, nrow(df))
  board <- if (".board_row" %in% names(df)) df$.board_row else rep(NA_integer_, nrow(df))
  df$OPI_Matched_Posting_ID <- df$Posting_ID[match(row_of, board, incomparables = NA)]
  df$.opi_matched_row <- NULL
  df$.board_row <- NULL
  df
}

# For an archive written before OPI_Matched_Posting_ID existed: the matched
# board Posting_ID of each OPI row the archive itself dropped as "same opening
# on district board", recomputed with the current matcher (NA elsewhere).
# Needs the archive's OPI_Description (archives from 2026-11-03 on).
opi_matched_board_ids <- function(archive_df, crosswalk, registry) {
  out <- rep(NA_character_, nrow(archive_df))
  is_opi <- grepl("^OPI ", archive_df$Posting_Source) | is_opi_statewide_posting(archive_df$url)
  is_opi[is.na(is_opi)] <- FALSE
  if (!any(is_opi) || !"OPI_Description" %in% names(archive_df)) return(out)
  direct <- archive_df[!is_opi, , drop = FALSE]
  direct$District <- canonicalize_k12_district(direct$District)
  r <- reconcile_opi_with_direct(archive_df[is_opi, , drop = FALSE], direct, crosswalk, registry, stale_fallback = FALSE)
  ids <- r$direct_df$Posting_ID[match(r$opi_dropped$.opi_matched_row, r$direct_df$.board_row, incomparables = NA)]
  hit <- match(archive_df$Posting_ID, r$opi_dropped$Posting_ID)
  keep <- is_opi & !is.na(hit)
  if ("OPI_Drop_Reason" %in% names(archive_df)) keep <- keep & archive_df$OPI_Drop_Reason %in% "same opening on district board"
  out[keep] <- ids[hit[keep]]
  out
}

# current: this run's rows after identity (Posting_ID, Posting_Source, url,
# District, OPI_Counted, OPI_Drop_Reason, OPI_Matched_Posting_ID). previous:
# the previous run's archive rows (Posting_ID, OPI_Matched_Posting_ID). An OPI
# posting counted this run whose previous-run link names a board posting that
# is no longer on its board, at a district whose board returned postings this
# run (an empty or failed scrape is no evidence), stops counting. Rows the
# matcher links again this run are untouched (they are dropped as matched).
close_opi_lost_twins <- function(current, previous) {
  if (is.null(previous) || nrow(previous) == 0 || !"OPI_Matched_Posting_ID" %in% names(previous)) return(current)
  is_opi <- grepl("^OPI ", current$Posting_Source) | is_opi_statewide_posting(current$url)
  is_opi[is.na(is_opi)] <- FALSE
  prev_link <- previous$OPI_Matched_Posting_ID[match(current$Posting_ID, previous$Posting_ID)]
  prev_link[!is.na(prev_link) & !nzchar(prev_link)] <- NA_character_
  board_ids <- current$Posting_ID[!is_opi]
  active <- unique(current$District[!is_opi])
  counted <- current$OPI_Counted %in% c(TRUE, "TRUE")
  closed <- is_opi & counted & !is.na(prev_link) & !prev_link %in% board_ids & current$District %in% active
  current$OPI_Counted[closed] <- FALSE
  current$OPI_Drop_Reason[closed] <- OPI_TWIN_CLOSED_REASON
  current$OPI_Matched_Posting_ID[closed] <- prev_link[closed]
  attr(current, "opi_twins_closed") <- sum(closed)
  current
}

# The `previous` for close_opi_lost_twins(): every OPI posting's latest board
# link across all the given archives (oldest first), not just the last run's.
# With the last run alone, a link was lost whenever one run lacked it: the rule
# merged after the 2026-11-10 data run, so the five postings matched on 11-03
# whose board twins were gone by 11-10 counted from 11-10 on (Lolo, Whitefish,
# Glendive, Stevensville still did on 11-19). Archives written before
# OPI_Matched_Posting_ID existed get their links recomputed
# (opi_matched_board_ids(); none before 11-03, which lack OPI_Description).
# Returns Posting_ID, OPI_Matched_Posting_ID, one row per linked posting.
# A link to a board posting any archive flags as a stale ad (`Stale_Reason`,
# 2026-11-24) is dropped: the current rule wouldn't make it, so when the old
# ad finally comes down it says nothing about the OPI posting.
# The stored IDs are read under the current identity rule: each archive's rows
# get the ID `identity` gives them now, and both columns are mapped through
# that archive's stored -> current map (one-to-one in every MT archive), carried
# forward for a link to a board posting not in its own archive. So a change of
# rule (edjobs k12_posting_identity(), gap 2) leaves the links pointing at the
# same postings; under an unchanged rule the map is the identity (2026-11-28:
# 1 of ~26,000 stored IDs since 08-01 differs, no link to it).
opi_links_from_archives <- function(paths, crosswalk, registry, identity = add_k12_posting_identity) {
  stale_ids <- character(0)
  id_map <- character(0)   # stored -> current, across archives (a later archive's entry wins)
  current_ids <- function(a) {
    fields <- c("title", "location", "date_posted", "url", "District")
    if (!all(fields %in% names(a))) return(a$Posting_ID)          # no posting fields: the stored IDs as they are
    identity(a[, setdiff(names(a), c("X", "Posting_ID", "Posting_Identity_Method")), drop = FALSE])$Posting_ID
  }
  translate <- function(x) { hit <- !is.na(x) & x %in% names(id_map); x[hit] <- unname(id_map[x[hit]]); x }
  links <- lapply(paths, function(p) {
    a <- utils::read.csv(p, colClasses = "character")
    if (!"Posting_ID" %in% names(a)) return(NULL)
    now <- current_ids(a)
    id_map[a$Posting_ID] <<- now
    if (!"OPI_Matched_Posting_ID" %in% names(a)) a$OPI_Matched_Posting_ID <- opi_matched_board_ids(a, crosswalk, registry)
    a$OPI_Matched_Posting_ID <- translate(a$OPI_Matched_Posting_ID)
    a$Posting_ID <- now
    if ("Stale_Reason" %in% names(a)) stale_ids <<- c(stale_ids, a$Posting_ID[edjobs::is_stale_flagged(a$Stale_Reason)])
    a <- a[!is.na(a$OPI_Matched_Posting_ID) & nzchar(a$OPI_Matched_Posting_ID), c("Posting_ID", "OPI_Matched_Posting_ID"), drop = FALSE]
    if (nrow(a)) a else NULL
  })
  out <- do.call(rbind, c(list(data.frame(Posting_ID = character(0), OPI_Matched_Posting_ID = character(0))), links))
  out <- out[!duplicated(out$Posting_ID, fromLast = TRUE), , drop = FALSE]   # the latest link wins
  out <- out[!out$OPI_Matched_Posting_ID %in% stale_ids, , drop = FALSE]
  rownames(out) <- NULL
  out
}

# The same rule for one raw archive week (Archivek12_Data/combined_*.csv,
# identity fields already added by add_k12_posting_identity()): returns
# Posting_ID, Is_OPI, Counted and District (the label a counted row carries;
# the registry district for an uncounted OPI row), one row per archive row.
# Archives written since this rule shipped carry OPI_Counted and their
# Districts already; older ones are reconciled here (by town before
# 2026-11-01, when OPI_District started). Also returns Matched_Posting_ID (the
# board posting an OPI row is linked to, archived or recomputed). With
# recompute and `previous` (the previous week's result of this function), OPI
# postings whose board twin closed stop counting, as in the pipeline
# (close_opi_lost_twins()); process weeks in order to carry the links.
opi_rule_for_archive <- function(archive_df, crosswalk, registry, recompute = FALSE, previous = NULL) {
  is_opi <- if ("Posting_Source" %in% names(archive_df)) {
    grepl("^OPI ", archive_df$Posting_Source) | is_opi_statewide_posting(archive_df$url)
  } else {
    is_opi_statewide_posting(archive_df$url)
  }
  is_opi[is.na(is_opi)] <- FALSE
  out <- data.frame(Posting_ID = archive_df$Posting_ID, Is_OPI = is_opi, Counted = TRUE,
                    District = as.character(archive_df$District), stringsAsFactors = FALSE)
  out$Matched_Posting_ID <- if ("OPI_Matched_Posting_ID" %in% names(archive_df)) as.character(archive_df$OPI_Matched_Posting_ID) else NA_character_
  if ("OPI_Counted" %in% names(archive_df) && !recompute) {
    out$Counted <- !(archive_df$OPI_Counted %in% c(FALSE, "FALSE"))
    return(out)
  }
  if (!any(is_opi)) return(out)
  direct <- archive_df[!is_opi, , drop = FALSE]
  direct$District <- canonicalize_k12_district(direct$District)
  opi <- archive_df[is_opi, , drop = FALSE]
  week_date <- suppressWarnings(as.Date(as.character(archive_df$Archive_Date[1]), tryFormats = c("%Y-%m-%d", "%m/%d/%Y"),
                                        optional = TRUE))
  r <- reconcile_opi_with_direct(opi, direct, crosswalk, registry,
                                 today = if (is.na(week_date)) Sys.Date() else week_date,
                                 stale_fallback = FALSE)
  opi_idx <- which(is_opi)
  dropped <- opi$Posting_ID %in% r$opi_dropped$Posting_ID
  out$Counted[opi_idx[dropped]] <- FALSE
  out$District[opi_idx[dropped]] <- r$opi_dropped$District[match(opi$Posting_ID[dropped], r$opi_dropped$Posting_ID)]
  kept <- !dropped
  out$District[opi_idx[kept]] <- r$opi_keep$District[match(opi$Posting_ID[kept], r$opi_keep$Posting_ID)]
  board_ids <- r$direct_df$Posting_ID[match(r$opi_dropped$.opi_matched_row, r$direct_df$.board_row, incomparables = NA)]
  out$Matched_Posting_ID <- NA_character_
  out$Matched_Posting_ID[opi_idx[dropped]] <- board_ids[match(opi$Posting_ID[dropped], r$opi_dropped$Posting_ID)]
  if (!is.null(previous)) {
    cur <- data.frame(Posting_ID = out$Posting_ID, Posting_Source = ifelse(is_opi, "OPI Jobs for Teachers (statewide)", "board"),
                      url = as.character(archive_df$url), District = canonicalize_k12_district(out$District), OPI_Counted = out$Counted,
                      OPI_Drop_Reason = NA_character_, OPI_Matched_Posting_ID = out$Matched_Posting_ID, stringsAsFactors = FALSE)
    cur <- close_opi_lost_twins(cur, data.frame(Posting_ID = previous$Posting_ID,
                                                OPI_Matched_Posting_ID = previous$Matched_Posting_ID, stringsAsFactors = FALSE))
    out$Counted <- cur$OPI_Counted
    out$Matched_Posting_ID <- cur$OPI_Matched_Posting_ID
  }
  out
}

# DLI Teacher Compensation rows for every school system on the 9 regional
# page-2 texts (name, teacher count, 10th pct, average, 90th pct).
parse_dli_all_systems <- function(page2_texts) {
  rx <- "^\\s*(?:AA|A|B|C)?\\s+(\\S.*?\\S)\\s{2,}(<5|[0-9][0-9,]*)\\s+(ND|<5|[0-9][0-9,]*)\\s+(ND|<5|[0-9][0-9,]*)\\s+(ND|<5|[0-9][0-9,]*)\\s*$"
  rows <- list()
  for (txt in page2_texts) {
    for (ln in strsplit(txt, "\n")[[1]]) {
      m <- regmatches(ln, regexec(rx, ln, perl = TRUE))[[1]]
      if (length(m) == 6 && !grepl("School System Name|Region", m[2])) {
        rows[[length(rows) + 1]] <- data.frame(DLI_Name = m[2], Teacher_Count = parse_dli_numeric_field(m[3]),
                                               Teacher_Salary_10th_Pctile = parse_dli_numeric_field(m[4]),
                                               Teacher_Avg_Salary = parse_dli_numeric_field(m[5]),
                                               Teacher_Salary_90th_Pctile = parse_dli_numeric_field(m[6]),
                                               stringsAsFactors = FALSE)
      }
    }
  }
  out <- dplyr::bind_rows(rows)
  if (nrow(out) == 0) return(out)
  for (col in c("Teacher_Salary_10th_Pctile", "Teacher_Avg_Salary", "Teacher_Salary_90th_Pctile")) {
    out[[col]][!is.na(out[[col]]) & out[[col]] < 15000] <- NA_real_
  }
  out
}

# Context rows for the OPI-only map entities, in salarymap2.csv's columns
# where a source covers them: CCD location/staffing (summed over the
# entity's districts), DLI teacher pay (school system matched by name stem,
# only when exactly one system matches), SAIPE child poverty and OPI finance
# (by district), county ACS context copied from any registry district in
# the same county.
OPI_ONLY_DISTRICT_COLUMNS <- c(
  "District", "County", "City", "Latitude", "Longitude", "Teachers_Total_FTE", "Enrollment",
  "OPI_Districts", "LEAIDs", "Data_Coverage", "Job_Link",
  "Teacher_Count", "Teacher_Salary_10th_Pctile", "Teacher_Avg_Salary", "Teacher_Salary_90th_Pctile",
  "DLI_Name", "Salary_Year", "Salary_Source", "Child_Poverty_Rate", "SAIPE_Year",
  "SAIPE_Population", "Child_Poverty_Low", "Child_Poverty_High",
  "Total_General_Fund_Expenditure", "Finance_FY", "Finance_Source",
  "Median_Household_Income", "Median_Gross_Rent", "Population", "ACS_Year",
  "Mining_Employment_Share", "Population_Change_Pct", "CCD_Year",
  "Median_Household_Income_MOE", "Median_Gross_Rent_MOE", "Mining_Employment_Share_MOE",
  "Child_Poverty_Basis", "Free_Reduced_Lunch_Share", "FRL_Schools_Reporting", "FRL_Year", "Posting_Names")

# The same columns every week, whichever sources answered (NA where one
# didn't), in OPI_ONLY_DISTRICT_COLUMNS order; zero rows when no OPI-only
# district posted.
# Employers with postings that aren't public school districts: special-ed
# co-ops, a hospital school, the Northern Cheyenne Tribal School (BIE) and
# private schools (Mike, 2026-11-09: every posting on the map, treated like a
# district). other_employers.csv (repo root, hand-kept) ties each posting name
# (OPI's) to one map entity with its NCES record: CCD or CCD's BIE directory,
# or the 2023-24 Private School Universe Survey, with that record's location,
# teachers and students (Data_Year). A private or tribal school has no SAIPE
# rate of its own: its surrounding district's stands in (geocode(), the Census
# geocoder), named in Child_Poverty_Basis. Co-ops and the hospital school
# serve students from many districts, so they get none. No salary or finance
# source covers these employers. Posting_Names lists the posting names a row
# covers; the app relabels those postings with the row's name.
OTHER_EMPLOYER_KINDS_WITH_POVERTY <- c("private school", "tribal school (BIE)")

build_other_employer_rows <- function(spec, posting_districts, saipe = NULL, county_context = NULL,
                                      district_names = NULL, geocode = geocode_school_district,
                                      previous = NULL) {
  spec <- spec[spec$Posting_District %in% posting_districts, , drop = FALSE]
  if (nrow(spec) == 0) return(complete_opi_only_columns(NULL))
  out <- spec %>%
    group_by(Map_Entity) %>%
    summarize(Posting_Names = paste(sort(unique(Posting_District)), collapse = " / "),
              Kind = first(Kind), County = first(County), City = first(City),
              Latitude = first(Latitude), Longitude = first(Longitude),
              Teachers_Total_FTE = first(Teachers_Total_FTE), Enrollment = first(Enrollment),
              CCD_Year = as.character(first(Data_Year)), .groups = "drop") %>%
    rename(District = Map_Entity) %>%
    mutate(Data_Coverage = OPI_ONLY_COVERAGE, Job_Link = OPI_STATEWIDE_BOARD_URL)
  out <- as.data.frame(out)
  # An employer whose own board is read (other_employers.csv Job_Link; St. Labre's three schools, 2026-11-23) links
  # to that board and is "Full" like a registry district on a structured platform; the rest post only on OPI.
  if ("Job_Link" %in% names(spec)) {
    own <- spec$Job_Link[!is.na(spec$Job_Link) & nzchar(trimws(spec$Job_Link))]
    names(own) <- spec$Map_Entity[!is.na(spec$Job_Link) & nzchar(trimws(spec$Job_Link))]
    k <- out$District %in% names(own)
    out$Job_Link[k] <- unname(own[out$District[k]])
    out$Data_Coverage[k] <- "Full"
  }
  out$Child_Poverty_Rate <- NA_real_; out$SAIPE_Year <- NA; out$Child_Poverty_Basis <- NA_character_
  out$SAIPE_Population <- NA_real_
  # A geocoder failure keeps last run's rate (`previous`, last week's
  # opi_only_districts.csv) and is reported, not silently blanked.
  failed <- character(0)
  if (!is.null(saipe) && nrow(saipe) > 0) {
    for (i in which(out$Kind %in% OTHER_EMPLOYER_KINDS_WITH_POVERTY)) {
      p <- surrounding_district_poverty(out$Latitude[i], out$Longitude[i], saipe, district_names, geocode)
      if (p$status == "ok") {
        out$Child_Poverty_Rate[i] <- p$rate; out$SAIPE_Year[i] <- p$year; out$Child_Poverty_Basis[i] <- p$basis
        out$SAIPE_Population[i] <- p$population
      } else if (p$status == "failed") {
        failed <- c(failed, out$District[i])
        k <- if (!is.null(previous)) match(out$District[i], previous$District) else NA
        if (!is.na(k)) {
          out$Child_Poverty_Rate[i] <- previous$Child_Poverty_Rate[k]
          out$SAIPE_Year[i] <- previous$SAIPE_Year[k]
          out$Child_Poverty_Basis[i] <- previous$Child_Poverty_Basis[k]
          if ("SAIPE_Population" %in% names(previous)) out$SAIPE_Population[i] <- previous$SAIPE_Population[k]
        }
      }
    }
  }
  if (length(failed)) message("build_other_employer_rows(): the Census geocoder failed for ", length(failed),
                              " employer(s); kept last run's poverty rate where there was one: ",
                              paste(failed, collapse = ", "))
  if (!is.null(county_context) && nrow(county_context) > 0) {
    cc <- county_context[!duplicated(county_context$County), , drop = FALSE]
    out <- dplyr::left_join(out, cc, by = "County", relationship = "many-to-one")
  }
  out <- complete_opi_only_columns(out)
  attr(out, "geocode_failed") <- failed
  out
}

# Posting names (not registry districts, OPI-only districts or
# other_employers.csv rows) that would have no map dot: listed in the weekly
# drift issue so they get a row.
unmapped_employers <- function(posting_districts, registry_districts, opi_only_entities, spec) {
  sort(setdiff(unique(posting_districts), c(registry_districts, opi_only_entities, spec$Posting_District)))
}

complete_opi_only_columns <- function(df) {
  if (is.null(df) || ncol(df) == 0) df <- data.frame(District = character(0), stringsAsFactors = FALSE)
  for (col in setdiff(OPI_ONLY_DISTRICT_COLUMNS, names(df))) df[[col]] <- rep(NA, nrow(df))
  df[, OPI_ONLY_DISTRICT_COLUMNS, drop = FALSE]
}

build_opi_only_districts <- function(crosswalk, entities, dli_systems = NULL, saipe = NULL,
                                     finance = NULL, county_context = NULL) {
  xw <- crosswalk[is.na(crosswalk$Registry_District) & crosswalk$Map_Entity %in% entities, , drop = FALSE]
  if (nrow(xw) == 0) return(complete_opi_only_columns(NULL))
  out <- xw %>%
    group_by(Map_Entity) %>%
    summarize(County = first(County), City = first(City),
              Latitude = mean(Latitude, na.rm = TRUE), Longitude = mean(Longitude, na.rm = TRUE),
              Teachers_Total_FTE = if (all(is.na(Teachers_Total_FTE))) NA_real_ else sum(Teachers_Total_FTE, na.rm = TRUE),
              Enrollment = if (all(is.na(Enrollment))) NA_real_ else sum(Enrollment, na.rm = TRUE),
              OPI_Districts = paste(sort(OPI_District), collapse = " / "),
              LEAIDs = paste(sort(LEAID), collapse = ";"), .groups = "drop") %>%
    rename(District = Map_Entity) %>%
    mutate(County = ifelse(grepl("County$", County), County, paste(County, "County")),
           Data_Coverage = OPI_ONLY_COVERAGE,
           Job_Link = OPI_STATEWIDE_BOARD_URL) %>%
    as.data.frame()

  if (!is.null(dli_systems) && nrow(dli_systems) > 0) {
    dli_stem <- mt_district_stem(dli_systems$DLI_Name)
    pick <- vapply(seq_len(nrow(out)), function(i) {
      stems <- unique(mt_district_stem(strsplit(out$OPI_Districts[i], " / ", fixed = TRUE)[[1]]))
      hits <- which(dli_stem %in% stems[nzchar(stems)])
      if (length(hits) == 1) hits else NA_integer_
    }, integer(1))
    for (col in c("Teacher_Count", "Teacher_Salary_10th_Pctile", "Teacher_Avg_Salary", "Teacher_Salary_90th_Pctile")) {
      out[[col]] <- dli_systems[[col]][pick]
    }
    out$DLI_Name <- dli_systems$DLI_Name[pick]
  }
  if (!is.null(saipe) && nrow(saipe) > 0) {
    # saipe: edjobs::fetch_saipe_by_leaid(). An entity with two districts
    # (elementary + high school) pools their counts (edjobs::pool_child_poverty(),
    # 2026-11-15; before, the first district with a rate).
    out$Child_Poverty_Rate <- vapply(strsplit(out$LEAIDs, ";", fixed = TRUE), function(ids)
      pool_child_poverty(saipe[saipe$LEAID %in% ids, , drop = FALSE]), numeric(1))
    out$SAIPE_Population <- vapply(strsplit(out$LEAIDs, ";", fixed = TRUE), function(ids)
      pool_saipe_population(saipe[saipe$LEAID %in% ids, , drop = FALSE]), numeric(1))
    out$SAIPE_Year <- saipe$SAIPE_Year[1]
  }
  if (!is.null(finance) && nrow(finance) > 0) {
    # finance: OPI_District, Total_General_Fund_Expenditure, Finance_FY
    out$Total_General_Fund_Expenditure <- vapply(strsplit(out$OPI_Districts, " / ", fixed = TRUE), function(nm) {
      v <- finance$Total_General_Fund_Expenditure[match(nm, finance$OPI_District)]
      if (all(is.na(v))) NA_real_ else sum(v, na.rm = TRUE)
    }, numeric(1))
    out$Finance_FY <- as.character(finance$Finance_FY[1])
  }
  if (!is.null(county_context) && nrow(county_context) > 0) {
    cc <- county_context[!duplicated(county_context$County), , drop = FALSE]
    for (col in setdiff(names(cc), "County")) out[[col]] <- cc[[col]][match(out$County, cc$County)]
  }
  complete_opi_only_columns(out)
}

# ---- Fetchers for the OPI-only districts' context (statewide sources, keyed
# by NCES id or OPI's naming rather than the registry's hand maps) ----

# Every school system on all 9 DLI regional reports, plus the report's year.
fetch_dli_all_systems <- function() {
  texts <- lapply(names(DLI_REGION_FILENAMES), fetch_dli_region_pdf_text)
  out <- parse_dli_all_systems(texts)
  if (nrow(out) > 0) out$Salary_Year <- extract_dli_salary_year(texts[[1]])
  out
}

# General Fund expenditure per district in OPI's own naming (the same
# workbook and fund as parse_opi_district_expenditures()).
opi_finance_by_district <- function(raw_df) {
  if (nrow(raw_df) == 0) return(data.frame())
  raw_df %>%
    filter(FundCode == OPI_FINANCE_GENERAL_FUND_CODE) %>%
    mutate(OPI_District = trimws(DistrictName), SumOfAmount = suppressWarnings(as.numeric(SumOfAmount))) %>%
    group_by(OPI_District) %>%
    summarize(Total_General_Fund_Expenditure = sum(SumOfAmount, na.rm = TRUE), .groups = "drop") %>%
    mutate(Finance_FY = if ("StateFY" %in% names(raw_df)) as.character(raw_df$StateFY[1]) else NA_character_) %>%
    as.data.frame()
}

# ---- Weekly OPI cross-check section of the drift issue ----
# qc: mt_discrepancy_report.csv (every unmatched posting is listed, up to max_districts districts); adoption: opi_adoption_candidates.csv;
# backlog_text: DISTRICT_BACKLOG.md (an adoption candidate already there was
# checked before, and the line says what was found). opi_primary:
# opi_primary_districts.csv, districts checked and found to have no board of
# their own (OPI is where they post): summarized in one line, so the list
# shows only districts nobody has looked at. Empty when nothing to say.
build_opi_crosscheck_markdown <- function(qc, adoption, backlog_text = character(0), max_districts = 60,
                                          opi_primary = NULL, unmapped = NULL) {
  md <- character(0)
  if (!is.null(qc) && nrow(qc) > 0) {
    fallback <- qc[grepl("returned no postings", qc$Discrepancy_Type), , drop = FALSE]
    unmatched <- qc[grepl("counted from OPI", qc$Discrepancy_Type) & !grepl("over 60 days", qc$Discrepancy_Type), , drop = FALSE]
    ghosts <- qc[grepl("ghost", qc$Discrepancy_Type), , drop = FALSE]
    if (nrow(fallback) > 0) {
      fb <- sort(table(fallback$District), decreasing = TRUE)
      md <- c(md, "#### Our scrape came back empty; OPI filled in (check these scrapers)", "",
              sprintf("- **%s**: %d OPI posting%s used", names(fb), as.integer(fb), ifelse(fb == 1, "", "s")), "")
    }
    if (nrow(unmatched) > 0) {
      by_d <- sort(table(unmatched$District), decreasing = TRUE)
      shown <- head(by_d, max_districts)
      md <- c(md, "#### On OPI but not on our scrape (counted from OPI; possible scraper misses)", "",
              sprintf("%d OPI posting%s at %d district%s we scrape matched no posting on that district's own board, so %s counted from OPI. A district that keeps appearing here either posts some jobs only on OPI or has a scraper missing postings. Districts with the most:",
                      nrow(unmatched), ifelse(nrow(unmatched) == 1, "", "s"), length(by_d), ifelse(length(by_d) == 1, "", "s"),
                      ifelse(nrow(unmatched) == 1, "it was", "they were")), "")
      # Every posting, with its OPI posted date, so an acknowledgement (drift_acknowledged.csv, Details) can name
      # the postings that were checked and a new one brings the district back (2026-11-22).
      for (d in names(shown)) {
        # Two openings with one title and date (Richey's two PE postings, 10-25) say how many, so a third is new.
        u <- unmatched[unmatched$District == d, , drop = FALSE]
        tl <- gsub("\\s+", " ", trimws(u$Title))
        p1 <- ifelse(is.na(u$Date_Posted) | !nzchar(u$Date_Posted), tl, sprintf("%s (posted %s", tl, u$Date_Posted))
        n <- table(p1); has_date <- grepl("\\(posted ", names(n))
        posts <- ifelse(has_date, ifelse(n > 1, sprintf("%s, %d postings)", names(n), as.integer(n)), paste0(names(n), ")")),
                        ifelse(n > 1, sprintf("%s (%d postings)", names(n), as.integer(n)), names(n)))
        md <- c(md, sprintf("- **%s** (%d): %s", d, as.integer(shown[[d]]), paste(sort(posts), collapse = "; ")))
      }
      if (length(by_d) > max_districts) md <- c(md, sprintf("- ... and %d more districts", length(by_d) - max_districts))
      old <- sum(grepl("counted from OPI", qc$Discrepancy_Type) & grepl("over 60 days", qc$Discrepancy_Type))
      if (old > 0) md <- c(md, "", sprintf("(%d more, also counted, were posted on OPI over 60 days ago.)", old))
      if (nrow(ghosts) > 0) md <- c(md, sprintf("(%d old OPI listings at districts whose board was empty or listed only substitute pools were not used.)", nrow(ghosts)))
      md <- c(md, "")
    }
  }
  known <- NULL
  if (!is.null(adoption) && nrow(adoption) > 0 && !is.null(opi_primary) && nrow(opi_primary) > 0) {
    is_known <- adoption$Map_Entity %in% opi_primary$Map_Entity
    known <- adoption[is_known, , drop = FALSE]
    adoption <- adoption[!is_known, , drop = FALSE]
  }
  if (!is.null(adoption) && nrow(adoption) > 0) {
    in_backlog <- vapply(adoption$Map_Entity, function(e) {
      stem <- mt_district_stem(strsplit(e, " / ", fixed = TRUE)[[1]][1])
      if (!nzchar(stem)) return("not in DISTRICT_BACKLOG.md yet")
      word <- paste0("\\b", gsub("([.()])", "\\\\\\1", stem), "\\b")
      lower <- tolower(backlog_text)
      # The district's own row: a table row whose first cell names it, or a
      # comma list of names; not a county column or a word inside another.
      name_cell <- sub("^\\|\\s*([^|]*)\\|.*$", "\\1", lower)
      hit <- backlog_text[grepl("^\\|", lower) & grepl(word, name_cell, perl = TRUE)]
      if (!length(hit)) hit <- backlog_text[!grepl("^\\|", lower) & grepl(word, lower, perl = TRUE)]
      if (length(hit)) paste0("in DISTRICT_BACKLOG.md: ", substr(trimws(gsub("\\s+", " ", hit[1])), 1, 110)) else "not in DISTRICT_BACKLOG.md yet"
    }, character(1))
    site <- if ("Website" %in% names(adoption)) ifelse(is.na(adoption$Website) | !nzchar(adoption$Website), "no website on OPI", adoption$Website) else "no website on OPI"
    md <- c(md, "#### Districts we don't scrape that posted on OPI (adoption candidates)", "",
            "Counted from OPI and on the map; a direct scrape would make them first-class.", "",
            sprintf("- **%s** (%s, %d posting%s) -- %s -- %s", adoption$Map_Entity, adoption$County,
                    as.integer(adoption$Postings), ifelse(adoption$Postings == 1, "", "s"), site, in_backlog), "")
  }
  if (!is.null(known) && nrow(known) > 0) {
    md <- c(md, sprintf("Also counted from OPI: %d posting%s at %d district%s whose only board is OPI (checked; `opi_primary_districts.csv`): %s.",
                        sum(as.integer(known$Postings)), ifelse(sum(as.integer(known$Postings)) == 1, "", "s"),
                        nrow(known), ifelse(nrow(known) == 1, "", "s"), paste(known$Map_Entity, collapse = ", ")), "")
  }
  # unmapped_employers.csv: posting names with no map dot (not a registry or
  # OPI-only district, not in other_employers.csv). Add a row there.
  if (!is.null(unmapped) && nrow(unmapped) > 0) {
    md <- c(md, "#### Employers with postings but no map dot (add them to other_employers.csv)", "",
            sprintf("- **%s**: %d posting%s", unmapped$District, as.integer(unmapped$Postings),
                    ifelse(as.integer(unmapped$Postings) == 1, "", "s")), "")
  }
  if (length(md) == 0) return(character(0))
  c("", "---", "", "### OPI cross-check", "", md)
}

# One raw archive file's counted K-12 rows under the current rule, as the
# pipeline counted them that week: identity added, the OPI rule applied
# (opi_rule_for_archive(): the archive's own OPI_Counted where it has one,
# reconciled here where it doesn't), District as counted and canonicalized,
# placeholders out; Is_OPI marks OPI rows. Always one file at a time: after
# bind_rows() of several archives, older weeks carry an all-NA OPI_Counted
# column, which reads as "counted" and skips their reconciliation (the
# rebuild and the posting panel both did this until 2026-11-04).
# Board ads flagged as stale (`Stale_Reason`, edjobs flag_stale_board_postings())
# are not counted either: the run's own flags from 2026-11-26, and archives
# written before then judged now with their run's date (edjobs
# stale_flags_for_archive(); restated 2026-11-26, Mike). In such an archive an
# OPI posting the run didn't count is counted again when the flags alone change
# that: the OPI rule recomputed without the flags drops it too, and with them
# keeps it (it had matched an old ad); every other archived OPI decision stands.
# restate = FALSE reads an old archive as it was counted (forward-only).
# keep_stale = TRUE keeps the flagged rows, with the column (the posting
# spells, which follow what each board listed).
# An archive counts an OPI-only district's postings under its crosswalk Map_Entity (CCD's names, " / "-joined:
# "Box Elder Elem / Box Elder H S"). Once that district has a registry row, its archived OPI postings count under
# the registry name, so the district keeps one name across its history (Geraldine, Box Elder, adopted 2026-12;
# the counting decisions stay as archived). The registry row is found by the crosswalk's Registry_District or by
# its LEAID in the registry's NCES_LEAID (the crosswalk is refreshed only by the weekly run).
adopted_opi_entity_district <- function(district, is_opi, crosswalk, registry) {
  leaid_district <- registry$District[match(as.character(crosswalk$LEAID), as.character(registry$NCES_LEAID),
                                            incomparables = c(NA, ""))]
  reg <- ifelse(!is.na(crosswalk$Registry_District), crosswalk$Registry_District, leaid_district)
  names_in <- unique(district[is_opi & !is.na(district) & !district %in% registry$District])
  for (nm in names_in) {
    parts <- trimws(strsplit(nm, " / ", fixed = TRUE)[[1]])
    hit <- unique(stats::na.omit(reg[crosswalk$OPI_District %in% parts | crosswalk$Map_Entity %in% nm]))
    if (length(hit) == 1 && all(parts %in% crosswalk$OPI_District)) district[is_opi & district %in% nm] <- hit
  }
  district
}

read_counted_archive_week <- function(path, crosswalk, registry, recompute = FALSE, keep_stale = FALSE, restate = TRUE) {
  w <- utils::read.csv(path, colClasses = c(Archive_Date = "character"), stringsAsFactors = FALSE,
                       check.names = FALSE)
  w <- w[, setdiff(names(w), c("X", "Posting_ID", "Posting_Identity_Method")), drop = FALSE]
  w$Archive_Date <- as.character(as.Date(w$Archive_Date, tryFormats = c("%Y-%m-%d", "%m/%d/%Y")))
  for (col in intersect(c("title", "position", "location", "url", "District", "Posting_Source"), names(w))) {
    w[[col]] <- normalize_posting_text(w[[col]])
  }
  w <- add_k12_posting_identity(w)
  w <- w[!duplicated(w$Posting_ID), , drop = FALSE]
  restated <- restate && !"Stale_Reason" %in% names(w)
  if (restated) {
    is_opi <- (if ("Posting_Source" %in% names(w)) grepl("^OPI ", w$Posting_Source) else FALSE) | is_opi_statewide_posting(w$url)
    is_opi[is.na(is_opi)] <- FALSE
    run <- as.Date(as.character(w$Archive_Date[!is.na(w$Archive_Date)][1]))
    unflagged <- w
    w <- edjobs::stale_flags_for_archive(w, run, board = !is_opi)
  }
  rule <- opi_rule_for_archive(w, crosswalk, registry, recompute = recompute)
  if (restated && !recompute && "OPI_Counted" %in% names(w) && any(edjobs::is_stale_flagged(w$Stale_Reason))) {
    without <- opi_rule_for_archive(unflagged, crosswalk, registry, recompute = TRUE)
    with <- opi_rule_for_archive(w, crosswalk, registry, recompute = TRUE)
    released <- rule$Is_OPI & !rule$Counted & !without$Counted & with$Counted
    rule$Counted[released] <- TRUE
    rule$District[released] <- with$District[released]
  }
  w$Is_OPI <- rule$Is_OPI
  w$District <- adopted_opi_entity_district(canonicalize_k12_district(rule$District), rule$Is_OPI, crosswalk, registry)
  stale <- if ("Stale_Reason" %in% names(w) && !keep_stale) edjobs::is_stale_flagged(w$Stale_Reason) else rep(FALSE, nrow(w))
  w[rule$Counted & !stale & !is_placeholder_posting(w$title), , drop = FALSE]
}
