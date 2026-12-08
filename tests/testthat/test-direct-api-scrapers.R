
test_that("AppliTrack postings get their own per-posting link and closing date", {
  # Real MCPS fixture (2026-10-30): 25 postings, each block "p<JobID>_" with
  # "JobID: <n>" beside the title; most say "open until filled".
  path <- test_path("fixtures", "applitrack_output_mcps_pay.bin")
  js <- iconv(readChar(path, file.size(path), useBytes = TRUE), "WINDOWS-1252", "UTF-8")
  out <- parse_applitrack_output(js)
  expect_equal(nrow(out), 25)
  expect_equal(out$job_id[1], "2138")
  expect_equal(out$title[1], "Bookkeeper - Sentinel High School")
  expect_equal(out$closing_date[1], "open until filled")
  expect_equal(anyDuplicated(out$job_id), 0)
  expect_true("job_id" %in% names(parse_applitrack_output("")))

  url <- applitrack_posting_url("mcpsmt", out$job_id)
  expect_equal(url[1], "https://www.applitrack.com/mcpsmt/onlineapp/default.aspx?AppliTrackLayoutMode=detail&AppliTrackJobId=2138")
  expect_true(is.na(applitrack_posting_url("mcpsmt", NA_character_)))
  # The link is a stable posting identity, so two postings with the same
  # title stay two postings; the board URL alone still isn't one.
  expect_true(all(is_stable_posting_url(url)))
  expect_false(is_stable_posting_url("https://www.applitrack.com/mcpsmt/onlineapp/default.aspx"))
  ids <- add_k12_posting_identity(data.frame(
    title = c("Paraprofessional", "Paraprofessional"), location = "District Wide",
    date_posted = "2026-10-01", url = applitrack_posting_url("mcpsmt", c("1", "2")),
    District = "Missoula County Public Schools", Posting_Source = "AppliTrack (direct district board)"))
  expect_equal(ids$Posting_Identity_Method, rep("Stable per-posting ID", 2))
  expect_equal(ids$Posting_ID[1], "applitrack:mcpsmt:1")
})

test_that("Box Elder's AppliTrack board: its draft titled \"test\" is dropped, its postings kept", {
  # Real board output (tenant `boxelder`, Box Elder MT 59521; 2026-12-08): 5 entries, one a draft titled "test"
  # (edjobs 0.177.0 is_placeholder_posting()). "Copy Of ..." titles are real postings on AppliTrack boards.
  path <- test_path("fixtures", "applitrack_output_boxelder_2026-12-08.bin")
  js <- iconv(readChar(path, file.size(path), useBytes = TRUE), "WINDOWS-1252", "UTF-8")
  out <- parse_applitrack_output(js)
  expect_equal(nrow(out), 5)
  expect_true("test" %in% out$title)
  kept <- out$title[!is_placeholder_posting(out$title)]
  expect_setequal(kept, c("Copy Of Athletic Coach", "Girls Track and Field Coach", "High School Girls Basketball",
                          "Custodian"))
  reg <- read.csv(here::here("k12_district_registry.csv"), stringsAsFactors = FALSE)
  expect_equal(reg$Platform_Key[reg$District == "Box Elder Public Schools"], "boxelder")
})

test_that("St. Labre's board puts each posting under its school by town and drops volunteer openings", {
  mock_st_labre_board()
  p <- fetch_st_labre_postings(details = FALSE)
  expect_equal(nrow(p), 37)   # 38 openings, less "WIP Volunteer"
  expect_false(any(grepl("Volunteer", p$Title)))
  expect_equal(as.integer(table(p$District)[c("St Labre Indian H S", "St Charles Mission School",
                                              "Pretty Eagle Catholic Academy")]), c(25L, 8L, 4L))
  expect_equal(unique(p$District[grepl("^Pryor", p$Location)]), "St Charles Mission School")
  expect_equal(unique(p$District[grepl("^Saint Xavier", p$Location)]), "Pretty Eagle Catholic Academy")
  # "Ashland, MT" in the city field still reads as Ashland.
  expect_equal(p$District[p$Title == "Administrative Assistant"], "St Labre Indian H S")
  # Every school's name has a map row, and the drift check can find the scraper for each.
  spec <- read.csv(here::here("other_employers.csv"), stringsAsFactors = FALSE, colClasses = c(Source_ID = "character"))
  expect_true(all(ST_LABRE_SCHOOLS %in% spec$Posting_District))
  for (s in ST_LABRE_SCHOOLS) expect_equal(edjobs::resolve_scraper_call(s)$fn, "fetch_st_labre_postings")
})
