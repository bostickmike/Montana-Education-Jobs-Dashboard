# Anderson School District 41 posts on BambooHR (edjobs fetch_bamboohr_postings(); adopted 2026-12-08, batch 27).
test_that("parse_bamboohr_postings: Anderson School District 41", {
  json <- paste(readLines(test_path("fixtures", "bamboohr_anderson_2026-12-08.json"), warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  r <- parse_bamboohr_postings(json, "https://andersonmt.bamboohr.com/careers", "Bozeman")
  expect_equal(r$Title, "Aftercare Assistant")
  expect_equal(r$Link, "https://andersonmt.bamboohr.com/careers/76")
})
