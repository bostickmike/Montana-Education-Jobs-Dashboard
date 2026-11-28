test_that("normalize_posting_text preserves UTF-8 and repairs only invalid CP1252", {
  cp1252_title <- rawToChar(as.raw(c(
    0x4d, 0x61, 0x74, 0x68, 0x20, 0x96, 0x20,
    0x54, 0x65, 0x61, 0x63, 0x68, 0x65, 0x72
  )))
  valid_utf8_title <- "  Café — Teacher\r\n"

  expect_equal(normalize_posting_text(cp1252_title), "Math – Teacher")
  expect_equal(normalize_posting_text(valid_utf8_title), "Café — Teacher")
  expect_equal(
    normalize_posting_text(normalize_posting_text(valid_utf8_title)),
    normalize_posting_text(valid_utf8_title)
  )
  expect_equal(classify_k12_position(cp1252_title), "Teacher")
})

test_that("K-12 posting identities retain distinct postings and collapse stable repeats", {
  rows <- data.frame(
    title = rep("Math Teacher", 3),
    location = rep("Example High School", 3),
    date_posted = rep("2026-08-11", 3),
    url = c(
      "https://example.schoolspring.com/jobs/101",
      "https://example.schoolspring.com/jobs/102",
      "https://example.schoolspring.com/jobs/101"
    ),
    District = rep("Example Public Schools", 3),
    Posting_Source = rep("SchoolSpring (direct district board)", 3),
    stringsAsFactors = FALSE
  ) %>%
    add_k12_posting_identity()

  expect_equal(n_distinct(rows$Posting_ID), 2)
  expect_equal(rows$Posting_ID[1], rows$Posting_ID[3])
  expect_true(all(rows$Posting_Identity_Method == "Stable per-posting ID"))
  expect_equal(rows$Posting_ID[1], "schoolspring:101")   # edjobs k12_posting_identity() (gap 2, 2026-11-28)
})

test_that("OPI fallback identities keep indistinguishable observed rows explicit", {
  rows <- data.frame(
    title = rep("Elementary Teacher", 2),
    location = rep("Example City", 2),
    date_posted = rep("2026-08-11", 2),
    url = rep("https://apps.opi.mt.gov/mtjobsforteachers/frmJobListingPublic.aspx", 2),
    District = rep("Example City", 2),
    Posting_Source = rep("OPI Jobs for Teachers (statewide)", 2),
    stringsAsFactors = FALSE
  ) %>%
    add_k12_posting_identity()

  expect_equal(n_distinct(rows$Posting_ID), 2)
  # OPI links its listing page, so its rows take the package's fallback, numbered: two rows, two IDs.
  expect_true(all(grepl("^fb \\| example city \\| apps.opi.mt.gov \\| elementary teacher \\| 2026-08-11#[12]$", rows$Posting_ID)))
  expect_true(all(rows$Posting_Identity_Method == "Source fallback: district + board + title + posted date"))
})

test_that("K-12 aggregates and New This Week use posting identity", {
  current <- data.frame(
    title = rep("Science Teacher", 3),
    location = rep("Example High School", 3),
    date_posted = rep("2026-08-11", 3),
    url = c(
      "https://example.schoolspring.com/jobs/201",
      "https://example.schoolspring.com/jobs/202",
      "https://example.schoolspring.com/jobs/201"
    ),
    District = rep("Example Public Schools", 3),
    Posting_Source = rep("SchoolSpring (direct district board)", 3),
    Archive_Date = as.Date("2026-08-11"),
    position = "Teacher",
    Category = "Science Education",
    Broad_Category = "Science",
    stringsAsFactors = FALSE
  ) %>%
    add_k12_posting_identity()

  totals <- summarize_k12_posting_counts(current)
  expect_equal(totals$sum, 2)

  prior <- current[1, ]
  prior$Archive_Date <- as.Date("2026-08-04")
  new_rows <- find_k12_new_postings(bind_rows(prior, current))

  expect_equal(nrow(new_rows), 1)
  expect_equal(new_rows$Posting_ID, current$Posting_ID[2])
})

test_that("numeric HTML entities in titles are decoded, hex forms included", {
  # Albany's board switched from "Girls'" to "Girls&#x27;" in 2026, which broke
  # the posting's identity across runs (an ending plus a new start) and showed
  # the raw entity on the dashboard (WY spells audit, 2026-11-10).
  expect_equal(normalize_posting_text("Middle School Girls&#x27; Basketball Coach"), "Middle School Girls' Basketball Coach")
  expect_equal(normalize_posting_text("Teacher&#x2019;s Aide &#39;26"), "Teacher\u2019s Aide '26")
  expect_equal(normalize_posting_text("Para &#8211; SPED"), "Para \u2013 SPED")
  # Not a valid code point: left as written. Named entities still work.
  expect_equal(normalize_posting_text("Coach &#xD800; &amp; Aide"), "Coach &#xD800; & Aide")
  expect_equal(normalize_posting_text(c(NA, "Plain Title")), c(NA, "Plain Title"))
})

test_that("a posting's own PDF or Trakstar page keeps MT's url: ID; the place no longer moves an ID (gap 2)", {
  # Real links from the 2026-11-26 archive: St. Labre's Trakstar posting and a Park County Edlio PDF.
  rows <- data.frame(title = c("Para", "Para"), location = c("park high school", "livingston"), date_posted = "2026-11-02",
                     url = c("https://stlabre.hire.trakstar.com/jobs/fk0pace/", "https://example.edlio.example/apply"),
                     District = c("St. Labre", "Park County"), Posting_Source = "District site (direct board)", stringsAsFactors = FALSE)
  out <- add_k12_posting_identity(rows)
  expect_equal(out$Posting_ID[1], "url:https://stlabre.hire.trakstar.com/jobs/fk0pace/")
  moved <- add_k12_posting_identity(transform(rows, location = c("x", "bigfork"), Posting_Source = "renamed label"))
  expect_equal(moved$Posting_ID, out$Posting_ID)
})
