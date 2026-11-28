# State-specific classification helpers. The shared classifier (position,
# subject, broad category, HE job type and faculty category, title encoding
# and detail, posted pay, placeholders) lives in the edjobs package since
# phase 2 of the package migration (2026-11-11; edjobs 0.3.0), and this file
# attaches it, so every script that sources this file still gets the whole
# classifier. A change to classification belongs in edjobs, not here.
#
# Kept here: this state's district and institution name corrections
# (canonicalize_k12_district(), canonicalize_he_institution()) and the K-12
# posting-identity code, which differs between the states.

suppressMessages(library(dplyr))
suppressMessages(library(edjobs))

# Normalize scraped text without corrupting text that is already valid UTF-8.
# Some legacy listings really do contain raw Windows-1252 bytes, but treating
# every string as Windows-1252 turns valid characters such as “é” into
# mojibake. Only strings that fail a UTF-8 round trip are repaired as CP1252.
# The same repair as edjobs::fix_title_encoding(); this name is the one MT's
# posting-identity code uses.
normalize_posting_text <- function(x) fix_title_encoding(x)

normalize_posting_identity_component <- function(x) {
  out <- tolower(normalize_posting_text(x))
  gsub("\\s+", " ", out)
}

is_opi_statewide_posting <- function(url) {
  grepl(
    "apps\\.opi\\.mt\\.gov/mtjobsforteachers",
    normalize_posting_text(url),
    ignore.case = TRUE
  )
}

# A URL is a posting identity only when its path/query carries a known
# per-posting identifier. Board/listing URLs are deliberately not used: a
# board can host many simultaneous postings.
is_stable_posting_url <- function(url) {
  grepl(
    "(/jobs?/[^/?#]+|/job-list/[^/?#]+|/opening/\\d+|ViewJob\\.aspx\\?JobID=|[?&](jobId|jobID|id|AppliTrackJobId)=|\\.pdf(?:[?#]|$))",
    normalize_posting_text(url),
    perl = TRUE
  )
}

# Builds the one K-12 identity contract used by current counts, historical
# aggregates, trends, and week-over-week matching (edjobs k12_posting_identity()
# since 2026-11-28, below). Equal fallback records receive an occurrence suffix
# so they are not silently collapsed; that suffix is deterministic within a
# source snapshot, not a claim that OPI supplies a stable posting ID.
add_k12_posting_identity <- function(df) {
  required <- c("title", "location", "date_posted", "url", "District")
  missing <- setdiff(required, names(df))
  if (length(missing) > 0) {
    stop(
      "add_k12_posting_identity(): missing column(s): ",
      paste(missing, collapse = ", "),
      call. = FALSE
    )
  }

  # A row-level fallback, not a column-level one: some archived weeks
  # predate Posting_Source existing at all (see history_accumulator bug
  # writeup), and bind_rows()-ing those alongside newer weeks that do have
  # the column fills the older rows' value with NA rather than dropping
  # the column -- so "column present" is not the same as "every row has a
  # real value". Checking na/blank per row (instead of gating the whole
  # URL-based guess on whether the column exists anywhere in df) means an
  # old, column-less row and a new row with a genuinely blank
  # Posting_Source get identical, correct treatment: guess OPI from its
  # known URL, otherwise default to "Direct district board".
  url_based_source <- ifelse(is_opi_statewide_posting(df$url),
                              "OPI Jobs for Teachers (statewide)",
                              "Direct district board")
  if ("Posting_Source" %in% names(df)) {
    source <- normalize_posting_text(df$Posting_Source)
    missing_source <- is.na(source) | !nzchar(source)
    source[missing_source] <- url_based_source[missing_source]
  } else {
    source <- url_based_source
  }

  # The ID itself is edjobs k12_posting_identity() (gap 2, Mike 2026-11-28, the rule for every state): the posting's
  # own job-number link, else its own page or file ("url:<link>", decision 2: MT's stable-URL rows keep their IDs),
  # else district + board + title + posted date, numbered within the run (Archive_Date when the rows carry it).
  # It replaced MT's source label + district + title + location + posted date: the place and the label moved
  # whenever the pipeline improved them (towns filled, a label renamed), giving the same posting a new ID.
  # OPI's rows link OPI's listing page, so they always take the fallback. claude-notes/2026-11-28_gap2-mt-weekly/.
  df$Posting_Source <- source
  run <- if ("Archive_Date" %in% names(df)) as.character(df$Archive_Date) else NULL
  ids <- edjobs::k12_posting_identity(df, run = run)   # a fetcher posting_id after the link, when rows carry one (MT's board frames leave it out)
  df$Posting_ID <- ids$Posting_ID
  df$Posting_Identity_Method <- ids$Posting_Identity_Method
  df
}

# summarize_k12_posting_counts() is in edjobs since 0.10.0.

# find_k12_new_postings() is in edjobs since 0.70.0 (a new Posting_ID, less one-for-one ID changes); the local
# copy of the old rule stayed here until 2026-11-21 and was what the tests ran (helper-setup.R sources this file).

# ---------------------------------------------------------------------------
# K-12
# ---------------------------------------------------------------------------

# Normalizes district/location labels so one place doesn't split into
# several in the dashboard's dropdowns, trend lines and the weekly-totals
# download. Registry district names pass through unchanged; the labels this
# touches are OPI Jobs for Teachers' free-text locations, which arrive as
# "BILLINGS", "Billings" and "Billings, MT" for the same place: whitespace is
# squished, a trailing ", MT" / ", Mt." / ", Montana" is dropped, and an
# ALL-CAPS label is title-cased.
canonicalize_k12_district <- function(district) {
  d <- gsub("[[:space:]]+", " ", trimws(as.character(district)))
  d <- sub(",?[[:space:]]*(MT|Mt\\.?|Montana)\\.?$", "", d)
  all_caps <- !is.na(d) & grepl("[A-Z]", d) & d == toupper(d)
  d[all_caps] <- tools::toTitleCase(tolower(d[all_caps]))
  # OPI's location for Arrowhead Elementary (Pray). Before 2026-11-01 OPI rows were matched to a district by town
  # through the registry; Arrowhead's row was taken out 2026-11-23, so a rebuild left its OPI postings of
  # 08-06 to 08-25 under this label while 09-01's board rows kept the district's name. Only those archives carry it.
  d[!is.na(d) & d == "Pray/Emigrant"] <- "Arrowhead Elementary School District #75"
  d
}

# ---------------------------------------------------------------------------
# Posted pay
# ---------------------------------------------------------------------------

# ---------------------------------------------------------------------------
# Higher Ed
# ---------------------------------------------------------------------------

# Fixes known misspellings of institution names at the source, the HE analog
# of canonicalize_k12_district() above. Empty for now -- no Montana
# institution name typos have been confirmed in scraped data yet. Plain
# passthrough for the same case_when(TRUE ~ ...) deprecation reason as
# canonicalize_k12_district() above.
canonicalize_he_institution <- function(institution) {
  institution
}

