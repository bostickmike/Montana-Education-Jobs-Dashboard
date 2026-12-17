# Methods: how the Montana dashboard's numbers are made

This page explains what the [Montana Education Jobs Dashboard](https://bostickmike-montana-education-jobs-dashboard.share.connect.posit.cloud)
counts and how. Every column of every file is defined in [DATA_DICTIONARY.md](DATA_DICTIONARY.md); this page
covers the choices behind them and their limits.

## What is counted

- **Postings, not vacancies.** A posting is one job advertisement listed on a board when the dashboard read it. A
  district can advertise one job twice, or keep an ad up after the job is filled; a vacancy can go unadvertised.
- **K-12:** the job boards of 185 Montana public school districts, read directly, plus the Office of Public
  Instruction's statewide board, [Jobs for Teachers](https://apps.opi.mt.gov/mtjobsforteachers/). Montana has about 398 districts; many small ones have no job
  board of their own and post only on OPI.
- **Higher education:** the job boards of 22 colleges and universities. Four of them (Highlands College, Helena
  College, University of Montana Western, Missoula College) share a parent institution's board; their postings are
  credited to them one by one.
- **When:** every board is read once a week, on Mondays (twice a week, Mondays and Thursdays, from 2026-11-17 to December 2026). Each reading is an
  *update*, and every file records its date (`Archive_Date`).
- **Since:** August 2026.

## Boards not read

Since 2026-12-16 the dashboard obeys each site's robots.txt (edjobs 0.200.0). PeopleAdmin, the hiring system several colleges use, asks automated readers not to read its sites; the dashboard still reads each college's public PeopleAdmin job feed once per update (a feed is published for programs to read), but not the posting pages, so a new posting from these colleges has its title, link, posting date and department but no pay or closing date. Pay read from a posting page before then is kept. The Data tab lists every board not read, or read in part, with a link to it. Montana: Montana State University, MSU Billings, MSU-Northern and Great Falls College are read from their feeds. The school boards of Broadview, Canyon Creek, Sun River Valley and (from 2026-12-16) Judith Gap ask automated readers not to read them (robots.txt), and thirteen boards that refused the dashboard's requests from 2026-12-03 are not requested; for all of these only postings on OPI's statewide board are counted. Flathead Valley Community College is not read from 2026-12-14: Paycom's robots.txt disallows its job list, so its postings are not counted and its map dot shows no figures.

## One posting, one ID

Each posting gets a `Posting_ID` that stays the same in every update it appears in, so counts, "new this week" and
listing durations follow the posting rather than the row. Where a board gives each posting its own address or job
number (AppliTrack, SchoolSpring, Tyler Portico, TedK12), the ID is built from that; where a posting has its own
page or file (a PDF, a Trakstar posting), that link is the ID. Otherwise (OPI, most district websites) the ID is
built from the district, the board (the link's site), the title and the posted date (`Posting_Identity_Method` says
which); two postings alike in all four are kept as two rows, numbered in the order the board lists them. The place
and the source's name are left out because the dashboard's own improvements to them (towns filled from the district,
a source renamed) would otherwise give the same posting a new ID; the posted date is kept, so a re-dated ad counts as
a new posting. This is the rule the Wyoming dashboard uses too, and it applies to the whole history.

## Where a K-12 posting is placed

A posting's place (`location`) is what its board or OPI gives, often a school building. A few boards give none.
Starting with the November 30, 2026 update, the district's towns from the federal school directory
([CCD](https://nces.ed.gov/ccd/), `district_towns.csv`) fill some of those gaps:

- a posting with no place, in a district whose schools are all in one town, gets that town;
- a posting in a district with schools in several towns keeps a blank place, since the town can't be told from the
  district alone;
- a place the board or OPI gives is kept as written.

## OPI postings: when they count

Many districts list the same teaching job on their own board and on OPI's. The dashboard counts it once:

1. Each OPI posting's page names its district. If the dashboard reads that district's board, the posting is
   compared with the board's postings, using the OPI description. When it is the same opening, the district's
   posting counts and is marked "also on OPI"; the OPI copy doesn't count.
2. An OPI posting that doesn't match anything on the district's board counts: many districts post teaching jobs
   only on OPI.
3. Once matched, an OPI posting stops counting when the district takes its own copy down, even if OPI still lists
   it: applications go through the district.
4. When the district's board lists nothing, or only standing substitute pools, OPI postings more than 60 days old
   don't count (OPI keeps ads up after jobs are filled). Newer ones do. A district whose site has no job board
   at all (Ulm, Lodge Grass, Potomac, Forsyth) is not "empty": all its OPI postings count. The same 60-day limit
   applies to an OPI posting missing from a board checked to list every opening the employer has (St. Labre's,
   Billings' and Shields Valley's, each checked by reading the board and what became of the employer's old OPI
   postings).
5. OPI lists some jobs twice (under an elementary and a high-school district, say); a repeat with the same district
   and description counts once.
6. OPI postings at districts the dashboard doesn't read count under that district and put it on the map, marked
   "Postings via OPI's statewide board". Co-ops, private and tribal schools and other employers outside the public
   district list appear in the Jobs table only. St. Labre's three Catholic schools (St. Labre in Ashland, St. Charles
   Mission in Pryor, Pretty Eagle Catholic Academy in Saint Xavier) are read from their own shared board, and St.
   Labre's OPI postings are compared with it as in 1. Of Montana's two Bureau of Indian Education schools (checked
   2026-12-10), Northern Cheyenne Tribal School (Busby) posts on OPI and is counted that way; Two Eagle River School
   (Pablo) is not on OPI and posts only on the Confederated Salish and Kootenai Tribes' website, which turns away
   automated requests, so its openings are not read.

From September 1, OPI postings dated before the July 1 that began the school year are marked "may be filled" in
the Jobs table: OPI still lists them, but they are the likeliest to be filled. They still count. OPI is a statewide board, not a census of vacancies:
its rules for what gets posted aren't published, and a job missing from the dashboard is not evidence that no
vacancy exists.

## Old board ads

A job board can keep an ad listed, and keep taking applications through it, until the district takes it down,
whatever dates the ad shows: AppliTrack's closing date is a note the district types, not a deadline the board
enforces. A few districts leave ads from past school years up and post their current openings on OPI. A
district board posting (AppliTrack, SchoolSpring, Tyler Portico, Red Rover, TedK12 or a dated
district page) whose posted date, or stated closing date, is before the July 1 that began the previous school year
(July 1, 2025 during the 2026-27 school year) doesn't count. Two kinds of ads count whatever their dates: standing
pools (substitutes), and jobs districts advertise all year and fill again and again (bus drivers and bus aides,
paraprofessionals and aides, custodians and maintenance staff, food service, athletic coaches). An OPI posting is
never matched to one of these old ads, so the district's current OPI posting of the job counts. The raw postings
keep the old ads, each with its reason (`Stale_Reason`); the counts and the Jobs table leave them out. On the
November 23, 2026 postings the rule would have set aside 43 of 1,164 board postings (2 of them account-creation
templates that already didn't count), and 5 OPI postings matched to them would have counted instead. A date can't
show which old ads are still real openings: a specialist post a district has struggled to fill (a speech
pathologist, a school psychologist) may be one. The rule began with the November 26, 2026 update, and the same day
the whole history, back to August 2026, was recomputed under it (see "Files and history"): each earlier update's ads
are judged by that update's own date, and an OPI posting that update left out only because it matched one of them
counts. Every earlier week is 8 to 38 postings lower (1% to 4%), 2 to 21 of them teaching postings.

## Postings a public record shows as filled

Some ads stay up after the job is filled: on a district's own page, or on OPI. When a district's own public record
(posted board minutes or agendas, a personnel report) shows the hire for a posting that is still listed, that posting
doesn't count, from the end of November 2026. Each one is listed in `filled_postings_record.csv` with what the record
says (no names), its address and date, and an end date (the end of the school year), so the same job advertised again
later counts. This is done one posting at a time, only where the record names the same job; it isn't a rule. The first
check (November 26, 2026, of the 83 OPI postings first posted in May and June) found 3 such jobs still counting:
Custer's PE and Vo-Ag jobs (on its own page and on OPI) and Big Timber's junior high history job (on OPI).

## Categories

- **K-12 position** (`position`), from the title: Teacher, Substitute, Paraprofessional, Athletics, Support Services,
  Transportation, Custodial/Maintenance, Administration, Food Services, Part-Time Teacher,
  Activities/Extracurricular, Staff, Other.
- **Teaching subject** (`Category`, grouped in `Broad_Category`): for teaching postings, from the title and, for OPI
  postings, OPI's subject.
- **College job type** (`Job_Type`): Instructor/Teacher/Faculty, Adjunct/Part-Time Faculty, and staff types
  (Professional, Management, Research & Science, Technical, and others); faculty postings also get a discipline.

The rules are written by hand and checked against a hand-labeled set of real titles. The category files
(`allsum.csv`, `k12jobanalysis.csv` and their college counterparts) cover teaching or faculty postings only.

## Pay

- **Posted pay** (`Pay_Min`, `Pay_Max`, `Pay_Unit`, `Pay_Text`): only what the posting itself states, in its own
  unit, never converted. The text it came from is kept. An amount implausible for its unit is left blank.
- **Typical pay (BLS est.)**, K-12, where the posting states no pay: the Bureau of Labor Statistics' median pay for
  the role in the posting's region ([OEWS](https://www.bls.gov/oes/)), across all employers. A regional estimate, not this job's offer.
- **College pay estimate**, salaried staff postings: the college's average salary for full-time staff in the
  matching [IPEDS](https://nces.ed.gov/ipeds/) category, shown even when the posting states pay. A college-wide average, not this job's offer.
- **Teacher salary** (Districts tab): the Montana Department of Labor & Industry's Teacher Compensation Report
  ([Labor Market Information publications](https://lmi.mt.gov/Publications)),
  average and 10th-90th percentile by district. DLI keeps no archive, so `k12_salary_history.csv` holds each
  edition the dashboard has captured.

## Vacancy rate

Current teaching postings divided by the district's full-time-equivalent teachers ([NCES Common Core of
Data](https://nces.ed.gov/ccd/)), or
current faculty postings divided by the college's full-time instructional staff (IPEDS). It is left blank under
10 FTE, where a few postings would give a misleading rate.

## Last seen on its board

The K-12 Jobs table's "Last seen on its board" is the latest day the posting was found on its job board. From
2026-11-14 to December 2026 a daily check read every board on the hiring platforms that give each posting a lasting ID (AppliTrack, SchoolSpring, TedK12,
Tyler Portico and Red Rover) and kept the days it saw each posting; the date is the later of that and the last
update. Postings on other boards, and OPI Jobs for Teachers postings, show the date of the last update (weekly).
The table still lists a posting until the next update finds it gone: an earlier date than today's, on a board checked
daily, means the posting has since come down from that board. Measured over 6 updates from 2026-11-17, about 1% of the
postings shown were already gone from their board by the day before the next update.

## Listing duration

The Listing Duration tab lists each posting with the first and last update that showed it (`job_duration_spells.csv`,
`he_job_duration_spells.csv`). Days listed is the span from the first to the last sighting, plus half the time to the next update once
the posting is gone (nothing is added while it is still listed: the same end the posting spells use); a posting
that disappears for more than 21 days and comes back under the same title starts a new row. It starts at the
first sighting, which is often after the posting went up, and "no longer listed" means only that it stopped
appearing.

Days listed is not time to fill: filled jobs can stay posted, and open jobs get reposted. For that reason the tab
shows the table only, without medians or charts, until a more careful measure has been checked.

That measure is built and published at the repository root (`posting_spells_k12.csv`, `posting_durations_k12.csv`
and their HE counterparts), not yet on the dashboard:

- **Start:** the board's posted date when plausible (on or before the first sighting, at most a year earlier);
  otherwise the first update that found it. A posting already listed the first time the dashboard read its board has
  an unknown start (*left-censored*).
- **End:** a posting counts as ended only when its board was read successfully in the next update and it was gone. If
  the board failed or moved, the end is unknown (*censored*). Where the daily check that
  ran until December 2026 covered the board (AppliTrack, SchoolSpring, Red Rover, Tyler Portico), the end is dated to the day: between the last day the
  daily check saw the posting and the next day it read the board (`End_Precision`).
- **Left out of the medians, but kept in the files:** standing ads and pools ("Substitute Teachers", always
  hiring), boards that stopped changing (frozen), same-title postings that can't be told apart, unknown starts, and
  OPI postings.
- Medians use the Kaplan-Meier method, so postings still listed count for as long as they've been up. The mechanics,
  with a worked example, are in the edjobs package's [posting spells vignette](https://github.com/bostickmike/edjobs/blob/main/vignettes/posting-spells.Rmd).

## Context data

District and college context comes from public sources, joined by NCES or IPEDS id:

- [NCES Common Core of Data](https://nces.ed.gov/ccd/): staff, enrollment, free and reduced-price lunch.
- [OPI school finance](https://opi.mt.gov/Leadership/Finance-Grants/School-Finance): General Fund expenditure.
- [Census American Community Survey](https://www.census.gov/programs-surveys/acs) (5-year): county income, rent,
  mining and energy jobs, population change, with margins of error.
- [Census SAIPE](https://www.census.gov/programs-surveys/saipe.html): child poverty by district, with its range.
- [IPEDS](https://nces.ed.gov/ipeds/): faculty pay and count, enrollment, staff pay; Federal Student Aid: Pell share.
- BLS [OEWS](https://www.bls.gov/oes/) and [QCEW](https://www.bls.gov/cew/): regional pay by role, county school pay.

District staff and enrollment are read from NCES's own files. School lunch, IPEDS and Federal Student Aid figures come
through the [Urban Institute Education Data Portal](https://educationdata.urban.org). The Data tab lists when each was last retrieved.

A blank means the source has no figure (suppressed for small districts, or not reported), not that the dashboard
skipped it. When a source fails in a update, the previous update's values are kept rather than blanked.

## Files and history

- `combinedclean.csv`, `hedata.xlsx`, `allnow.csv` and `allnow_he.csv` hold the latest update only. The other files
  grow by one update at a time.
- Every update also saves the raw postings (`Archivek12_Data/`, `Archived_HE_Data/`). The history files can be rebuilt
  from them exactly, and every update checks that they are.
- A change to a counting rule applies from the next update on; earlier updates keep the counts they had, unless the
  history is recomputed from the raw files, which the dashboard notes where it shows (as under the K-12 multi-year
  chart, for OPI postings before 2026-11-03).

---

This page replaced `DATA_COOKBOOK.md` on 2026-11-23. The cookbook's engineering notes (dates, platform details,
how each rule was measured) are in that file's git history.
