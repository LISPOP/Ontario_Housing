# Guelph data and the notice design: notes for agents

This folder holds Guelph's building permits, development applications and Committee of Adjustment (CoA)
files. It was built in a November–December 2026 session that also added planning-application and CoA data
for other cities and a power analysis. This file explains what is here, where it came from, what can go wrong,
and how it fits the wider project, so you don't have to rediscover it.

## ⚠️ `guelph_building_permits.csv` is sensitive: it cannot be recreated right now

This file is the complete November 27, 2026 download of Guelph's permit table (105,831 permits, 104,399 with
descriptions). Since then the city has reworked the layer. It no longer returns `Description`, count and
geojson queries fail, and json queries fail intermittently (see Sources). **A fresh download today would lose
the descriptions and may be incomplete.** Until the city's layer is fixed, treat this file as the only copy:

- **Don't re-run the permits section** of `R_Scripts/2.1_import_guelph_data.R`. It would overwrite this file
  with a version without descriptions. The other three Guelph layers are fine to re-download.
- **Don't open and re-save it in Excel or similar.** That happened once (November 29, 2026): dates were
  rewritten as two-digit years (`05-Feb-93`), which can't be read back for permits that go back to 1931, and
  the downstream linking broke.
- **Don't change or delete it** without keeping the original. It is committed (in Git LFS) on branch
  `import-building-permits-guelph`, commit `723dee1`. To restore it from the repository root:
  `git show 723dee1:Data/Building_permit_data/Guelph/guelph_building_permits.csv | git lfs smudge > Data/Building_permit_data/Guelph/guelph_building_permits.csv`
- **Check the expected format:** 105,831 rows, unique `OBJECTID_1`, ISO dates (`1993-02-05`), and
  `DATEISSUED` from 1931-09-23 to 2026-11-26.

## Why this data exists

The project tests whether living near proposed density changes housing attitudes in the OPES 2022 survey
(fielded **May 18–30, 2022**; respondents located by six-character postal code). The design:

- **Z** = a notice-bearing application near the respondent before the survey. That is a rezoning or Official
  Plan amendment (mailed notice within 120 m), or a CoA minor variance or severance (notice within 60 m).
  Building permits carry no public notice in Ontario.
- **D** = construction on that application started before the survey, from a linked building permit.
- **Estimands:** ITT (Z on the outcome) is the main estimate. 2SLS (ITT / first stage) is secondary because
  notice plausibly has a direct effect.

The full design, data coverage and power results are in `Write-Ups/notice_design_memo.qmd` (and `.pdf`).
Read that before changing anything downstream.

## Files

| File | Rows | What it is | Made by |
|---|---:|---|---|
| `guelph_building_permits.csv` | 105,831 | Every permit in the city's permit table, 1931 to Nov 26, 2026. **Sensitive: cannot be recreated (see above)** | November 27, 2026 download; `R_Scripts/2.1_import_guelph_data.R` |
| `guelph_development_applications.csv` | 296 | Site plans, pre-consultations, OPA/ZBA; has `INDATE` (received) | same |
| `guelph_active_development_map.csv` | 23 | Only the OPA/ZBA/subdivision files open now | same |
| `guelph_committee_of_adjustment.csv` | 992 | Minor variances and consents since 2016; `INDATE`, `FINALDATE` | same |
| `guelph_coa_permit_link.csv` | 983 | CoA files linked to permits, with a new-housing flag | `R_Scripts/3_coa_permit_links.R` |

Point layers have `lon`/`lat` (WGS84) added. Dates are ISO (`YYYY-MM-DD`).

## Sources

All four layers are on the city's ArcGIS server, `https://gismaps.guelph.ca/hosting/rest/services`. They
aren't listed on an open data page. The licence is the City of Guelph Open Data Licence v2
(`https://gismaps.guelph.ca/Images/OpenDataLicenceVersion2.pdf`).

| Data | Layer |
|---|---|
| Permits | `OpenData/OpenData1/FeatureServer/39` (a table, no geometry) |
| Development applications | `OpenData/OpenData1/FeatureServer/27` |
| Active development map | `External/ActiveDevelopmentApplications/FeatureServer/0` |
| Committee of Adjustment | `External/CommitteeOfAdjustment/FeatureServer/0` |

**Server quirks:**

- **The HTML pages are disabled.** Opening a layer URL in a browser gives "The administrator has disabled
  the Services Directory" (403). Add `?f=pjson` for metadata, or use `.../query?where=1%3D1&outFields=*&f=json`
  for rows.
- **The permits layer changed in late 2026.**
  - Fields were renamed to CamelCase (`FileNumber`, `Type`, `Status`, `DateIssued`, `DateClosed`, `Description`),
    and dates became real date fields (milliseconds since 1970). New helper fields were added
    (`DateIssued_Text`, `MyDate`, `IssueMonth`, `IssueDay`).
  - Count queries and `f=geojson` now return HTTP 500. `f=json` works if paged with
    `orderByFields=OBJECTID_1`, but still fails intermittently or times out.
  - `read_arcgis_table()` in `R_Scripts/0_Functions.R` pages on `exceededTransferLimit` and retries failed pages.
  - The import keeps the original upper-case column names (`FILENUMBER`, `TYPE`, `STATUS`, `DATEISSUED`,
    `DATECLOSED`, `DESCRIPTION`) and writes ISO dates, so downstream code didn't have to change.
- **Format history of the permits CSV.** Before this change, `DATEISSUED` was text like `Feb 05, 1993`. A copy in
  the format `05-Feb-93` turned up in one working folder. Don't use that format: two-digit years are ambiguous
  for permits that go back to the 1930s. If you find it, re-run the import.
- **ArcGIS paging bug.** `paste0()` writes 100000 as `1e+05`, which the server ignores, so it silently returns
  page 1 again. Always use `format(offset, scientific = FALSE)`, as `read_arcgis_layer()` and
  `read_arcgis_table()` do.

## Permit table: what the fields mean

- **No application date.** The best proxy is the file number: `YY NNNNNN STG RR TYP`.
  - `YY` is the year the file was opened.
  - `NNNNNN` is sequential within the year.
  - `STG` is the stage: `000`, or `FDN` (foundation) / `SUP` (superstructure) for large projects.
  - `RR` is the revision number.
  - `TYP` is the permit class.
- **`DATEISSUED`:** the date that row (stage or revision) was issued. Large projects have several rows under one
  base number (the first 9 characters, e.g. `24 006489`). The first construction date is the earliest
  `DATEISSUED` for the base number, usually the `FDN` row. Revisions carry later dates.
- **`DATECLOSED`:** depends on the status.
  - Normal permits: when the file was closed, usually after final inspection (median 206 days after issue).
  - `Superceded` / `Revised` rows: the date the next stage or revision was issued.
  - `Refused` / `Withdrawn` / `Expired`: the date of that outcome.
- **No dwelling-unit or construction-value field.** Units appear only in `DESCRIPTION` for multi-unit
  permits (e.g. "Two residential towers ... 383 units").
- **Non-permit rows are mixed in:** complaints, property inspections, CoA files, etc. Filter on `TYPE`.
- **Backyard suites** are mostly as-of-right since 2022–23: a building permit with no notice, so they are
  construction without Z. They only get CoA notice when they need a variance.

## Other caveats

- **The development-application layers drop closed files** (296 rows, mostly 2022 on), so they can't give
  rezonings before the survey. Guelph therefore enters the analysis through its CoA files only.
- **The CoA layer looks incomplete,** with about 100 files a year against roughly 220 in the province's quarterly
  reports. The permit table also has 1,848 `Committee of Adjustment` rows, which weren't used.
- **CoA-to-permit link:** a construction permit at the same address issued on or after the CoA file's
  `INDATE`.
  - Addresses are matched on `street_key()` (house number + street name + direction, no street type).
  - There is no permit application date, so issue date is used.
  - In the 5 years before the survey, 87% of CoA addresses are found in the permit data, and 53% of files had
    a permit by the survey.
- **New-housing flag:** `classify_new_housing()` (in `0_Functions.R`) reads the CoA description and returns TRUE
  for a new lot, a new residential building or an added unit. The consent work type `NEW LOT` overrides it.
  Validated at 90% agreement on Toronto's coded work types. About 20% of Guelph's CoA files are new housing.
- **The sample is small:** 24 Guelph respondents. At most about 15 are near a pre-survey CoA file, so Guelph
  only adds precision to the pooled estimate.

## Where Guelph fits in the pipeline

Run in this order from the project root (scripts `source("R_Scripts/0_Functions.R")`):

1. `2.1_download_arcgis_permits.R`: Brampton, Cambridge, Waterloo, Barrie, Brantford permits (`<city>_permits.gpkg`)
2. `2.1_import_guelph_data.R`: this folder
3. `2.1_import_ottawa_data.R`, `2.1_import_toronto_planning.R`
4. `2.1_import_planning_applications.R`: other cities' planning and CoA layers; geocodes Toronto CoA files
5. `2.1_import_mississauga.R` (about 25 min, rate-limited eScribe scrape) and `2.1_import_brantford.R` (about 7 min)
6. `3_toronto_notice_power.R`: links Toronto rezonings and CoA files to permits
7. `3_coa_permit_links.R`: CoA links and the new-housing flag for the other cities, including Guelph
8. `3_unit_counts.R`, then `3_power_all_cities.R`: unit counts and minimum detectable effects (`Tables/`)
9. `Write-Ups/notice_design_memo.qmd`: render with Quarto

The `R_Scripts/0_Functions.R` helpers this work added are `read_arcgis_layer()`, `read_arcgis_table()`,
`arcgis_date()`, `add_lon_lat()`, `address_key()`, `street_key()`, `classify_new_housing()` and `extract_units()`.

## Not available

These would need a request to the city:

- application dates for permits;
- rezonings before 2022 (try the city's "Proposed development in your community" posts back to 2013, or
  council agendas);
- the CoA files missing from the layer.
