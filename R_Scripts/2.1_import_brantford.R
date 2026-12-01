#### Brantford Planning Data ####

# Brantford's open data (planning applications, building permits) only starts in late 2022/2023, after the
# survey. Committee of Adjustment files from 2019 on come from the public eScribe agenda pages, which give
# file numbers, address and the staff recommendation describing the proposal
source("R_Scripts/0_Functions.R")
pacman::p_load(rvest,
               httr2)

BRANTFORD_GIS <- "https://services.arcgis.com/aji2lCmjXt0KpGzI/arcgis/rest/services"
BRANTFORD_DIR <- "Data/Building_permit_data/Brantford"
ESCRIBE       <- "https://pub-brantford.escribemeetings.com"
USER_AGENT    <- "Mozilla/5.0 (research data collection)"

dir.create(BRANTFORD_DIR, showWarnings = FALSE)

#### Open Data Layers ####

Brantford_planning <- read_arcgis_layer(paste0(BRANTFORD_GIS, "/Planning_Application_Open_Data_view/FeatureServer/0")) %>%
  add_lon_lat() %>%
  mutate(across(c(Submitted_date, Deemed_Completed_Date, Approved_Date, Meeting_Date), arcgis_date))

count(Brantford_planning, year = year(Submitted_date))

write_csv(Brantford_planning, file.path(BRANTFORD_DIR, "brantford_planning_applications.csv"))

# Building permits are downloaded by R_Scripts/2.1_download_arcgis_permits.R (brantford_permits.gpkg)

Brantford_addresses <- read_arcgis_layer(paste0(BRANTFORD_GIS, "/OP_Site_Addresses2/FeatureServer/0"), page_size = 2000) %>%
  add_lon_lat() %>%
  transmute(key = street_key(FULLADDRESS),
            lon,
            lat) %>%
  filter(!is.na(key)) %>%
  distinct(key, .keep_all = TRUE)

write_csv(Brantford_addresses, file.path(BRANTFORD_DIR, "brantford_address_points.csv"))

#### Committee of Adjustment Agendas ####

Meetings <- request(paste0(ESCRIBE, "/MeetingsCalendarView.aspx/GetCalendarMeetings")) %>%
  req_user_agent(USER_AGENT) %>%
  req_body_json(list(calendarStartDate = "2017-01-01", calendarEndDate = "2022-12-31")) %>%
  req_retry(max_tries = 6, backoff = ~ 120) %>%
  req_perform() %>%
  resp_body_json(simplifyVector = TRUE)

Meetings <- Meetings$d %>%
  as_tibble() %>%
  filter(MeetingName == "Committee of Adjustment") %>%
  transmute(meeting_id   = ID,
            meeting_date = as_date(str_sub(StartDate, 1, 10), format = "%Y/%m/%d")) %>%
  distinct()

count(Meetings, year = year(meeting_date))

# Items look like "Application B14-2021, B15-2021, A20-2021 - West of Cumberland Street, 2021-368",
# followed by the attachment, applicant and agent, then the staff recommendation ("THAT Application ...")
FILE_PATTERN <- "[AB]\\d+[-/]\\d{4}"
ITEM_PATTERN <- paste0("^Applications? ", FILE_PATTERN)

coa_items <- list()
for (i in seq_len(nrow(Meetings))) {
  # keep to 10 pages a minute and back off if the portal rate-limits
  page <- request(paste0(ESCRIBE, "/Meeting.aspx")) %>%
    req_url_query(Id = Meetings$meeting_id[i], Agenda = "Agenda", lang = "English") %>%
    req_user_agent(USER_AGENT) %>%
    req_throttle(rate = 10 / 60) %>%
    req_retry(max_tries = 6, backoff = ~ 120) %>%
    req_perform() %>%
    resp_body_html()

  lines <- page %>%
    html_element("body") %>%
    html_text2() %>%
    str_split("\n") %>%
    unlist() %>%
    str_squish()
  lines <- lines[lines != ""]

  item_lines <- which(str_detect(lines, ITEM_PATTERN))
  for (j in item_lines) {
    next_item <- min(c(item_lines[item_lines > j], length(lines) + 1))
    body      <- lines[seq(j + 1, length.out = next_item - j - 1)]
    coa_items[[length(coa_items) + 1]] <- tibble(meeting_date = Meetings$meeting_date[i],
                                                 header       = lines[j],
                                                 description  = paste(body[!str_detect(body, "\\.pdf$|^Applicant|^Agent|^Owner|^\\d+\\.\\d+$")],
                                                                      collapse = " "))
  }
}

# One row per file number; a deferred file keeps its first hearing date
Brantford_coa <- bind_rows(coa_items) %>%
  mutate(file = str_extract_all(header, FILE_PATTERN)) %>%
  unnest(file) %>%
  mutate(file = str_replace(file, "-", "/")) %>%
  arrange(meeting_date) %>%
  distinct(file, .keep_all = TRUE) %>%
  # Headers vary by year: "A07/2022 - 84 Cooke Avenue, 2022-257", "A24/2018 - 19 Pollard Street - Minor
  # Variance (2019-267)", "B08/2019 (2019-179)" (no address). Keep the first address of a pair
  mutate(address = header %>%
           str_remove("^Applications?\\s*") %>%
           str_remove("^([AB]\\d+[-/]\\d{4}\\s*(,|&|and)?\\s*)+") %>%
           str_remove("^[-–\\s]+") %>%
           str_remove("(,\\s*\\d{4}-\\d+)+\\s*$") %>%
           str_remove("\\s*\\(\\d{4}-\\d+\\)\\s*$") %>%
           str_remove("\\s+[-–]\\s+.*$") %>%
           str_remove("\\s*\\(.*\\)") %>%
           # "288 & 298 Murray Street" or "7, 33 & 43 Erie Avenue" -> first number and the street
           str_replace("^(\\d+)((,\\s*|\\s*&\\s*)\\d+)+\\s+", "\\1 ") %>%
           str_split_i(" and | & |, ", 1) %>%
           str_squish() %>%
           na_if(""),
         key     = street_key(address),
         consent = str_starts(file, "B")) %>%
  left_join(Brantford_addresses, by = "key")

# parse check: files per year, so a change in agenda format shows up as a gap
count(Brantford_coa, year = year(meeting_date), consent)
mean(!is.na(Brantford_coa$lon))

write_csv(Brantford_coa, file.path(BRANTFORD_DIR, "brantford_coa_escribe.csv"))
