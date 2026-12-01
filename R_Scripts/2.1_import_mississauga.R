#### Mississauga Planning Data ####

# Rezonings (with proposed units) and addresses are open data layers. CoA files are not published as data;
# they come from the public eScribe agenda pages (file numbers, address, ward, applicant, hearing date).
# eScribe's PDF attachments sit behind a browser check, so CoA descriptions are not collected.
# eScribe agendas start in January 2020; earlier hearings are only in scattered PDFs
source("R_Scripts/0_Functions.R")
pacman::p_load(rvest,
               httr2)

MISSISSAUGA_GIS <- "https://services6.arcgis.com/hM5ymMLbxIyWTjn2/arcgis/rest/services"
MISSISSAUGA_DIR <- "Data/Building_permit_data/Mississauga"
ESCRIBE         <- "https://pub-mississauga.escribemeetings.com"
USER_AGENT      <- "Mozilla/5.0 (research data collection)"

#### Rezoning Applications ####

Mississauga_rezoning <- read_arcgis_layer(paste0(MISSISSAUGA_GIS, "/Rezoning_Applications/FeatureServer/0")) %>%
  add_lon_lat() %>%
  mutate(across(c(APPLICATION_DATE, APPROVAL_DATE), arcgis_date))

nrow(Mississauga_rezoning)
count(Mississauga_rezoning, year = year(APPLICATION_DATE))

write_csv(Mississauga_rezoning, file.path(MISSISSAUGA_DIR, "mississauga_rezoning_applications.csv"))

#### Address Points ####

Mississauga_addresses <- read_arcgis_layer(paste0(MISSISSAUGA_GIS, "/Address/FeatureServer/0"), page_size = 2000) %>%
  st_drop_geometry() %>%
  filter(is.na(UNIT_NO)) %>%
  transmute(key = street_key(FULLNAME),
            lon = LONGITUDE,
            lat = LATITUDE) %>%
  filter(!is.na(key)) %>%
  distinct(key, .keep_all = TRUE)

nrow(Mississauga_addresses)

write_csv(Mississauga_addresses, file.path(MISSISSAUGA_DIR, "mississauga_address_points.csv"))

#### Committee of Adjustment Agendas ####

# Meeting list from the eScribe calendar
Meetings <- request(paste0(ESCRIBE, "/MeetingsCalendarView.aspx/GetCalendarMeetings")) %>%
  req_user_agent(USER_AGENT) %>%
  req_body_json(list(calendarStartDate = "2020-01-01", calendarEndDate = "2024-12-31")) %>%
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

# Each agenda item is: file number(s), attachments, "ADDRESS (WARD n)", then (until mid-2022) the applicant.
# File numbers are written "A191/21" until mid-2022 and "B37.22, A304.22" after
FILE_PATTERN <- "^[AB]\\s?-?\\d+[/.,]\\d{2}"
WARD_PATTERN <- regex("\\(WARD \\d+\\)", ignore_case = TRUE)

coa_items <- list()
for (i in seq_len(nrow(Meetings))) {
  # The portal rate-limits (HTTP 429), so keep to 10 pages a minute and back off when asked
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

  file_lines <- which(str_detect(lines, FILE_PATTERN))
  for (j in file_lines) {
    # the address is the first "(WARD n)" line after the file numbers, before the next item
    next_item <- min(c(file_lines[file_lines > j], length(lines) + 1))
    ward_line <- which(str_detect(lines, WARD_PATTERN) & seq_along(lines) > j & seq_along(lines) < next_item)[1]
    if (is.na(ward_line)) next
    applicant <- lines[ward_line + 1]
    coa_items[[length(coa_items) + 1]] <- tibble(meeting_date = Meetings$meeting_date[i],
                                                 files        = lines[j],
                                                 address      = str_squish(str_remove(lines[ward_line], WARD_PATTERN)),
                                                 ward         = str_extract(lines[ward_line], regex("(?<=WARD )\\d+", ignore_case = TRUE)),
                                                 # newer agendas go straight to the next item number
                                                 applicant    = ifelse(str_detect(applicant, "^\\d+\\.\\d+$"), NA, applicant))
  }
}

# One row per file number; a file deferred to later hearings keeps its first hearing date
Mississauga_coa <- bind_rows(coa_items) %>%
  mutate(file = str_extract_all(files, "[AB]\\s?-?\\d+[/.,]\\d{2}")) %>%
  unnest(file) %>%
  # one format for both eras: "A304/22"
  mutate(file = str_replace(str_remove_all(file, "[\\s-]"), "[.,](\\d{2})$", "/\\1")) %>%
  arrange(meeting_date) %>%
  distinct(file, .keep_all = TRUE) %>%
  mutate(consent = str_starts(file, "B"),
         key     = street_key(address)) %>%
  left_join(Mississauga_addresses, by = "key")

nrow(Mississauga_coa)
count(Mississauga_coa, year = year(meeting_date), consent)
mean(!is.na(Mississauga_coa$lon))

write_csv(Mississauga_coa, file.path(MISSISSAUGA_DIR, "mississauga_coa_escribe.csv"))
