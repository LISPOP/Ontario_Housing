#### Toronto Rezoning Notice and Construction: Power Count ####

# Z = a rezoning (OZ) application near the respondent before the survey (Planning Act notice)
# D = construction on that application started before the survey (first new-building or partial permit)
source("R_Scripts/0_Functions.R")
# address_key() is in 0_Functions.R

TORONTO_DIR  <- "Data/Building_permit_data/Toronto"
SURVEY_DATE  <- as_date("2022-05-18")
# Application X/Y are NAD27 MTM zone 10; checked against address points (median gap ~10 m)
TORONTO_CRS  <- 7991
RADII        <- c(120, 250, 500, 1000)
LINK_RADIUS  <- 50
# Permits that mark the start of construction
START_WORK   <- "^New Building|^Partial Permit"

#### Load Respondents ####

Toronto_respondents <- read_sav("Data/opes22_2025-03-03.sav",
                                col_select = c(ResponseId, CSDname, postal_code, LAT, LONG)) %>%
  filter(str_detect(as.character(as_factor(CSDname)), "^Toronto"))

nrow(Toronto_respondents)
# 486 respondents, all with full postal codes

Toronto_respondents <- Toronto_respondents %>%
  st_as_sf(coords = c("LONG", "LAT"), crs = 4326) %>%
  st_transform(TORONTO_CRS)

#### Load Address Points ####

Toronto_address_points <- read_csv(file.path(TORONTO_DIR, "toronto_address_points.csv"), col_types = "cc") %>%
  mutate(lon = as.numeric(str_extract(geometry, "(?<=\\[)-?[0-9.]+")),
         lat = as.numeric(str_extract(geometry, "-?[0-9.]+(?=\\])")),
         key = str_to_upper(ADDRESS_FULL)) %>%
  filter(!is.na(lon)) %>%
  distinct(key, .keep_all = TRUE) %>%
  select(key, lon, lat)

#### Load Development Applications ####

# One row per address; an application can cover several addresses
Development_addresses <- read_csv(file.path(TORONTO_DIR, "toronto_development_applications.csv"),
                                  show_col_types = FALSE) %>%
  filter(between(X, 290000, 330000),
         between(Y, 4820000, 4860000)) %>%
  mutate(key            = address_key(STREET_NUM, STREET_NAME, STREET_TYPE, STREET_DIRECTION),
         date_submitted = as_date(DATE_SUBMITTED))

Rezoning_apps <- Development_addresses %>%
  filter(APPLICATION_TYPE == "OZ") %>%
  group_by(`APPLICATION#`) %>%
  summarise(date_submitted = min(date_submitted),
            status         = first(STATUS),
            description    = first(DESCRIPTION),
            ward           = first(WARD_NAME),
            n_addresses    = n(),
            X              = mean(X),
            Y              = mean(Y)) %>%
  ungroup() %>%
  # Residential intensification rather than e.g. lifting a holding symbol or employment uses
  mutate(residential = str_detect(description, regex("residential|dwelling|units|storey|townhouse|apartment|condominium|mixed.use", ignore_case = TRUE)))

nrow(Rezoning_apps)
count(Rezoning_apps, residential)

#### Load Construction Permits ####

Toronto_permits <- bind_rows(read_csv(file.path(TORONTO_DIR, "Cleared Building Permits since 2017.csv"),
                                      col_types = cols(.default = "c")),
                             read_csv(file.path(TORONTO_DIR, "toronto_active_building_permits.csv"),
                                      col_types = cols(.default = "c")))

Start_permits <- Toronto_permits %>%
  filter(str_detect(WORK, START_WORK) | PERMIT_TYPE == "New Houses") %>%
  mutate(key         = address_key(STREET_NUM, STREET_NAME, STREET_TYPE, STREET_DIRECTION),
         issued      = as_date(ISSUED_DATE),
         application = as_date(APPLICATION_DATE),
         units       = as.numeric(DWELLING_UNITS_CREATED)) %>%
  filter(!is.na(issued)) %>%
  distinct(PERMIT_NUM, .keep_all = TRUE) %>%
  left_join(Toronto_address_points, by = "key")

nrow(Start_permits)
mean(!is.na(Start_permits$lon))

#### Link Rezonings to Permits ####

# 1. Same address as any address on the application
Address_links <- Development_addresses %>%
  filter(APPLICATION_TYPE == "OZ") %>%
  distinct(`APPLICATION#`, key) %>%
  inner_join(Start_permits %>% select(PERMIT_NUM, key, issued, application, units, STRUCTURE_TYPE),
             by = "key", relationship = "many-to-many") %>%
  mutate(method = "address")

# 2. Permit within LINK_RADIUS m of an application address (assemblies get new addresses)
Rezoning_points <- Development_addresses %>%
  filter(APPLICATION_TYPE == "OZ") %>%
  distinct(`APPLICATION#`, X, Y) %>%
  st_as_sf(coords = c("X", "Y"), crs = TORONTO_CRS)

Permit_points <- Start_permits %>%
  filter(!is.na(lon)) %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326) %>%
  st_transform(TORONTO_CRS)

# Houses are left to the address match, otherwise a new house next door gets linked to the rezoning
Spatial_links <- st_join(Rezoning_points,
                         Permit_points %>%
                           filter(PERMIT_TYPE != "New Houses",
                                  !str_detect(replace_na(STRUCTURE_TYPE, ""), "^SFD")) %>%
                           select(PERMIT_NUM, issued, application, units, STRUCTURE_TYPE),
                         join = st_is_within_distance, dist = LINK_RADIUS, left = FALSE) %>%
  st_drop_geometry() %>%
  mutate(method = "spatial")

# Keep permits applied for after the rezoning was submitted, so older buildings on the site don't count
Rezoning_links <- bind_rows(Address_links, Spatial_links) %>%
  left_join(Rezoning_apps %>% select(`APPLICATION#`, date_submitted), by = "APPLICATION#") %>%
  filter(application >= date_submitted) %>%
  arrange(`APPLICATION#`, issued, method) %>%
  group_by(`APPLICATION#`) %>%
  summarise(first_permit       = first(PERMIT_NUM),
            construction_start = min(issued),
            link_method        = first(method),
            n_permits          = n_distinct(PERMIT_NUM),
            units_created      = sum(units[!duplicated(PERMIT_NUM)], na.rm = TRUE)) %>%
  ungroup()

Rezoning_apps <- Rezoning_apps %>%
  left_join(Rezoning_links, by = "APPLICATION#")

count(Rezoning_apps, linked = !is.na(construction_start), link_method)

write_csv(Rezoning_apps, file.path(TORONTO_DIR, "toronto_rezoning_permit_link.csv"))

#### Project-Level First Stage ####

# Share of pre-survey rezonings with construction started by the survey and by now
Rezoning_apps %>%
  filter(residential,
         date_submitted >= SURVEY_DATE - years(5),
         date_submitted < SURVEY_DATE) %>%
  group_by(year = year(date_submitted)) %>%
  summarise(n                    = n(),
            `Started by survey`  = mean(replace_na(construction_start < SURVEY_DATE, FALSE)),
            `Started by now`     = mean(!is.na(construction_start)))

#### Respondent Exposure ####

Rezoning_sf <- Rezoning_apps %>%
  filter(residential) %>%
  st_as_sf(coords = c("X", "Y"), crs = TORONTO_CRS)

# Respondent x application distances (m)
distances <- st_distance(Toronto_respondents, Rezoning_sf)
distances <- matrix(as.numeric(distances), nrow = nrow(distances))

pre_5y   <- Rezoning_sf$date_submitted >= SURVEY_DATE - years(5) & Rezoning_sf$date_submitted < SURVEY_DATE
pre_2y   <- Rezoning_sf$date_submitted >= SURVEY_DATE - years(2) & Rezoning_sf$date_submitted < SURVEY_DATE
post_2y  <- Rezoning_sf$date_submitted >= SURVEY_DATE & Rezoning_sf$date_submitted < SURVEY_DATE + years(2)
started  <- replace_na(Rezoning_sf$construction_start < SURVEY_DATE, FALSE)

power_counts <- list()
for (r in RADII) {
  near <- distances <= r
  z_5y <- rowSums(near[, pre_5y, drop = FALSE]) > 0
  z_2y <- rowSums(near[, pre_2y, drop = FALSE]) > 0
  d_5y <- rowSums(near[, pre_5y & started, drop = FALSE]) > 0
  future_only <- !z_5y & rowSums(near[, post_2y, drop = FALSE]) > 0
  power_counts[[length(power_counts) + 1]] <- tibble(`Radius (m)`                  = r,
                                                     `Z = 1 (5 yrs)`               = sum(z_5y),
                                                     `Z = 1, D = 1`                = sum(z_5y & d_5y),
                                                     `Z = 1, D = 0`                = sum(z_5y & !d_5y),
                                                     `Z = 1 (2 yrs)`               = sum(z_2y),
                                                     `Not yet treated (next 2 yrs)` = sum(future_only),
                                                     `Never near`                  = sum(!z_5y & !future_only))
}
power_counts <- bind_rows(power_counts)

power_counts

#### Link Committee of Adjustment to Permits ####

# A variance usually enables an addition, new house or garden suite on that lot, so D for a CoA file is
# any construction permit at the same address applied for after the CoA file was opened
COA_PERMIT_TYPES <- c("New Houses",
                      "New Building",
                      "Building Additions/Alterations",
                      "Small Residential Projects",
                      "Residential Building Permit",
                      "Partial Permit",
                      "Conditional Permit")

Toronto_coa <- read_csv(file.path(TORONTO_DIR, "toronto_coa_geocoded.csv"),
                        col_types = cols(.default = "c")) %>%
  mutate(in_date = as_date(in_date))

Coa_permits <- Toronto_permits %>%
  filter(PERMIT_TYPE %in% COA_PERMIT_TYPES) %>%
  mutate(key         = address_key(STREET_NUM, STREET_NAME, STREET_TYPE, STREET_DIRECTION),
         issued      = as_date(ISSUED_DATE),
         application = as_date(APPLICATION_DATE),
         units       = as.numeric(DWELLING_UNITS_CREATED)) %>%
  filter(!is.na(issued)) %>%
  distinct(PERMIT_NUM, .keep_all = TRUE) %>%
  select(key, PERMIT_NUM, PERMIT_TYPE, issued, application, units)

Coa_links <- Toronto_coa %>%
  select(`REFERENCE_FILE#`, key, in_date) %>%
  inner_join(Coa_permits, by = "key", relationship = "many-to-many") %>%
  filter(application >= in_date) %>%
  group_by(`REFERENCE_FILE#`) %>%
  summarise(first_permit       = PERMIT_NUM[which.min(issued)],
            first_permit_type  = PERMIT_TYPE[which.min(issued)],
            construction_start = min(issued),
            units_permits      = sum(units, na.rm = TRUE)) %>%
  ungroup()

Toronto_coa <- Toronto_coa %>%
  left_join(Coa_links, by = "REFERENCE_FILE#")

# Share of CoA files with a permit by the survey, by year opened
Toronto_coa %>%
  filter(between(year(in_date), 2017, 2021)) %>%
  group_by(year = year(in_date)) %>%
  summarise(n                   = n(),
            `Permit by survey`  = mean(replace_na(construction_start < SURVEY_DATE, FALSE)),
            `Permit by now`     = mean(!is.na(construction_start)))

write_csv(Toronto_coa, file.path(TORONTO_DIR, "toronto_coa_permit_link.csv"))
