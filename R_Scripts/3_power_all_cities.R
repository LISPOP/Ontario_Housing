#### Power for the Notice Design, All Cities ####

# Z = respondent lives within r m of a notice-bearing application (rezoning or CoA) filed in the
#     window before the survey; Z = 0 = no such application within r (pre-survey or same year)
# D = construction on that application started before the survey (Toronto only, from permit links)
# ITT = effect of Z on the DV; LATE = ITT / first stage, where first stage = P(D = 1 | Z = 1)
# Run R_Scripts/2.1_import_planning_applications.R and R_Scripts/3_toronto_notice_power.R first
source("R_Scripts/0_Functions.R")

PERMIT_DIR  <- "Data/Building_permit_data"
SURVEY_DATE <- as_date("2022-05-18")
# Ontario MNR Lambert, metres
ONTARIO_CRS <- 3161
WINDOWS     <- c(2, 5)
RADII       <- tribble(~notice,     ~radius,
                       "Rezoning",  120,
                       "Rezoning",  250,
                       "Rezoning",  500,
                       "CoA",       60,
                       "CoA",       120,
                       "CoA",       250,
                       "CoA new housing", 60,
                       "CoA new housing", 120,
                       "CoA new housing", 250)
# Layers that only start in 2020 can't support the 5-year window: older notices are missing, so respondents
# near them would be counted as controls. These city-notice pairs only enter windows that start after this date
COVERAGE_START <- tribble(~city,         ~notice,           ~coverage_start,
                          "Ottawa",      "Rezoning",        as_date("2020-01-01"),
                          "Mississauga", "CoA",             as_date("2020-01-01"),
                          "Mississauga", "CoA new housing", as_date("2020-01-01"),
                          "Brantford",   "CoA",             as_date("2019-01-01"),
                          "Brantford",   "CoA new housing", as_date("2019-01-01"))
# Two-sided 5% test with 80% power
CRITICAL    <- qnorm(0.975) + qnorm(0.80)
# Assumed intra-cluster correlation for respondents sharing the same nearby application
ICC         <- 0.05

#### Helper Functions ####

# Read as text so files with a malformed date (e.g. Brampton's year 0204) still stack; converted below
read_planning <- function(file) {
  applications <- read_csv(file.path(PERMIT_DIR, file), col_types = cols(.default = "c"))
  return(applications)
}

# Standard columns for every city: one row per application with a point location
standardise_notices <- function(applications, city, notice, id, date = NULL, year = NULL,
                                lon = "lon", lat = "lat", started = NULL) {
  # Built as vectors first: inside tibble() a new `date` column would mask the `date` argument
  app_dates <- if (is.null(date)) as_date(rep(NA, nrow(applications))) else as_date(applications[[date]])
  app_years <- if (is.null(year)) year(app_dates) else as.numeric(applications[[year]])
  app_start <- if (is.null(started)) NA else as_date(applications[[started]]) < SURVEY_DATE
  notices <- tibble(city    = city,
                    notice  = notice,
                    app_id  = as.character(applications[[id]]),
                    date    = app_dates,
                    year    = app_years,
                    lon     = as.numeric(applications[[lon]]),
                    lat     = as.numeric(applications[[lat]]),
                    started = app_start) %>%
    filter(!is.na(lon), !is.na(lat), !is.na(year)) %>%
    distinct(app_id, .keep_all = TRUE)
  return(notices)
}

# Timing relative to the survey. Cities with only a year get the whole calendar year,
# so 2022 files can't be placed before or after May 2022 and are set aside
classify_timing <- function(notices, window) {
  notices <- notices %>%
    mutate(timing = case_when(!is.na(date) & date >= SURVEY_DATE - years(window) & date < SURVEY_DATE ~ "pre",
                              !is.na(date) & date >= SURVEY_DATE & date < SURVEY_DATE + years(2)  ~ "post",
                              !is.na(date)                                                         ~ "other",
                              year >= 2022 - window & year <= 2021                                ~ "pre",
                              year == 2022                                                         ~ "ambiguous",
                              year %in% 2023:2024                                                  ~ "post",
                              TRUE                                                                 ~ "other"))
  return(notices)
}

# Minimum detectable effect in SD units, inflated for respondents clustered around the same application
mde <- function(n_treated, n_control, cluster_size = 1) {
  deff <- 1 + (cluster_size - 1) * ICC
  se   <- sqrt(deff) * sqrt(1 / n_treated + 1 / n_control)
  return(CRITICAL * se)
}

#### Load Respondents ####

# Street-level postal codes only (PCtype 1), so distances of 60-250 m mean something
Respondents <- read_sav("Data/opes22_2025-03-03.sav",
                        col_select = c(ResponseId, CSDname, LAT, LONG, PCtype)) %>%
  mutate(city = as.character(as_factor(CSDname))) %>%
  filter(PCtype == 1)

count(Respondents, city, sort = TRUE)

#### Load Notices ####

Toronto_rezoning <- read_planning("Toronto/toronto_rezoning_permit_link.csv") %>%
  mutate(X = as.numeric(X),
         Y = as.numeric(Y)) %>%
  st_as_sf(coords = c("X", "Y"), crs = 7991, remove = FALSE) %>%
  st_transform(4326) %>%
  mutate(lon = st_coordinates(.)[, 1],
         lat = st_coordinates(.)[, 2]) %>%
  st_drop_geometry()

Ottawa_development <- read_planning("Ottawa/ottawa_development_applications.csv") %>%
  filter(APPLICATION_TYPE_EN %in% c("Zoning By-law Amendment", "Official Plan Amendment", "Plan of Subdivision"))

Hamilton_development <- read_planning("Hamilton/hamilton_development_applications.csv")

London_rezoning <- bind_rows(read_planning("London/london_zoning_active.csv"),
                             read_planning("London/london_opa_zoning_active.csv"),
                             read_planning("London/london_opa_active.csv"),
                             read_planning("London/london_zoning_archived.csv"),
                             read_planning("London/london_opa_zoning_archived.csv"),
                             read_planning("London/london_opa_archived.csv"))

London_coa <- bind_rows(read_planning("London/london_minor_variance_active.csv"),
                        read_planning("London/london_minor_variance_archived.csv"),
                        read_planning("London/london_consent_archived.csv"))

Vaughan_development <- bind_rows(read_planning("Vaughan/vaughan_development_active.csv"),
                                 read_planning("Vaughan/vaughan_development_closed.csv")) %>%
  filter(AppTpe %in% c("DZBA", "DOPA"))

Barrie_rezoning <- read_planning("Barrie/barrie_planning_applications.csv") %>%
  filter(Application_Type %in% c("RE-ZONING", "OPA", "DRAFT PLAN SUBDIVISION"))

# CoA files that create a lot, a new residential building or an added unit, classified from their
# descriptions with classify_new_housing() (0_Functions.R); London's files have no description
Toronto_coa <- read_planning("Toronto/toronto_coa_permit_link.csv") %>%
  mutate(new_housing = classify_new_housing(DESCRIPTION))

Coa_links <- list(Brampton  = read_planning("Brampton/brampton_coa_permit_link.csv"),
                  Hamilton  = read_planning("Hamilton/hamilton_coa_permit_link.csv"),
                  Kitchener = read_planning("Kitchener/kitchener_coa_permit_link.csv"),
                  Guelph    = read_planning("Guelph/guelph_coa_permit_link.csv"),
                  Barrie    = read_planning("Barrie/barrie_coa_permit_link.csv"),
                  Windsor   = read_planning("Windsor/windsor_coa_classified.csv"),
                  Mississauga = read_planning("Mississauga/mississauga_coa_permit_link.csv"),
                  Brantford = read_planning("Brantford/brantford_coa_classified.csv"))

coa_notices <- list()
for (city in names(Coa_links)) {
  date_col <- if (city == "Hamilton") NULL else "coa_date"
  year_col <- if (city == "Hamilton") "coa_year" else NULL
  started  <- if (city %in% c("Windsor", "Brantford")) NULL else "construction_start"
  coa_notices[[length(coa_notices) + 1]] <- standardise_notices(Coa_links[[city]], city, "CoA", "coa_id",
                                                                date = date_col, year = year_col, started = started)
  coa_notices[[length(coa_notices) + 1]] <- standardise_notices(filter(Coa_links[[city]], new_housing == "TRUE"), city, "CoA new housing", "coa_id",
                                                                date = date_col, year = year_col, started = started)
}

# CoA files outside Toronto come from R_Scripts/3_coa_permit_links.R, so they carry their own construction start
Notices <- bind_rows(
  standardise_notices(Toronto_rezoning, "Toronto", "Rezoning", "APPLICATION#", date = "date_submitted", started = "construction_start"),
  standardise_notices(Toronto_coa, "Toronto", "CoA", "REFERENCE_FILE#", date = "in_date", started = "construction_start"),
  standardise_notices(filter(Toronto_coa, new_housing), "Toronto", "CoA new housing", "REFERENCE_FILE#", date = "in_date", started = "construction_start"),
  standardise_notices(Ottawa_development, "Ottawa", "Rezoning", "APPLICATION_NUMBER", date = "APPLICATION_DATE", lon = "LONGITUDE", lat = "LATITUDE"),
  standardise_notices(read_planning("Brampton/brampton_opa_zba_subdivision.csv"), "Brampton", "Rezoning", "FILE_NUMBER", date = "DATE_RECEIVED"),
  standardise_notices(filter(Hamilton_development, FILE_TYPE %in% c("Zoning Amendment", "Official Plan Amendment", "Subdivision")), "Hamilton", "Rezoning", "FILE_NUM", year = "FILE_YEAR"),
  standardise_notices(London_rezoning, "London", "Rezoning", "FileNumber", year = "YearOpened"),
  standardise_notices(London_coa, "London", "CoA", "FileNumber", year = "YearOpened"),
  standardise_notices(Vaughan_development, "Vaughan", "Rezoning", "FileNum", date = "RcvdDte"),
  standardise_notices(Barrie_rezoning, "Barrie", "Rezoning", "File_No", date = "Date_Application_Received"),
  standardise_notices(read_planning("Mississauga/mississauga_rezoning_applications.csv"), "Mississauga", "Rezoning", "APP_FILE_NO", date = "APPLICATION_DATE"),
  bind_rows(coa_notices))

count(Notices, city, notice)

Notices <- Notices %>%
  st_as_sf(coords = c("lon", "lat"), crs = 4326) %>%
  st_transform(ONTARIO_CRS)

Respondents <- Respondents %>%
  filter(city %in% unique(Notices$city)) %>%
  st_as_sf(coords = c("LONG", "LAT"), crs = 4326) %>%
  st_transform(ONTARIO_CRS)

#### Respondent Counts by City ####

power_rows <- list()
for (window in WINDOWS) {
  timed_notices <- classify_timing(Notices, window)
  for (i in seq_len(nrow(RADII))) {
    notice_type <- RADII$notice[i]
    radius      <- RADII$radius[i]
    for (city_name in unique(timed_notices$city[timed_notices$notice == notice_type])) {
      coverage <- filter(COVERAGE_START, city == city_name, notice == notice_type)$coverage_start
      if (length(coverage) == 1 && SURVEY_DATE - years(window) < coverage) next
      city_resp    <- filter(Respondents, city == city_name)
      city_notices <- filter(timed_notices, city == city_name, notice == notice_type)
      pre_notices  <- filter(city_notices, timing == "pre")

      near_pre  <- lengths(st_is_within_distance(city_resp, pre_notices, radius)) > 0
      near_amb  <- lengths(st_is_within_distance(city_resp, filter(city_notices, timing == "ambiguous"), radius)) > 0
      near_post <- lengths(st_is_within_distance(city_resp, filter(city_notices, timing == "post"), radius)) > 0
      near_started <- lengths(st_is_within_distance(city_resp, filter(pre_notices, started %in% TRUE), radius)) > 0

      treated <- near_pre
      control <- !near_pre & !near_amb

      # Respondents per application, using each treated respondent's nearest pre-survey application
      n_clusters <- if (sum(treated) > 0) n_distinct(st_nearest_feature(city_resp[treated, ], pre_notices)) else 0

      power_rows[[length(power_rows) + 1]] <- tibble(window          = window,
                                                     notice          = notice_type,
                                                     radius          = radius,
                                                     city            = city_name,
                                                     respondents     = nrow(city_resp),
                                                     n_treated       = sum(treated),
                                                     n_control       = sum(control),
                                                     n_not_yet       = sum(control & near_post),
                                                     n_clusters      = n_clusters,
                                                     first_stage     = if (all(is.na(pre_notices$started))) NA else mean(near_started[treated]),
                                                     date_precision  = if (all(is.na(city_notices$date))) "year" else "day")
    }
  }
}
Power <- bind_rows(power_rows)

#### Minimum Detectable Effects ####

# Only Toronto has permit links, so other cities borrow Toronto's first stage for the same notice, radius and window
toronto_first_stage <- Power %>%
  filter(city == "Toronto") %>%
  select(window, notice, radius, toronto_first_stage = first_stage)

Power <- Power %>%
  left_join(toronto_first_stage, by = c("window", "notice", "radius")) %>%
  mutate(cluster_size      = ifelse(n_clusters > 0, n_treated / n_clusters, 1),
         se                = ifelse(n_treated >= 5 & n_control >= 5,
                                    mde(n_treated, n_control, cluster_size) / CRITICAL, NA),
         mde_itt           = CRITICAL * se,
         # A city's own first stage needs permit links and at least 10 treated respondents; otherwise Toronto's
         own_first_stage   = !is.na(first_stage) & n_treated >= 10,
         first_stage_used  = ifelse(own_first_stage, first_stage, toronto_first_stage),
         first_stage_from  = ifelse(own_first_stage, "own", "Toronto"),
         mde_late          = mde_itt / first_stage_used)

# Pooled across cities with city fixed effects: precision-weighted combination of the city estimates
Pooled <- Power %>%
  filter(!is.na(se)) %>%
  group_by(window, notice, radius) %>%
  summarise(city        = "Pooled",
            respondents = sum(respondents),
            n_treated   = sum(n_treated),
            n_control   = sum(n_control),
            n_not_yet   = sum(n_not_yet),
            # first stage before se, since se is overwritten by the pooled value
            first_stage_used = weighted.mean(first_stage_used, 1 / se^2),
            se          = 1 / sqrt(sum(1 / se^2)),
            .groups     = "drop") %>%
  mutate(mde_itt  = CRITICAL * se,
         mde_late = mde_itt / first_stage_used)

Power <- bind_rows(Power, Pooled) %>%
  arrange(window, notice, radius, city == "Pooled", -respondents)

write_csv(Power, "Tables/power_all_cities.csv")

#### Main Specification ####

# 5-year window; statutory notice radii (120 m rezoning, 60 m CoA) plus one wider band each
Power %>%
  filter(window == 5,
         (notice == "Rezoning" & radius %in% c(120, 250)) | (str_detect(notice, "CoA") & radius %in% c(60, 120))) %>%
  transmute(notice,
            radius,
            city,
            n             = respondents,
            `Z = 1`       = n_treated,
            `Z = 0`       = n_control,
            `First stage` = round(first_stage_used, 2),
            `From`        = first_stage_from,
            `MDE ITT (SD)`  = round(mde_itt, 2),
            `MDE LATE (SD)` = round(mde_late, 2)) %>%
  print(n = Inf)
