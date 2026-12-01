#### Link Committee of Adjustment Files to Building Permits ####

# D for a CoA notice = construction on that lot: the first construction permit at the same address applied
# for (or issued, where there is no application date) on or after the date the CoA file was opened.
# Toronto is linked in R_Scripts/3_toronto_notice_power.R; this does the other cities with permit data.
# Windsor and London have CoA files but no public permit data, and Brantford's starts after the survey,
# so they can't be linked.
# Each file is also classified as new housing (new lot, new residential building or added unit) from its
# description and any structured lot-creation field; London's files have no description
source("R_Scripts/0_Functions.R")
# street_key() and classify_new_housing() are in 0_Functions.R

PERMIT_DIR  <- "Data/Building_permit_data"
SURVEY_DATE <- as_date("2022-05-18")

#### Helper Functions ####

# coa: coa_id, key, coa_date (NA where only a year is known), coa_year
# permits: key, applied, issued, permit_type, units (dwelling units created; NA where a city doesn't record them)
link_coa_permits <- function(coa, permits) {
  links <- coa %>%
    inner_join(permits, by = "key", relationship = "many-to-many") %>%
    mutate(permit_date = coalesce(applied, issued)) %>%
    filter(ifelse(is.na(coa_date), year(permit_date) >= coa_year, permit_date >= coa_date)) %>%
    group_by(coa_id) %>%
    summarise(construction_start = min(issued),
              first_permit_type  = permit_type[which.min(issued)],
              units_permits      = if (all(is.na(units))) NA_real_ else sum(units, na.rm = TRUE)) %>%
    ungroup()
  coa <- coa %>%
    mutate(address_in_permits = key %in% permits$key) %>%
    left_join(links, by = "coa_id")
  return(coa)
}

#### Kitchener ####

Kitchener_coa <- read_csv(file.path(PERMIT_DIR, "Kitchener", "kitchener_committee_of_adjustment.csv"),
                          show_col_types = FALSE) %>%
  transmute(coa_id   = APPLICATION_NO,
            # FOLDERNAME is "A 2015-024 - 411 Victoria St N"
            key      = street_key(str_remove(FOLDERNAME, "^.*? - ")),
            coa_date = as_date(APPLICATION_INQUIRY_DATE),
            coa_year = year(coa_date),
            description = DESCRIPTION,
            new_housing = classify_new_housing(DESCRIPTION,
                                               new_lot = str_detect(replace_na(APPLICATION_PURPOSE, ""), "Lot creation") |
                                                 replace_na(RESULTING_LOTS_BLOCKS_CREATED > 0, FALSE)),
            lon,
            lat) %>%
  distinct(coa_id, .keep_all = TRUE)

Kitchener_permits <- readxl::read_excel(file.path(PERMIT_DIR, "Kitchener", "Building_Permits_4737235360217390092.xlsx")) %>%
  filter(!str_detect(`Permit Type`, "Plumbing|Sign|Demolition|Tent|Mechanical|Electrical|Septic|Portables|zzRepeat|Other Building Approvals|Farm")) %>%
  transmute(key         = street_key(Foldername),
            applied     = as_date(`Application Date`),
            issued      = as_date(`Issue Date`),
            permit_type = `Permit Type`,
            units       = as.numeric(`Units Created`)) %>%
  filter(!is.na(issued))

Kitchener_coa <- link_coa_permits(Kitchener_coa, Kitchener_permits)

write_csv(Kitchener_coa, file.path(PERMIT_DIR, "Kitchener", "kitchener_coa_permit_link.csv"))

#### Hamilton ####

# Hamilton's open CoA data is severances ("Land Division") with a file year only
Hamilton_coa <- read_csv(file.path(PERMIT_DIR, "Hamilton", "hamilton_development_applications.csv"),
                         show_col_types = FALSE) %>%
  filter(FILE_TYPE == "Land Division") %>%
  transmute(coa_id   = FILE_NUM,
            key      = street_key(ADDRESS),
            coa_date = as_date(NA),
            coa_year = FILE_YEAR,
            description = DESCRIP,
            new_housing = classify_new_housing(DESCRIP),
            lon,
            lat) %>%
  distinct(coa_id, .keep_all = TRUE)

Hamilton_permits <- read_csv(file.path(PERMIT_DIR, "Hamilton", "hamilton.csv"), show_col_types = FALSE) %>%
  filter(!is.na(WORKCLASS),
         !str_detect(WORKCLASS, "Water|Sewer|Backwater|Backflow|Pool|Sign|Demol|Fire Retrofit|Repair|Replace")) %>%
  transmute(key         = street_key(ORIGINALAD),
            applied     = as_date(APPLIEDDAT),
            issued      = as_date(ISSUEDDATE),
            permit_type = WORKCLASS,
            units       = NA_real_) %>%
  filter(!is.na(issued))

Hamilton_coa <- link_coa_permits(Hamilton_coa, Hamilton_permits)

write_csv(Hamilton_coa, file.path(PERMIT_DIR, "Hamilton", "hamilton_coa_permit_link.csv"))

#### Guelph ####

Guelph_coa <- read_csv(file.path(PERMIT_DIR, "Guelph", "guelph_committee_of_adjustment.csv"), show_col_types = FALSE) %>%
  transmute(coa_id   = REFERENCEFILE,
            key      = street_key(address),
            coa_date = as_date(INDATE),
            coa_year = year(coa_date),
            description = FOLDERDESCRIPTION,
            new_housing = classify_new_housing(FOLDERDESCRIPTION, new_lot = WORKDESC %in% "NEW LOT"),
            lon,
            lat) %>%
  distinct(coa_id, .keep_all = TRUE)

# Guelph's permit table has no application date, so issue date is used
Guelph_permits <- read_csv(file.path(PERMIT_DIR, "Guelph", "guelph_building_permits.csv"), show_col_types = FALSE) %>%
  filter(str_detect(TYPE, "Building Permit|New Dwelling|Accessory|Additions|Deck|Basement|Two - Unit|ICI"),
         !str_detect(TYPE, "Sign|Pool|Backflow|Demolition|Mechanical|Plumbing|Woodstove|Designated|Special Categor")) %>%
  transmute(key         = street_key(ADDRESS),
            applied     = as_date(NA),
            issued      = as_date(DATEISSUED),
            permit_type = TYPE,
            units       = NA_real_) %>%
  filter(!is.na(issued))

Guelph_coa <- link_coa_permits(Guelph_coa, Guelph_permits)

write_csv(Guelph_coa, file.path(PERMIT_DIR, "Guelph", "guelph_coa_permit_link.csv"))

#### Brampton ####

Brampton_coa <- bind_rows(read_csv(file.path(PERMIT_DIR, "Brampton", "brampton_minor_variance.csv"),
                                   col_types = cols(.default = "c")),
                          read_csv(file.path(PERMIT_DIR, "Brampton", "brampton_consent.csv"),
                                   col_types = cols(.default = "c"))) %>%
  transmute(coa_id   = FILE_NUMBER,
            key      = street_key(LOCATION),
            coa_date = as_date(DATE_RECEIVED),
            coa_year = year(coa_date),
            description = str_squish(paste(replace_na(PROPOSAL_DESCRIPTION, ""), replace_na(DESCRIPTION, ""))),
            new_housing = classify_new_housing(description),
            lon      = as.numeric(lon),
            lat      = as.numeric(lat)) %>%
  distinct(coa_id, .keep_all = TRUE)

# Full permit history from R_Scripts/2.1_download_arcgis_permits.R; fields are text, dates in milliseconds
Brampton_permits <- read_sf(file.path(PERMIT_DIR, "Brampton", "brampton_permits.gpkg")) %>%
  st_drop_geometry() %>%
  filter(!str_detect(replace_na(WORKDESC, ""), "Demolition|Revision")) %>%
  transmute(key         = street_key(ADDRESS),
            applied     = arcgis_date(INDATE),
            issued      = arcgis_date(ISSUEDATE),
            permit_type = WORKDESC,
            units       = as.numeric(DWELLINGS)) %>%
  filter(!is.na(issued))

Brampton_coa <- link_coa_permits(Brampton_coa, Brampton_permits)

write_csv(Brampton_coa, file.path(PERMIT_DIR, "Brampton", "brampton_coa_permit_link.csv"))

#### Barrie ####

Barrie_coa <- bind_rows(read_csv(file.path(PERMIT_DIR, "Barrie", "barrie_minor_variance.csv"),
                                 col_types = cols(.default = "c")),
                        read_csv(file.path(PERMIT_DIR, "Barrie", "barrie_consent.csv"),
                                 col_types = cols(.default = "c"))) %>%
  transmute(coa_id   = RECORD_ID,
            key      = street_key(ADDR_FULL_LINE_BARRIE),
            coa_date = as_date(RECORD_OPEN_DATE),
            coa_year = year(coa_date),
            # most variances have no description; consents have a type
            description = NATURE_OF_RELIEF,
            new_housing = classify_new_housing(NATURE_OF_RELIEF, new_lot = CONSENT_TYPE %in% "New Lot"),
            lon      = as.numeric(lon),
            lat      = as.numeric(lat)) %>%
  distinct(coa_id, .keep_all = TRUE)

# Only permits still in "issued" status since 2018, so this undercounts construction
# From R_Scripts/2.1_download_arcgis_permits.R; Date_Status is text like "2018.07.19"
Barrie_permits <- read_sf(file.path(PERMIT_DIR, "Barrie", "barrie_permits.gpkg")) %>%
  st_drop_geometry() %>%
  filter(!str_detect(Sub_Type, "Sign|Pool|Plumbing|Demolition|Sewage|Retaining")) %>%
  transmute(key         = street_key(Full_Address),
            applied     = as_date(NA),
            issued      = as_date(Date_Status, format = "%Y.%m.%d"),
            permit_type = Sub_Type,
            units       = NA_real_) %>%
  filter(!is.na(issued))

Barrie_coa <- link_coa_permits(Barrie_coa, Barrie_permits)

write_csv(Barrie_coa, file.path(PERMIT_DIR, "Barrie", "barrie_coa_permit_link.csv"))

#### Mississauga ####

# CoA files from the eScribe agendas (2020 on). The date is the hearing, not the filing, so permits applied
# for between filing and hearing are missed. There are no descriptions, so new housing is unknown
Mississauga_coa <- read_csv(file.path(PERMIT_DIR, "Mississauga", "mississauga_coa_escribe.csv"),
                            col_types = cols(.default = "c")) %>%
  transmute(coa_id      = file,
            key,
            coa_date    = as_date(meeting_date),
            coa_year    = year(coa_date),
            description = NA_character_,
            new_housing = NA,
            lon         = as.numeric(lon),
            lat         = as.numeric(lat))

# Permits issued since 2018
Mississauga_permits <- read_csv(file.path(PERMIT_DIR, "Mississauga", "mississauga.csv"), show_col_types = FALSE) %>%
  filter(!str_detect(replace_na(SCOPE, ""), "SIGN|DEMOLITION|REVISION")) %>%
  transmute(key         = street_key(ADDRESS),
            applied     = as_date(APPLICATIO),
            issued      = as_date(ISSUE_DATE),
            permit_type = SCOPE,
            units       = as.numeric(RES_UNITS)) %>%
  filter(!is.na(issued))

Mississauga_coa <- link_coa_permits(Mississauga_coa, Mississauga_permits)

write_csv(Mississauga_coa, file.path(PERMIT_DIR, "Mississauga", "mississauga_coa_permit_link.csv"))

#### Windsor ####

# No permit data, but CoA files can be classified: descriptions come from the planning folder table,
# matched on property (gisid) and hearing (parent_folder_id)
Windsor_folders <- read_csv(file.path(PERMIT_DIR, "Windsor", "windsor_planning_folders.csv"),
                            col_types = cols(.default = "c")) %>%
  filter(application_type != "Committee of Adjustment Hearing Folder") %>%
  group_by(property_id, parent_folder_id) %>%
  summarise(description = paste(application_description, collapse = " | "),
            consent     = any(application_type == "Consent"),
            .groups     = "drop")

Windsor_coa <- read_csv(file.path(PERMIT_DIR, "Windsor", "windsor_committee_of_adjustment.csv"),
                        col_types = cols(.default = "c")) %>%
  left_join(Windsor_folders, by = c("gisid" = "property_id", "parent_folder_id")) %>%
  transmute(coa_id             = gisid,
            key                = street_key(primary_address),
            coa_date           = as_date(meeting_date),
            coa_year           = year(coa_date),
            description,
            new_housing        = classify_new_housing(description),
            construction_start = as_date(NA),
            lon                = as.numeric(lon),
            lat                = as.numeric(lat)) %>%
  distinct(coa_id, .keep_all = TRUE)

mean(!is.na(Windsor_coa$description))

write_csv(Windsor_coa, file.path(PERMIT_DIR, "Windsor", "windsor_coa_classified.csv"))

#### Brantford ####

# CoA files from the eScribe agendas (2019 on), with the staff recommendation as the description. Brantford's
# permit data only starts in late 2022, so files can be classified but not linked to construction
Brantford_coa <- read_csv(file.path(PERMIT_DIR, "Brantford", "brantford_coa_escribe.csv"),
                          col_types = cols(.default = "c")) %>%
  transmute(coa_id             = file,
            key,
            coa_date           = as_date(meeting_date),
            coa_year           = year(coa_date),
            description,
            new_housing        = classify_new_housing(description),
            construction_start = as_date(NA),
            lon                = as.numeric(lon),
            lat                = as.numeric(lat))

write_csv(Brantford_coa, file.path(PERMIT_DIR, "Brantford", "brantford_coa_classified.csv"))

#### Summary ####

# CoA files opened in the 5 years before the survey: how many addresses appear in the permit data at all,
# and how many had a construction permit by the survey and by now
Toronto_coa <- read_csv(file.path(PERMIT_DIR, "Toronto", "toronto_coa_permit_link.csv"),
                        col_types = cols(.default = "c")) %>%
  transmute(coa_id             = `REFERENCE_FILE#`,
            coa_date           = as_date(in_date),
            coa_year           = year(coa_date),
            address_in_permits = NA,
            new_housing        = classify_new_housing(DESCRIPTION),
            construction_start = as_date(construction_start))

coa_links <- list(Toronto   = Toronto_coa,
                  Brampton  = Brampton_coa,
                  Hamilton  = Hamilton_coa,
                  Kitchener = Kitchener_coa,
                  Guelph    = Guelph_coa,
                  Barrie    = Barrie_coa,
                  Mississauga = Mississauga_coa,
                  Brantford = Brantford_coa %>%
                    mutate(address_in_permits = NA),
                  Windsor   = Windsor_coa %>%
                    mutate(address_in_permits = NA))

link_summary <- list()
for (city in names(coa_links)) {
  pre_survey <- coa_links[[city]] %>%
    filter(ifelse(is.na(coa_date), coa_year %in% 2017:2021,
                  coa_date >= SURVEY_DATE - years(5) & coa_date < SURVEY_DATE))
  link_summary[[city]] <- tibble(City                   = city,
                                 `CoA files`            = nrow(pre_survey),
                                 `Address in permits`   = mean(pre_survey$address_in_permits),
                                 `Permit by survey`     = mean(replace_na(pre_survey$construction_start < SURVEY_DATE, FALSE)),
                                 `Permit by now`        = mean(!is.na(pre_survey$construction_start)),
                                 `Classified`           = mean(!is.na(pre_survey$new_housing)),
                                 `New housing`          = mean(pre_survey$new_housing, na.rm = TRUE),
                                 `New housing, permit by survey` = mean(replace_na(pre_survey$construction_start[pre_survey$new_housing %in% TRUE] < SURVEY_DATE, FALSE)))
}
link_summary <- bind_rows(link_summary)

link_summary

write_csv(link_summary, "Tables/coa_permit_links.csv")
