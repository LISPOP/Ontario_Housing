#### Planning Application Data for the Notice Design ####

# Notice-bearing planning applications (rezonings, OPAs, Committee of Adjustment) for every city with a
# public layer that keeps closed files from before the May 2022 survey. Toronto, Ottawa and Guelph are
# downloaded in their own scripts; this adds the other cities and geocodes Toronto's CoA files
source("R_Scripts/0_Functions.R")
# read_arcgis_layer(), arcgis_date(), add_lon_lat() and address_key() are in 0_Functions.R

PERMIT_DIR <- "Data/Building_permit_data"

LONDON_ACTIVE   <- "https://maps.london.ca/server/rest/services/Planning_Application_Sites/MapServer"
LONDON_ARCHIVED <- "https://maps.london.ca/server/rest/services/DevelopmentApplications_ArchivedSites/MapServer"
BRAMPTON_GIS    <- "https://services3.arcgis.com/rl7ACuZkiFsmDA2g/ArcGIS/rest/services/Planning_Land_Use_Development/FeatureServer"
BARRIE_GIS      <- "https://gispublic.barrie.ca/arcgis/rest/services"

PLANNING_LAYERS <- tribble(
  ~city,       ~layer,                    ~url,
  "Brampton",  "opa_zba_subdivision",     paste0(BRAMPTON_GIS, "/9"),
  "Brampton",  "minor_variance",          paste0(BRAMPTON_GIS, "/8"),
  "Brampton",  "consent",                 paste0(BRAMPTON_GIS, "/5"),
  "Hamilton",  "development_applications", "https://services.arcgis.com/rYz782eMbySr2srL/arcgis/rest/services/Development_Applications/FeatureServer/2",
  "London",    "zoning_active",           paste0(LONDON_ACTIVE, "/30"),
  "London",    "opa_zoning_active",       paste0(LONDON_ACTIVE, "/31"),
  "London",    "opa_active",              paste0(LONDON_ACTIVE, "/32"),
  "London",    "minor_variance_active",   paste0(LONDON_ACTIVE, "/33"),
  "London",    "consent_active",          paste0(LONDON_ACTIVE, "/34"),
  "London",    "zoning_archived",         paste0(LONDON_ARCHIVED, "/21"),
  "London",    "opa_zoning_archived",     paste0(LONDON_ARCHIVED, "/19"),
  "London",    "opa_archived",            paste0(LONDON_ARCHIVED, "/18"),
  "London",    "minor_variance_archived", paste0(LONDON_ARCHIVED, "/17"),
  "London",    "consent_archived",        paste0(LONDON_ARCHIVED, "/16"),
  "Vaughan",   "development_active",      "https://services2.arcgis.com/9LnN9037wYhPG904/arcgis/rest/services/Active_Development_Applications_view/FeatureServer/0",
  "Vaughan",   "development_closed",      "https://services2.arcgis.com/9LnN9037wYhPG904/arcgis/rest/services/Closed_Development__view/FeatureServer/0",
  "Kitchener", "committee_of_adjustment", "https://services1.arcgis.com/qAo1OsXi67t7XgmS/arcgis/rest/services/Committee_Of_Adjustment/FeatureServer/0",
  "Windsor",   "committee_of_adjustment", "https://mappmycity.ca/arcgis/rest/services/open_data_services/planningdevelopment/MapServer/17",
  "Barrie",    "planning_applications",   paste0(BARRIE_GIS, "/Open_Data/Planning/MapServer/4"),
  "Barrie",    "minor_variance",          paste0(BARRIE_GIS, "/Public/PlanningDevelopment_SM_Dynamic/MapServer/7"),
  "Barrie",    "consent",                 paste0(BARRIE_GIS, "/Public/PlanningDevelopment_SM_Dynamic/MapServer/6"))

#### Download ArcGIS Layers ####

for (i in seq_len(nrow(PLANNING_LAYERS))) {
  city  <- PLANNING_LAYERS$city[i]
  layer <- PLANNING_LAYERS$layer[i]

  # Some layers (e.g. London's active consents) are empty
  n <- fromJSON(paste0(PLANNING_LAYERS$url[i], "/query?where=1%3D1&returnCountOnly=true&f=json"))$count
  if (n == 0) {
    cat(city, layer, "empty, skipped\n")
    next
  }

  applications <- read_arcgis_layer(PLANNING_LAYERS$url[i]) %>%
    add_lon_lat()

  # London's joined layers prefix every field with its table name
  names(applications) <- str_remove(names(applications), "^.*\\.")
  applications <- applications[, !duplicated(names(applications))]

  # ArcGIS dates come through as milliseconds since 1970
  date_cols <- names(applications)[str_detect(names(applications), regex("date|dte", ignore_case = TRUE)) &
                                     map_lgl(applications, is.numeric)]
  applications <- applications %>%
    mutate(across(all_of(date_cols), arcgis_date))

  out_dir <- file.path(PERMIT_DIR, city)
  dir.create(out_dir, showWarnings = FALSE)
  write_csv(applications, file.path(out_dir, paste0(str_to_lower(city), "_", layer, ".csv")))

  cat(city, layer, nrow(applications), "rows\n")
}

#### Geocode Toronto Committee of Adjustment ####

# CoA files only have street addresses, so match them to the city's address points
Toronto_address_points <- read_csv(file.path(PERMIT_DIR, "Toronto", "toronto_address_points.csv"), col_types = "cc") %>%
  mutate(lon = as.numeric(str_extract(geometry, "(?<=\\[)-?[0-9.]+")),
         lat = as.numeric(str_extract(geometry, "-?[0-9.]+(?=\\])")),
         key = str_to_upper(ADDRESS_FULL)) %>%
  filter(!is.na(lon)) %>%
  distinct(key, .keep_all = TRUE) %>%
  select(key, lon, lat)

Toronto_coa <- bind_rows(read_csv(file.path(PERMIT_DIR, "Toronto", "toronto_coa_active.csv"),
                                  col_types = cols(.default = "c")) %>%
                           mutate(file = "active"),
                         read_csv(file.path(PERMIT_DIR, "Toronto", "toronto_coa_closed_since_2017.csv"),
                                  col_types = cols(.default = "c")) %>%
                           mutate(file = "closed")) %>%
  distinct(`REFERENCE_FILE#`, .keep_all = TRUE) %>%
  mutate(key         = address_key(STREET_NUM, STREET_NAME, STREET_TYPE, STREET_DIRECTION),
         in_date     = as_date(IN_DATE),
         hearing_date = as_date(HEARING_DATE)) %>%
  left_join(Toronto_address_points, by = "key")

nrow(Toronto_coa)
mean(!is.na(Toronto_coa$lon))

write_csv(Toronto_coa, file.path(PERMIT_DIR, "Toronto", "toronto_coa_geocoded.csv"))

#### Windsor Application Descriptions ####

# Windsor's CoA layer has no description. The planning folder table has one per application, keyed by
# property (gisid = property_id) and hearing (parent_folder_id)
Windsor_folders <- read_arcgis_table("https://mappmycity.ca/arcgis/rest/services/open_data_services/planningdevelopment/MapServer/16")

count(Windsor_folders, application_type)

write_csv(Windsor_folders, file.path(PERMIT_DIR, "Windsor", "windsor_planning_folders.csv"))
