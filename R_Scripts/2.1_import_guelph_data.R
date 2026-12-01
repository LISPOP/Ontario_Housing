#### Guelph Permit and Development Application Data ####

# Guelph doesn't list these on an open data page, but they are public layers on the city's ArcGIS server
source("R_Scripts/0_Functions.R")
# read_arcgis_layer(), arcgis_date() and add_lon_lat() are in 0_Functions.R

GUELPH_GIS <- "https://gismaps.guelph.ca/hosting/rest/services"
GUELPH_DIR <- "Data/Building_permit_data/Guelph"

#### Building Permits ####

# Table with no geometry: address, file number, type, status, issue and close date, description.
# In late 2026 the city renamed the fields (FileNumber, DateIssued, ...), made the dates real dates and broke
# count and geojson queries on this layer, so it is paged as json. The original upper-case names are kept and
# dates are written as ISO dates.
# As of December 1, 2026 the server also stopped returning Description, so a fresh download has no descriptions.
# The committed guelph_building_permits.csv is the complete November 27, 2026 download (see Guelph/README.md);
# only re-run this section if you accept losing the descriptions
Guelph_permits <- read_arcgis_table(paste0(GUELPH_GIS, "/OpenData/OpenData1/FeatureServer/39"),
                                    page_size = 2000,
                                    order_by  = "OBJECTID_1")

if (!"Description" %in% names(Guelph_permits)) Guelph_permits$Description <- NA_character_

Guelph_permits <- Guelph_permits %>%
  transmute(OBJECTID_1,
            FILENUMBER  = FileNumber,
            ADDRESS,
            TYPE        = Type,
            STATUS      = Status,
            DATEISSUED  = arcgis_date(DateIssued),
            DATECLOSED  = arcgis_date(DateClosed),
            DESCRIPTION = Description)

nrow(Guelph_permits)
n_distinct(Guelph_permits$OBJECTID_1)

write_csv(Guelph_permits, file.path(GUELPH_DIR, "guelph_building_permits.csv"))

#### Development Applications ####

# Site plans, pre-consultations and OPA/ZBA files, with date received (INDATE)
Guelph_development <- read_arcgis_layer(paste0(GUELPH_GIS, "/OpenData/OpenData1/FeatureServer/27")) %>%
  add_lon_lat() %>%
  mutate(INDATE = arcgis_date(INDATE))

count(Guelph_development, FOLDERDESC)

write_csv(Guelph_development, file.path(GUELPH_DIR, "guelph_development_applications.csv"))

# Currently active OPA/ZBA and subdivision files shown on the city's development map
Guelph_active_development <- read_arcgis_layer(paste0(GUELPH_GIS, "/External/ActiveDevelopmentApplications/FeatureServer/0")) %>%
  add_lon_lat() %>%
  mutate(INDATE = arcgis_date(INDATE))

nrow(Guelph_active_development)

write_csv(Guelph_active_development, file.path(GUELPH_DIR, "guelph_active_development_map.csv"))

#### Committee of Adjustment ####

# Minor variances and consents, with date received (INDATE) and decision date (FINALDATE)
Guelph_coa <- read_arcgis_layer(paste0(GUELPH_GIS, "/External/CommitteeOfAdjustment/FeatureServer/0")) %>%
  add_lon_lat() %>%
  mutate(INDATE    = arcgis_date(INDATE),
         FINALDATE = arcgis_date(FINALDATE))

count(Guelph_coa, FOLDERDESC)

write_csv(Guelph_coa, file.path(GUELPH_DIR, "guelph_committee_of_adjustment.csv"))
