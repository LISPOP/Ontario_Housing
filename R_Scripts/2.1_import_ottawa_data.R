#### Ottawa Development Application Data ####

# Ottawa's permit spreadsheets only have issue dates. Planning applications subject to public
# consultation (OPA, ZBA, site plan, subdivision) have application dates on the city's ArcGIS server
source("R_Scripts/0_Functions.R")

OTTAWA_GIS <- "https://maps.ottawa.ca/arcgis/rest/services"
OTTAWA_DIR <- "Data/Building_permit_data/Ottawa"

#### Development Applications ####

Ottawa_development <- read_arcgis_layer(paste0(OTTAWA_GIS, "/Development_Applications/MapServer/0")) %>%
  st_drop_geometry() %>%
  mutate(across(c(APPLICATION_TYPE_EN, APPLICATION_TYPE_FR), str_squish),
         APPLICATION_DATE           = arcgis_date(APPLICATION_DATE),
         OBJECT_CURRENT_STATUS_DATE = arcgis_date(OBJECT_CURRENT_STATUS_DATE))

nrow(Ottawa_development)
n_distinct(Ottawa_development$APPLICATION_NUMBER)
count(Ottawa_development, APPLICATION_TYPE_EN, sort = TRUE)
count(Ottawa_development, year = year(APPLICATION_DATE))

write_csv(Ottawa_development, file.path(OTTAWA_DIR, "ottawa_development_applications.csv"))
