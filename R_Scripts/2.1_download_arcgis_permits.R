# Downloads building permits from the open ArcGIS services of Brampton, Cambridge,
# Waterloo, Barrie and Brantford and saves each city's permits as a GeoPackage in
# Data/Building_permit_data/<City>/.
# The services return at most 1,000 (Waterloo, Cambridge: 2,000) records per request, so the
# records are requested in pages ordered by OBJECTID.
# Barrie's layer only holds permits currently in "issued" status since 2018 (closed permits
# drop off), and Brantford's only starts in late 2022, after the OPES survey.
library(sf)
library(dplyr)
library(here)

download_arcgis_layer<-function(layer_url, where="1=1", page_size=1000) {
  pages<-list()
  offset<-0
  repeat {
    url<-paste0(layer_url, "/query?",
                "where=", URLencode(where, reserved=TRUE),
                "&outFields=*&outSR=4326&orderByFields=OBJECTID",
                "&resultOffset=", offset, "&resultRecordCount=", page_size,
                "&f=geojson")
    page<-tryCatch(read_sf(url, quiet=TRUE), error=function(e) NULL)
    # Retry once if the server times out
    if (is.null(page)) { Sys.sleep(5); page<-read_sf(url, quiet=TRUE) }
    if (nrow(page)==0) break
    # A field that is empty on every record of a page is read as a different type, so
    # every field is kept as text; dates stay as milliseconds since 1970
    page<-mutate(page, across(-all_of(attr(page, "sf_column")), as.character))
    pages[[length(pages)+1]]<-page
    offset<-offset+nrow(page)
    message(basename(dirname(dirname(layer_url))), ": ", offset, " records")
    if (nrow(page)<page_size) break
  }
  bind_rows(pages)
}

permit_layers<-list(
  Brampton="https://maps1.brampton.ca/arcgis/rest/services/BuildingPermit/Building_Permits/MapServer/0",
  Cambridge="https://services5.arcgis.com/LTaPSxJTf948f8sm/arcgis/rest/services/Building%20Permits/FeatureServer/0",
  Waterloo="https://services.arcgis.com/ZpeBVw5o1kjit7LT/arcgis/rest/services/City_of_Waterloo_Building_Permits/FeatureServer/0",
  Barrie="https://gispublic.barrie.ca/arcgis/rest/services/Open_Data/APLI/MapServer/1",
  Brantford="https://services.arcgis.com/aji2lCmjXt0KpGzI/arcgis/rest/services/City_of_Brantford_Building_Permits_view/FeatureServer/0")

# Cities can be named on the command line to download only those
cities<-commandArgs(TRUE)
if (length(cities)==0) cities<-names(permit_layers)
for (city in cities) {
  permits<-download_arcgis_layer(permit_layers[[city]])
  dir.create(here("Data/Building_permit_data", city), showWarnings=FALSE)
  write_sf(permits, here("Data/Building_permit_data", city, paste0(tolower(city), "_permits.gpkg")), delete_dsn=TRUE)
}
