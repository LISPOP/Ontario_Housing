# Downloads the City of Burlington's address points ("Address Points",
# https://navburl-burlington.opendata.arcgis.com/datasets/d923cecae518430da70f9a29a0ea9b4d_0)
# and saves them as a GeoPackage. Burlington's permits come from monthly PDF reports
# (R_Scripts/2.1_parse_burlington_permits.py) with a street address but no coordinates, so
# they are placed by matching the address to these points.
# The service returns at most 1,000 records per request, so they are requested in pages.
library(sf)
library(dplyr)
library(here)

layer_url<-"https://mapping.burlington.ca/arcgisweb/rest/services/COB/AddressPoints/MapServer/0"
pages<-list()
offset<-0
repeat {
  url<-paste0(layer_url, "/query?where=1%3D1",
              "&outFields=OBJECTID,HOUSENUM,STREET,STRTYPE,STRDIR,UNITTYPE,UNIT,ADDRESS,PROPSTATUSDESC",
              "&outSR=4326&orderByFields=OBJECTID&resultOffset=", offset, "&resultRecordCount=1000&f=geojson")
  page<-tryCatch(read_sf(url, quiet=TRUE), error=function(e) NULL)
  # Retry once if the server times out
  if (is.null(page)) { Sys.sleep(5); page<-read_sf(url, quiet=TRUE) }
  if (nrow(page)==0) break
  page<-mutate(page, across(-all_of(attr(page, "sf_column")), as.character))
  pages[[length(pages)+1]]<-page
  offset<-offset+nrow(page)
  message("Burlington address points: ", offset)
  if (nrow(page)<1000) break
}
write_sf(bind_rows(pages), here("Data/Building_permit_data/Burlington/Burlington_Address_Points.gpkg"), delete_dsn=TRUE)
