# Downloads the City of Ottawa's Official Plan transect policy areas ("Transect Policy Areas",
# https://open.ottawa.ca/datasets/ottawa::transect-policy-areas) and saves them as a
# GeoPackage. Ottawa is outside the Greater Golden Horseshoe, so it has no provincial built
# boundary; the transects stand in for it (see sub-section 2a of the permit summary).
library(sf)
library(here)

transect_url<-paste0("https://maps.ottawa.ca/arcgis/rest/services/Planning/MapServer/279/query?",
                     "where=1%3D1&outFields=OBJECTID,TRANSECT_EN,TRANSECT_FR&outSR=4326&f=geojson")
# The service returns mixed 2D/3D shapes and one invalid polygon; drop the heights and repair it
transects<-suppressWarnings(read_sf(transect_url)) |>
  st_zm(drop=TRUE) |>
  st_make_valid()
write_sf(transects, here("Data/Building_permit_data/Ottawa/Ottawa_Transect_Policy_Areas.gpkg"), delete_dsn=TRUE)
