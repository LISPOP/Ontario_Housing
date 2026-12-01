#### Toronto Planning Applications, CoA Files and Active Permits ####

# Downloads from the City of Toronto open data portal (CKAN datastore dumps) into Data/Building_permit_data/Toronto/.
# The cleared (completed) permits file is already in the repo; active permits are needed as well, since permits
# that are still open never appear in the cleared file.
# Run before R_Scripts/2.1_import_planning_applications.R, which geocodes the CoA files with the address points
source("R_Scripts/0_Functions.R")

TORONTO_DIR <- "Data/Building_permit_data/Toronto"
CKAN        <- "https://ckan0.cf.opendata.inter.prod-toronto.ca/datastore/dump"

TORONTO_FILES <- tribble(
  ~file,                                ~resource,
  # Community Planning applications since 2008 (OPA/ZBA = "OZ", site plan, subdivision, condo, part lot)
  "toronto_development_applications.csv", "8907d8ed-c515-4ce9-b674-9f8c6eefcf0d",
  # Committee of Adjustment applications, open and closed since 2017
  "toronto_coa_active.csv",              "51fd09cd-99d6-430a-9d42-c24a937b0cb0",
  "toronto_coa_closed_since_2017.csv",   "9c97254e-5460-4799-896f-c7823413c81c",
  # Building permits that are not yet cleared
  "toronto_active_building_permits.csv", "6d0229af-bc54-46de-9c2b-26759b01dd05")

for (i in seq_len(nrow(TORONTO_FILES))) {
  download.file(paste0(CKAN, "/", TORONTO_FILES$resource[i]),
                file.path(TORONTO_DIR, TORONTO_FILES$file[i]),
                mode = "wb")
}

# Address points (full address + point only). Too large for GitHub, so it is git-ignored and downloaded here
download.file(paste0(CKAN, "/0b3756af-9caf-4f0f-ac28-9c6617adede4?fields=ADDRESS_FULL,geometry&format=csv"),
              file.path(TORONTO_DIR, "toronto_address_points.csv"),
              mode = "wb")
