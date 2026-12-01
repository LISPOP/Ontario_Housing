#### Unit Counts for Notices ####

# Proposed units for each notice-bearing application, so Z can be measured as intensity. Rezonings use the
# city's own unit field where it has one (Mississauga, Barrie), otherwise the number in the description.
# CoA files use units on linked permits (Toronto, Brampton, Kitchener, Mississauga) and the description.
# Ottawa's and London's layers have no descriptions, so their units are missing
# Run after R_Scripts/3_toronto_notice_power.R and R_Scripts/3_coa_permit_links.R
source("R_Scripts/0_Functions.R")
# extract_units() is in 0_Functions.R

PERMIT_DIR  <- "Data/Building_permit_data"
SURVEY_DATE <- as_date("2022-05-18")

read_planning <- function(file) {
  applications <- read_csv(file.path(PERMIT_DIR, file), col_types = cols(.default = "c"))
  return(applications)
}

#### Rezonings ####

Rezoning_units <- bind_rows(
  read_planning("Toronto/toronto_rezoning_permit_link.csv") %>%
    transmute(city           = "Toronto",
              app_id         = `APPLICATION#`,
              date           = as_date(date_submitted),
              units_proposed = extract_units(description),
              # 0 from the link script means no permit units recorded yet
              units_permits  = na_if(as.numeric(units_created), 0)),
  read_planning("Mississauga/mississauga_rezoning_applications.csv") %>%
    transmute(city           = "Mississauga",
              app_id         = APP_FILE_NO,
              date           = as_date(APPLICATION_DATE),
              units_proposed = as.numeric(TOTAL_RES_UNITS)),
  read_planning("Barrie/barrie_planning_applications.csv") %>%
    filter(Application_Type %in% c("RE-ZONING", "OPA", "DRAFT PLAN SUBDIVISION")) %>%
    transmute(city           = "Barrie",
              app_id         = File_No,
              date           = as_date(Date_Application_Received),
              units_proposed = coalesce(as.numeric(Total_Residential_Units), extract_units(Description_Proposal))),
  read_planning("Brampton/brampton_opa_zba_subdivision.csv") %>%
    transmute(city           = "Brampton",
              app_id         = FILE_NUMBER,
              date           = as_date(DATE_RECEIVED),
              units_proposed = extract_units(paste(PROPOSAL_DESCRIPTION, DESCRIPTION))),
  bind_rows(read_planning("Vaughan/vaughan_development_active.csv"),
            read_planning("Vaughan/vaughan_development_closed.csv")) %>%
    filter(AppTpe %in% c("DZBA", "DOPA")) %>%
    transmute(city           = "Vaughan",
              app_id         = FileNum,
              date           = as_date(RcvdDte),
              units_proposed = extract_units(paste(AppDesc, Description))),
  read_planning("Hamilton/hamilton_development_applications.csv") %>%
    filter(FILE_TYPE %in% c("Zoning Amendment", "Official Plan Amendment", "Subdivision")) %>%
    transmute(city           = "Hamilton",
              app_id         = FILE_NUM,
              date           = make_date(as.numeric(FILE_YEAR), 7, 1),
              units_proposed = extract_units(DESCRIP))) %>%
  mutate(notice = "Rezoning") %>%
  distinct(city, app_id, .keep_all = TRUE)

# Check: where Toronto has both, do description units match the units on the permits?
Rezoning_units %>%
  filter(city == "Toronto", !is.na(units_proposed), !is.na(units_permits)) %>%
  summarise(n           = n(),
            # permits can net out demolished units, so floor at zero before logging
            correlation = cor(log1p(pmax(units_proposed, 0)), log1p(pmax(units_permits, 0))),
            within_25   = mean(abs(units_permits - units_proposed) <= 0.25 * units_proposed))

#### Committee of Adjustment ####

coa_files <- c(Toronto     = "Toronto/toronto_coa_permit_link.csv",
               Brampton    = "Brampton/brampton_coa_permit_link.csv",
               Hamilton    = "Hamilton/hamilton_coa_permit_link.csv",
               Kitchener   = "Kitchener/kitchener_coa_permit_link.csv",
               Guelph      = "Guelph/guelph_coa_permit_link.csv",
               Barrie      = "Barrie/barrie_coa_permit_link.csv",
               Windsor     = "Windsor/windsor_coa_classified.csv",
               Mississauga = "Mississauga/mississauga_coa_permit_link.csv",
               Brantford   = "Brantford/brantford_coa_classified.csv")

coa_units <- list()
for (city in names(coa_files)) {
  coa <- read_planning(coa_files[[city]])
  # Toronto's link file keeps the city's own column names
  if (city == "Toronto") {
    coa <- coa %>%
      transmute(coa_id      = `REFERENCE_FILE#`,
                coa_date    = in_date,
                description = DESCRIPTION,
                new_housing = classify_new_housing(DESCRIPTION),
                units_permits)
  }
  coa_units[[city]] <- coa %>%
    transmute(city           = city,
              app_id         = coa_id,
              date           = as_date(coa_date),
              new_housing    = as.logical(new_housing),
              units_proposed = extract_units(description),
              units_permits  = na_if(as.numeric(if ("units_permits" %in% names(coa)) units_permits else NA), 0))
}
Coa_units <- bind_rows(coa_units) %>%
  mutate(notice = "CoA")

#### Save ####

Notice_units <- bind_rows(Rezoning_units, Coa_units) %>%
  mutate(units = coalesce(units_proposed, units_permits))

write_csv(Notice_units, file.path(PERMIT_DIR, "notice_units.csv"))

# Coverage for notices filed in the 5 years before the survey
unit_summary <- Notice_units %>%
  filter(date >= SURVEY_DATE - years(5),
         date < SURVEY_DATE,
         notice == "Rezoning" | new_housing %in% TRUE) %>%
  group_by(notice = ifelse(notice == "CoA", "CoA new housing", notice), city) %>%
  summarise(Applications     = n(),
            `Units known`    = mean(!is.na(units)),
            `Median units`   = median(units, na.rm = TRUE),
            `Total units`    = sum(units, na.rm = TRUE),
            .groups          = "drop")

unit_summary

write_csv(unit_summary, "Tables/notice_units.csv")
