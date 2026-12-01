#### LOAD PACKAGES ####

pacman::p_load(tidyverse,
               jsonlite,
               estimatr,
               sf,
               sjlabelled,
               PracTools,
               haven,
               modelsummary,
               marginaleffects,
               spatialreg,
               lme4,
               gt,
               careless,
               webshot2,
               gtsummary,
               janitor,
               cobalt,
               tmap,
               spdep,
               tigris,
               rmapshaper,
               jtools)


#### GRAPH REGRESSION MODELS ####

graph_regression <- function(models, graphname,
                             columns =  c("Experimental_GroupIndividual", "Experimental_GroupCommunity", "Experimental_GroupNational"),
                             Treatments = c("Individual \n Benefits", "Community \n Benefits", "National \n Benefits")){
 
  Treatments <- rep(Treatments, times = 2)
  r_controls <- tidy(models[[1]]) %>% 
    mutate(Controls = "Controls")
  
  r_no_controls <- tidy(models[[2]]) %>% 
    mutate(Controls = "No Controls")
  
  r <- rbind(r_controls, r_no_controls)
 plot <- r %>% 
    filter(term %in% columns) %>% 
    mutate(term = Treatments) %>% 
  ggplot( aes(x = estimate, y = term, xmin = conf.low, xmax = conf.high, col = Controls)) +
    geom_point(position = position_dodge(width = 0.5)) + 
    geom_linerange(position = position_dodge(width = 0.5)) +
    geom_vline(xintercept = 0, col = "grey", lty = 4) + 
    theme_bw() + 
    scale_colour_manual(values = c("black", "grey")) + 
    guides(fill = guide_legend(reverse = TRUE),
          color = guide_legend(reverse = TRUE)) +
    labs(y = NULL, x = NULL) + xlim(c(-0.1, 0.1)) + 
    theme(legend.position = "bottom",
          text = element_text(size = 12))
 
 ggsave(paste0("plots/", graphname, ".png"), plot, height = 3, width = 10)
 
 plot
}


#### ARCGIS DOWNLOADS ####

# ArcGIS caps rows per query, so page through the layer with resultOffset. `where` filters on the server.
# format() matters: paste0() writes 100000 as "1e+05", which the server ignores
read_arcgis_layer <- function(layer_url, page_size = 1000, where = "1=1") {
  where <- URLencode(where, reserved = TRUE)
  n <- fromJSON(paste0(layer_url, "/query?where=", where, "&returnCountOnly=true&f=json"))$count
  pages <- list()
  for (offset in seq(0, n - 1, by = page_size)) {
    query_url <- paste0(layer_url,
                        "/query?where=", where, "&outFields=*&outSR=4326&f=geojson",
                        "&resultOffset=", format(offset, scientific = FALSE),
                        "&resultRecordCount=", page_size)
    pages[[length(pages) + 1]] <- read_sf(query_url)
  }
  # Pages can disagree on column types (an all-missing column reads as text), so bind as text and re-guess
  for (j in seq_along(pages)) {
    pages[[j]] <- pages[[j]] %>%
      mutate(across(!any_of("geometry"), as.character))
  }
  layer <- bind_rows(pages)
  layer_attributes <- type_convert(st_drop_geometry(layer), col_types = cols())
  layer[names(layer_attributes)] <- layer_attributes
  return(layer)
}

# Tables without geometry come back empty as geojson, so page through them as plain json.
# Pages until the server stops flagging more records: some servers (Guelph's permits, from late 2026)
# fail on count queries. order_by keeps the pages stable
read_arcgis_table <- function(layer_url, page_size = 1000, order_by = NULL) {
  pages  <- list()
  offset <- 0
  repeat {
    query_url <- paste0(layer_url,
                        "/query?where=1%3D1&outFields=*&f=json",
                        if (is.null(order_by)) "" else paste0("&orderByFields=", order_by),
                        "&resultOffset=", format(offset, scientific = FALSE),
                        "&resultRecordCount=", page_size)
    # Guelph's server returns intermittent HTTP 500 errors and timeouts, so retry a page before giving up
    options(timeout = 300)
    for (try in 1:8) {
      response <- tryCatch(fromJSON(query_url), error = function(e) list(error = conditionMessage(e)))
      if (is.null(response$error)) break
      Sys.sleep(20)
    }
    if (!is.null(response$error)) stop("ArcGIS query failed: ", query_url)
    page     <- response$features$attributes
    if (is.null(page) || nrow(page) == 0) break
    pages[[length(pages) + 1]] <- page %>%
      mutate(across(everything(), as.character))
    offset <- offset + nrow(page)
    if (!isTRUE(response$exceededTransferLimit)) break
  }
  table <- bind_rows(pages) %>%
    type_convert(col_types = cols())
  return(table)
}

# ArcGIS stores dates as milliseconds since 1970
arcgis_date <- function(x) {
  return(as_date(as_datetime(as.numeric(x) / 1000)))
}

# Point (or point inside the polygon) as lon/lat columns so the csv can be mapped
# Records with empty geometry get missing lon/lat
add_lon_lat <- function(layer) {
  points <- layer %>%
    st_geometry() %>%
    st_make_valid() %>%
    st_point_on_surface()
  empty  <- st_is_empty(points)
  coords <- matrix(NA_real_, nrow = length(points), ncol = 2)
  coords[!empty, ] <- st_coordinates(points[!empty])[, 1:2]
  layer <- layer %>%
    st_drop_geometry() %>%
    mutate(lon = coords[, 1],
           lat = coords[, 2])
  return(layer)
}


#### ADDRESS MATCHING ####

# Upper-case "number name type direction" key shared by permits, applications and address points
address_key <- function(num, name, type, direction) {
  key <- str_to_upper(str_squish(paste(num, name, replace_na(type, ""), replace_na(direction, ""))))
  return(key)
}

# Cities write addresses differently ("350 KING E", "350 King Street East", "350 King St E, Brampton, ON"),
# so key on house number + street name + direction and drop a trailing street type
STREET_TYPES <- c("STREET", "ST", "ROAD", "RD", "AVENUE", "AVE", "AV", "DRIVE", "DR", "CRESCENT", "CRES", "CRT",
                  "COURT", "CT", "BOULEVARD", "BLVD", "PLACE", "PL", "LANE", "LN", "WAY", "TRAIL", "TRL",
                  "CIRCLE", "CIR", "TERRACE", "TERR", "TER", "PARKWAY", "PKWY", "PKY", "HIGHWAY", "HWY",
                  "SQUARE", "SQ", "GATE", "GT", "GROVE", "GRV", "HEIGHTS", "HTS", "LINE", "CIRCUIT", "CRCT")

street_key <- function(address) {
  address   <- str_squish(str_replace_all(str_remove(str_to_upper(address), ",.*$"), "[^A-Z0-9 -]", " "))
  number    <- str_extract(address, "^\\d+")
  street    <- str_remove(address, "^[0-9A-Z-]*\\d[0-9A-Z-]*\\s*")
  direction <- str_match(street, "\\s(NORTH|SOUTH|EAST|WEST|N|S|E|W)$")[, 2]
  street    <- str_remove(street, "\\s(NORTH|SOUTH|EAST|WEST|N|S|E|W)$")
  street    <- str_remove(street, paste0("\\s(", paste(STREET_TYPES, collapse = "|"), ")$"))
  key <- str_squish(paste(number, street, replace_na(str_sub(direction, 1, 1), "")))
  key <- ifelse(is.na(number), NA, key)
  return(key)
}


#### COMMITTEE OF ADJUSTMENT CLASSIFICATION ####

# A CoA file is "new housing" if it creates a lot, builds a new residential building (including a replacement
# house, to match Toronto's "New R Building" work type) or adds a unit (second unit, garden suite, conversion).
# Additions, decks, garages, parking, signs and commercial uses are not. Validated against Toronto's work type
# lookaheads stop "detached garage" and "home occupation" counting as dwellings
DWELLING_WORDS <- "(single[- ]?(family|detached|unit)|semi|detached(?! (garage|accessory|shed|structure|carport|building))|dwelling|(?<!pool )house|home(?! (occupation|office|business|based))|townhouse|townhome|row ?house|(du|tri|four|five|six|eight|multi)[- ]?plex|apartment|multi-residential|residential (building|development)|residence)"

NEW_HOUSING_PATTERNS <- c(
  # lot creation
  "creat\\w* (a |one |two |three |four |\\d+ )?(new |additional |separate )?(residential |building |buildable )?(lots?|parcels?)",
  "new (building |residential )?lots?",
  "sever\\w*",
  "future (dwelling|house|residential|home)",
  "convey\\w* (of )?(a |an )?(vacant )?(residential|building) (parcel|lot)",
  # new residential buildings
  paste0("(construct|erect|build|propos|develop|permit)\\w* (of )?(a |an |two |three |four |\\d+ )?(new )?([^ ]+ ){0,3}", DWELLING_WORDS),
  paste0("new ([^ ]+ ){0,3}", DWELLING_WORDS),
  paste0("creat\\w* (of )?(a |an |\\d+ )?(new )?([^ ]+ ){0,2}", DWELLING_WORDS),
  "replacement (dwelling|house)",
  # added units
  "additional (residential |dwelling )?units?",
  "\\b(ardu|adu|aru)s?\\b",
  "accessory (apartment|dwelling unit|residential unit)",
  "second(ary)? (dwelling |residential )?(unit|suite)",
  "(garden|laneway|coach) (suite|house|home)",
  "basement (apartment|unit|dwelling)",
  "(two|three|four|2|3|4)[- ]unit",
  "convert\\w* .{0,80}\\b(into|to) (a |an )?([^ ]+ ){0,3}(duplex|triplex|fourplex|multiplex|apartments?|secondary suites?|(\\d+|two|three|four|five|six)[- ](dwelling |residential )?units?)",
  "(dwelling|residential) units",
  # in Brampton these side-yard variances are almost always for a basement second unit
  "below[- ]grade entrance")

# Consents that move or encumber land without creating a lot
# word boundaries matter: "please note" contains "lease"
NOT_NEW_LOT <- "\\b(lot addition|addition to a lot|added to|merged?|easements?|right[- ]of[- ]way|mortgage|charge|lease|correction of title|validation|lot line adjustment|boundary adjustment)\\b"

classify_new_housing <- function(text, new_lot = FALSE) {
  text <- str_to_lower(replace_na(text, ""))
  # references to the building already there ("the existing two-storey detached dwelling") aren't new housing
  new_text <- str_remove_all(text, paste0("existing ([^ ]+ ){0,4}", DWELLING_WORDS))
  positive <- str_detect(new_text, paste(NEW_HOUSING_PATTERNS, collapse = "|"))
  # a consent that only adds land, an easement or a lease isn't new housing unless it also says so
  land_only <- str_detect(text, NOT_NEW_LOT) &
    !str_detect(text, "new lot|creat\\w* .{0,30}lots?|into (two|three|four|\\d+) .{0,20}lots|future (dwelling|house)|building lot")
  # legalising what is already there is not new construction
  existing_only <- str_detect(text, "legali[sz]|recogni[sz]e (the )?existing")
  # model homes and sales offices for subdivisions aren't housing
  sales_only <- str_detect(text, "sales (pavilion|office|centre|center|trailer)")
  new_housing <- replace_na(new_lot, FALSE) | (positive & !land_only & !existing_only & !sales_only)
  new_housing <- ifelse(text == "" & !replace_na(new_lot, FALSE), NA, new_housing)
  return(new_housing)
}


#### UNIT COUNTS ####

# Largest "<number> ... units/dwellings/townhouses" figure in a description ("322 residential dwelling units
# comprised of 260 detached and 62 semi-detached" -> 322). Storeys, lots and parking spaces are not counted
UNIT_WORDS <- "(units?|dwellings?|townhouses?|townhomes?|homes|apartments|suites)"

extract_units <- function(text) {
  text    <- str_to_lower(replace_na(text, ""))
  pattern <- paste0("(\\d[\\d,]*)\\s*-?\\s*((new|residential|dwelling|condominium|condo|rental|freehold|stacked|back-to-back|",
                    "townhouse|apartment|affordable|purpose-built|seniors|retirement|live-work|row|semi-detached|detached)[ -])*",
                    UNIT_WORDS, "\\b")
  matches <- str_match_all(text, pattern)
  units   <- numeric(length(text))
  for (i in seq_along(matches)) {
    numbers  <- as.numeric(str_remove_all(matches[[i]][, 2], ","))
    units[i] <- if (length(numbers) == 0) NA else max(numbers)
  }
  return(units)
}
