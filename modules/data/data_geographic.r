# GEOGRAPHIC DATA PROCESSING
# Purpose: Geographic coordinate loading, matching, and enrichment
# Contains:
# - Country coordinate loading from Natural Earth
# - Coordinate matching by ISO3 code
# - Coordinate bounds validation
# - Continent mapping from coordinates
# - Geographic region enrichment

## ---- COORDINATE DATABASE LOADING --------------------------------------------
#' Load country coordinates with caching
#' @param force Logical, bypass cache and reload coordinates
#' @return Data frame with country coordinates, or NULL on failure
load_country_coordinates <- function(force = FALSE) {
  log_app_event("data", "DEBUG", "Loading country coordinates", 
                if (force) "forced reload" else "normal load")
  
  # Check cache first
  if (!force) {
    cached_coords <- get_cached_coordinates()
    if (!is.null(cached_coords)) {
      return(cached_coords)
    }
  }
  
  tryCatch({
    log_app_event("data", "DEBUG", "Fetching Natural Earth country data")
    
    # Load world countries from Natural Earth
    world_countries <- rnaturalearth::ne_countries(
      scale = "medium", 
      returnclass = "sf"
    )
    
    # Calculate centroids
    centroids <- sf::st_centroid(world_countries)
    coords_matrix <- sf::st_coordinates(centroids)
    
    # Create standardized coordinates data frame
    coordinates_df <- data.frame(
      iso3c = world_countries$iso_a3,
      iso2c = world_countries$iso_a2,
      country_name = world_countries$name,
      country_name_long = world_countries$name_long,
      formal_name = world_countries$formal_en,
      lat = coords_matrix[, "Y"],
      lon = coords_matrix[, "X"],
      continent = world_countries$continent,
      region_wb = world_countries$region_wb,
      subregion = world_countries$subregion,
      stringsAsFactors = FALSE
    )
    
    # Filter valid entries
    coordinates_df <- coordinates_df[
      !is.na(coordinates_df$iso3c) & 
      coordinates_df$iso3c != "" & 
      coordinates_df$iso3c != "-99" &
      !is.na(coordinates_df$lat) & 
      !is.na(coordinates_df$lon), 
    ]
    
    # Cache the results
    set_cached_coordinates(coordinates_df)
    
    log_app_event("data", "INFO", 
                  paste("Loaded coordinates for", nrow(coordinates_df), "countries"))
    return(coordinates_df)
    
  }, error = function(e) {
    handle_data_error(e, "loading country coordinates")
    return(NULL)
  })
}

## ---- COORDINATE MATCHING ----------------------------------------------------
#' Add geographic coordinates to data
#' @param data Data frame with location information
#' @param force_coords Logical, force coordinate reloading
#' @return Data frame with added coordinate columns
add_geographic_coordinates <- function(data, force_coords = FALSE) {
  log_app_event("data", "DEBUG", "Adding geographic coordinates to data")
  
  # Load coordinate database
  coords_df <- load_country_coordinates(force = force_coords)
  if (is.null(coords_df) || !nrow(coords_df)) {
    log_app_event("data", "ERROR", "Could not load coordinate database")
    data$lat <- data$lon <- NA_real_
    data$matched_country <- data$match_method <- NA_character_
    return(data)
  }
  
  # Ensure iso3c column exists
  if (!"iso3c" %in% names(data)) {
    data$iso3c <- data$country
  }
  
  # Select relevant columns from coordinate database
  keep_cols <- c("iso3c", "lat", "lon", "country_name", "continent")
  coords_df <- coords_df[keep_cols]
  
  # Merge coordinates based on iso3c
  merged <- merge(
    data, 
    coords_df, 
    by = "iso3c", 
    all.x = TRUE, 
    suffixes = c("", "_coord")
  )
  
  # Handle continent column conflict (prefer existing, backfill from coords)
  if ("continent_coord" %in% names(merged)) {
    need_continent <- is.na(merged$continent) | merged$continent == ""
    merged$continent[need_continent] <- merged$continent_coord[need_continent]
    merged$continent_coord <- NULL
  }
  
  # Add matching metadata
  merged$matched_country <- merged$country_name
  merged$match_method <- ifelse(
    !is.na(merged$lat) & !is.na(merged$lon), 
    "iso3_direct", 
    NA_character_
  )
  merged$country_name <- NULL  # Remove duplicate label column
  
  # Validate coordinate bounds
  valid_coords <- !is.na(merged$lat) & !is.na(merged$lon) &
                  merged$lat >= COORDINATE_BOUNDS$lat_min & 
                  merged$lat <= COORDINATE_BOUNDS$lat_max &
                  merged$lon >= COORDINATE_BOUNDS$lon_min & 
                  merged$lon <= COORDINATE_BOUNDS$lon_max
  
  # Invalidate out-of-bounds coordinates
  merged$lat[!valid_coords] <- NA_real_
  merged$lon[!valid_coords] <- NA_real_
  
  # Log matching statistics
  matched_count <- sum(!is.na(merged$lat) & !is.na(merged$lon))
  match_rate <- round(100 * matched_count / nrow(merged), 1)
  log_app_event("data", "INFO", 
                paste("Coordinate matching:", matched_count, "of", nrow(merged), 
                      "records matched (", match_rate, "%)"))
  
  return(merged)
}

## ---- COORDINATE BOUNDS VALIDATION -------------------------------------------
#' Validate coordinates are within valid bounds
#' @param lat Numeric, latitude value
#' @param lon Numeric, longitude value
#' @return Logical, TRUE if valid
are_coordinates_valid <- function(lat, lon) {
  if (any(is.na(lat)) || any(is.na(lon))) {
    return(rep(FALSE, length(lat)))
  }
  
  lat_valid <- lat >= COORDINATE_BOUNDS$lat_min & lat <= COORDINATE_BOUNDS$lat_max
  lon_valid <- lon >= COORDINATE_BOUNDS$lon_min & lon <= COORDINATE_BOUNDS$lon_max
  
  return(lat_valid & lon_valid)
}

#' Filter data to records with valid coordinates
#' @param data Data frame with lat/lon columns
#' @return Data frame with only valid coordinates
filter_valid_coordinates <- function(data) {
  if (!"lat" %in% names(data) || !"lon" %in% names(data)) {
    return(data)
  }
  
  valid <- are_coordinates_valid(data$lat, data$lon)
  data[valid & !is.na(valid), ]
}

## ---- CONTINENT MAPPING ------------------------------------------------------
#' Map coordinates to continent using simple geographic ranges
#' @param lat Numeric vector of latitudes
#' @param lon Numeric vector of longitudes  
#' @return Character vector of continent names
map_coordinates_to_continent <- function(lat, lon) {
  continents <- rep(NA_character_, length(lat))
  
  # Simple continent mapping based on coordinate ranges
  # Note: This is a simplified approach - proper spatial joins would be more accurate
  for (i in seq_along(lat)) {
    if (is.na(lat[i]) || is.na(lon[i])) next
    
    # Africa
    if (lat[i] >= -35 && lat[i] <= 37 && lon[i] >= -18 && lon[i] <= 55) {
      continents[i] <- "Africa"
    } 
    # Asia
    else if (lat[i] >= 5 && lat[i] <= 82 && lon[i] >= 25 && lon[i] <= 180) {
      continents[i] <- "Asia"
    } 
    # Europe
    else if (lat[i] >= 35 && lat[i] <= 82 && lon[i] >= -15 && lon[i] <= 75) {
      continents[i] <- "Europe"
    } 
    # Americas
    else if (lat[i] >= -60 && lat[i] <= 85 && lon[i] >= -180 && lon[i] <= -30) {
      continents[i] <- "Americas"
    } 
    # Oceania
    else if (lat[i] >= -50 && lat[i] <= -10 && lon[i] >= 110 && lon[i] <= 180) {
      continents[i] <- "Oceania"
    } 
    else {
      continents[i] <- "Unknown"
    }
  }
  
  return(continents)
}

## ---- GEOGRAPHIC REGION ENRICHMENT -------------------------------------------
#' Add continent and region information using countrycode
#' @param data Data frame with iso3c column
#' @return Data frame with continent and region columns
add_geographic_regions <- function(data) {
  if (!"iso3c" %in% names(data)) {
    log_app_event("data", "WARN", "No iso3c column found for region enrichment")
    return(data)
  }
  
  tryCatch({
    data <- dplyr::mutate(
      data,
      continent = countrycode::countrycode(
        iso3c, 
        origin = 'iso3c', 
        destination = 'continent',
        warn = FALSE, 
        nomatch = "Unknown"
      ),
      region = countrycode::countrycode(
        iso3c, 
        origin = 'iso3c', 
        destination = 'region',
        warn = FALSE, 
        nomatch = "Unknown"
      ),
      continent = dplyr::if_else(
        is.na(continent) | continent == "", 
        "Unknown", 
        continent
      ),
      region = dplyr::if_else(
        is.na(region) | region == "", 
        "Unknown", 
        region
      )
    )
    
    log_app_event("data", "DEBUG", "Geographic regions added from ISO3 codes")
    return(data)
    
  }, error = function(e) {
    handle_data_error(e, "adding geographic regions", data)
  })
}

## ---- GEOGRAPHIC STATISTICS --------------------------------------------------
#' Calculate geographic coverage statistics
#' @param data Data frame with geographic columns
#' @return List with geographic statistics
calculate_geographic_stats <- function(data) {
  if (is.null(data) || !is.data.frame(data)) {
    return(list(error = "No data provided"))
  }
  
  stats <- list()
  
  # Country coverage
  if ("iso3c" %in% names(data)) {
    stats$total_countries <- length(unique(data$iso3c[!is.na(data$iso3c)]))
    stats$countries_list <- sort(unique(data$iso3c[!is.na(data$iso3c)]))
  }
  
  # Continent coverage
  if ("continent" %in% names(data)) {
    stats$total_continents <- length(unique(data$continent[
      !is.na(data$continent) & data$continent != "Unknown"
    ]))
    stats$continents_list <- sort(unique(data$continent[
      !is.na(data$continent) & data$continent != "Unknown"
    ]))
  }
  
  # Coordinate coverage
  if ("lat" %in% names(data) && "lon" %in% names(data)) {
    has_coords <- !is.na(data$lat) & !is.na(data$lon)
    stats$records_with_coordinates <- sum(has_coords)
    stats$coordinate_coverage_pct <- round(
      100 * sum(has_coords) / nrow(data), 1
    )
  }
  
  return(stats)
}

#' Get unmatched locations for debugging
#' @param data Data frame with coordinate matching results
#' @return Character vector of unmatched location names
get_unmatched_locations <- function(data) {
  if (!"lat" %in% names(data) || !"geo_loc_name" %in% names(data)) {
    return(character(0))
  }
  
  unmatched <- data$geo_loc_name[is.na(data$lat)]
  unique(unmatched[!is.na(unmatched)])
}

log_app_event("data", "INFO", "Geographic data processing functions loaded")