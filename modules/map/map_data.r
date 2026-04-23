# MAP DATA PROCESSING
# Purpose: Data filtering, validation, and coordinate handling
# Contains:
# - Data filtering logic
# - Coordinate validation
# - Bounds calculation
# - Filter options generation

#' Filter and validate data for map display
#' @param data Data frame with outbreak data
#' @param filters List with filter parameters
#' @return Data frame with filtered and validated data
filter_map_data <- function(data, filters = list()) {
  if (is.null(data) || !is.data.frame(data) || nrow(data) == 0) {
    log_app_event("map", "WARN", "No data available for filtering")
    return(NULL)
  }
  
  log_app_event("map", "DEBUG", 
               paste("Filtering map data from", nrow(data), "records"))
  
  tryCatch({
    filtered_data <- data
    
    # Apply year range filter
    if (!is.null(filters$year_range) && "year" %in% names(filtered_data)) {
      year_min <- filters$year_range[1]
      year_max <- filters$year_range[2]
      
      filtered_data <- filtered_data[
        !is.na(filtered_data$year) & 
        filtered_data$year >= year_min & 
        filtered_data$year <= year_max, 
      ]
      
      log_app_event("map", "DEBUG", 
                   paste("Applied year filter:", year_min, "-", year_max))
    }
    
    # Apply continent filter
    if (!is.null(filters$continent_filter) && 
        filters$continent_filter != "All" && 
        "continent" %in% names(filtered_data)) {
      
      filtered_data <- filtered_data[
        !is.na(filtered_data$continent) & 
        filtered_data$continent == filters$continent_filter, 
      ]
      
      log_app_event("map", "DEBUG", 
                   paste("Applied continent filter:", filters$continent_filter))
    }
    
    # Apply host filter
    if (!is.null(filters$host_filter) && 
        filters$host_filter != "All" && 
        "host" %in% names(filtered_data)) {
      
      filtered_data <- filtered_data[
        !is.na(filtered_data$host) & 
        filtered_data$host == filters$host_filter, 
      ]
      
      log_app_event("map", "DEBUG", 
                   paste("Applied host filter:", filters$host_filter))
    }
    
    # Apply country filter (if available)
    if (!is.null(filters$country_filter) && 
        filters$country_filter != "All" && 
        "iso3c" %in% names(filtered_data)) {
      
      filtered_data <- filtered_data[
        !is.na(filtered_data$iso3c) & 
        filtered_data$iso3c == filters$country_filter, 
      ]
      
      log_app_event("map", "DEBUG", 
                   paste("Applied country filter:", filters$country_filter))
    }
    
    # Validate coordinates and remove invalid entries
    filtered_data <- validate_map_coordinates(filtered_data)
    
    log_app_event("map", "INFO", 
                 paste("Filtering completed:", nrow(filtered_data), 
                       "records remaining"))
    return(filtered_data)
    
  }, error = function(e) {
    handle_map_error(e, "filtering map data", data)
  })
}

#' Validate and clean coordinate data for mapping
#' @param data Data frame with lat/lon columns
#' @return Data frame with validated coordinates
validate_map_coordinates <- function(data) {
  if (is.null(data) || !is.data.frame(data)) {
    return(NULL)
  }
  
  # Ensure coordinate columns exist
  if (!"lat" %in% names(data)) data$lat <- NA_real_
  if (!"lon" %in% names(data)) data$lon <- NA_real_
  
  # Convert to numeric if not already
  data$lat <- as.numeric(data$lat)
  data$lon <- as.numeric(data$lon)
  
  # Remove records with missing coordinates
  valid_coords <- !is.na(data$lat) & !is.na(data$lon)
  
  # Remove records with coordinates outside valid bounds
  valid_bounds <- data$lat >= COORD_BOUNDS$lat_min & 
                  data$lat <= COORD_BOUNDS$lat_max &
                  data$lon >= COORD_BOUNDS$lon_min & 
                  data$lon <= COORD_BOUNDS$lon_max
  
  # Combine validation criteria
  valid_records <- valid_coords & valid_bounds
  
  # Log validation results
  total_records <- nrow(data)
  invalid_coords <- sum(!valid_coords)
  invalid_bounds <- sum(valid_coords & !valid_bounds)
  valid_count <- sum(valid_records)
  
  if (invalid_coords > 0) {
    log_app_event("map", "DEBUG", 
                 paste("Filtered out", invalid_coords, 
                       "records with missing coordinates"))
  }
  
  if (invalid_bounds > 0) {
    log_app_event("map", "DEBUG", 
                 paste("Filtered out", invalid_bounds, 
                       "records with invalid coordinate bounds"))
  }
  
  if (valid_count < total_records) {
    log_app_event("map", "INFO", 
                 paste("Coordinate validation: kept", valid_count, "of", 
                       total_records, "records"))
  }
  
  return(data[valid_records, , drop = FALSE])
}

#' Calculate optimal map bounds for data
#' @param data Data frame with lat/lon coordinates
#' @return List with map bounds information
calculate_map_bounds <- function(data) {
  if (is.null(data) || !nrow(data) || 
      !"lat" %in% names(data) || !"lon" %in% names(data)) {
    
    # Return default bounds for South America (FMDV focus)
    return(list(
      center_lat = MAP_DEFAULTS$center_lat,
      center_lng = MAP_DEFAULTS$center_lng,
      zoom = MAP_DEFAULTS$default_zoom,
      bounds = NULL
    ))
  }
  
  # Remove invalid coordinates
  valid_coords <- !is.na(data$lat) & !is.na(data$lon)
  
  if (!any(valid_coords)) {
    log_app_event("map", "WARN", "No valid coordinates for bounds calculation")
    return(list(
      center_lat = MAP_DEFAULTS$center_lat,
      center_lng = MAP_DEFAULTS$center_lng,
      zoom = MAP_DEFAULTS$default_zoom,
      bounds = NULL
    ))
  }
  
  valid_data <- data[valid_coords, ]
  
  # Calculate bounds
  lat_range <- range(valid_data$lat, na.rm = TRUE)
  lon_range <- range(valid_data$lon, na.rm = TRUE)
  
  # Calculate center
  center_lat <- mean(lat_range)
  center_lng <- mean(lon_range)
  
  # Calculate appropriate zoom level based on data spread
  lat_span <- diff(lat_range)
  lon_span <- diff(lon_range)
  max_span <- max(lat_span, lon_span)
  
  # Heuristic zoom calculation
  zoom <- if (max_span > 100) {
    2
  } else if (max_span > 50) {
    3
  } else if (max_span > 20) {
    4
  } else if (max_span > 10) {
    5
  } else {
    6
  }
  
  list(
    center_lat = center_lat,
    center_lng = center_lng,
    zoom = min(max(zoom, MAP_DEFAULTS$min_zoom), MAP_DEFAULTS$max_zoom),
    bounds = list(
      north = lat_range[2],
      south = lat_range[1],
      east = lon_range[2],
      west = lon_range[1]
    )
  )
}

#' Get available filter options for map controls
#' @param data Data frame with outbreak data
#' @return List with filter option choices
get_map_filter_options <- function(data) {
  if (is.null(data) || !nrow(data)) {
    return(list(
      continents = c("All" = "All"),
      hosts = c("All" = "All"),
      countries = c("All" = "All"),
      color_variables = c("Continent" = "continent")
    ))
  }
  
  tryCatch({
    # Continent options
    continents <- if ("continent" %in% names(data)) {
      unique_continents <- sort(unique(data$continent[
        !is.na(data$continent) & data$continent != ""
      ]))
      c("All" = "All", setNames(unique_continents, unique_continents))
    } else {
      c("All" = "All")
    }
    
    # Host options
    hosts <- if ("host" %in% names(data)) {
      unique_hosts <- sort(unique(data$host[
        !is.na(data$host) & data$host != "Unknown"
      ]))
      c("All" = "All", setNames(unique_hosts, unique_hosts))
    } else {
      c("All" = "All")
    }
    
    # Country options (top 20 by frequency to avoid overwhelming dropdown)
    countries <- if ("iso3c" %in% names(data)) {
      country_counts <- table(data$iso3c[!is.na(data$iso3c)])
      top_countries <- names(sort(country_counts, decreasing = TRUE))[
        1:min(20, length(country_counts))
      ]
      c("All" = "All", setNames(top_countries, top_countries))
    } else {
      c("All" = "All")
    }
    
    # Color variable options
    color_vars <- list("Continent" = "continent")
    
    if ("host" %in% names(data)) {
      color_vars[["Host"]] <- "host"
    }
    
    if ("year" %in% names(data)) {
      color_vars[["Year"]] <- "year"
    }
    
    if ("virus_type" %in% names(data)) {
      color_vars[["Virus Type"]] <- "virus_type"
    }
    
    if ("region" %in% names(data)) {
      color_vars[["Region"]] <- "region"
    }
    
    return(list(
      continents = continents,
      hosts = hosts,
      countries = countries,
      color_variables = color_vars
    ))
    
  }, error = function(e) {
    handle_map_error(e, "generating filter options")
    return(list(
      continents = c("All" = "All"),
      hosts = c("All" = "All"), 
      countries = c("All" = "All"),
      color_variables = c("Continent" = "continent")
    ))
  })
}

#' Generate summary statistics for mapped data
#' @param data Data frame with mapped data
#' @return List with summary information
generate_map_summary <- function(data) {
  if (is.null(data) || !nrow(data)) {
    return(list(
      total_mapped = 0,
      countries = character(0),
      date_range = c(NA, NA),
      coordinates_bounds = list(north = NA, south = NA, east = NA, west = NA),
      summary_text = "No data available for mapping"
    ))
  }
  
  tryCatch({
    # Basic counts
    total_mapped <- nrow(data)
    
    # Geographic summary
    countries <- if ("iso3c" %in% names(data)) {
      unique(data$iso3c[!is.na(data$iso3c)])
    } else {
      character(0)
    }
    
    # Temporal summary
    date_range <- if ("date" %in% names(data) && any(!is.na(data$date))) {
      range(data$date, na.rm = TRUE)
    } else {
      c(NA, NA)
    }
    
    # Coordinate bounds
    bounds <- calculate_map_bounds(data)$bounds
    coordinates_bounds <- if (!is.null(bounds)) {
      bounds
    } else {
      list(north = NA, south = NA, east = NA, west = NA)
    }
    
    # Generate summary text
    summary_lines <- c(
      paste("Records on map:", total_mapped),
      paste("Countries:", length(countries))
    )
    
    if (!all(is.na(date_range))) {
      summary_lines <- c(summary_lines, 
        paste("Date range:", format(date_range[1], "%Y-%m-%d"), "to", 
              format(date_range[2], "%Y-%m-%d")))
    }
    
    summary_text <- paste(summary_lines, collapse = "\n")
    
    return(list(
      total_mapped = total_mapped,
      countries = countries,
      date_range = date_range,
      coordinates_bounds = coordinates_bounds,
      summary_text = summary_text
    ))
    
  }, error = function(e) {
    handle_map_error(e, "generating map summary")
    return(list(
      total_mapped = 0,
      countries = character(0),
      date_range = c(NA, NA),
      coordinates_bounds = list(north = NA, south = NA, east = NA, west = NA),
      summary_text = "Error generating map summary"
    ))
  })
}

log_app_event("map", "INFO", "Map data utilities loaded")