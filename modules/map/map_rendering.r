# MAP RENDERING
# Purpose: Map creation, layers, markers, and popups
# Contains:
# - Main map rendering
# - Base layer management
# - Marker creation
# - Popup generation
# - Legend creation

#' Create HTML popup content for map markers
#' @param data_row Single row data frame or list with marker data
#' @return Character, HTML content for popup
create_marker_popup <- function(data_row) {
  tryCatch({
    # Handle both data frame rows and lists
    if (is.data.frame(data_row)) {
      data_row <- as.list(data_row)
    }
    
    # Core information (always included)
    popup_lines <- c(
      paste0("<b>ID:</b> ", data_row$ID %||% "Unknown"),
      paste0("<b>Accession:</b> ", data_row$Accession %||% "Unknown")
    )
    
    # Location information
    if (!is.null(data_row$geo_loc_name) && data_row$geo_loc_name != "") {
      popup_lines <- c(popup_lines, 
                      paste0("<b>Location:</b> ", data_row$geo_loc_name))
    }
    
    if (!is.null(data_row$iso3c) && data_row$iso3c != "") {
      popup_lines <- c(popup_lines, 
                      paste0("<b>Country Code:</b> ", data_row$iso3c))
    }
    
    # Date information
    if (!is.null(data_row$date) && !is.na(data_row$date)) {
      formatted_date <- if (inherits(data_row$date, "Date")) {
        format(data_row$date, "%Y-%m-%d")
      } else {
        as.character(data_row$date)
      }
      popup_lines <- c(popup_lines, 
                      paste0("<b>Collection Date:</b> ", formatted_date))
    }
    
    # Biological information
    if (!is.null(data_row$host) && data_row$host != "" && 
        data_row$host != "Unknown") {
      popup_lines <- c(popup_lines, paste0("<b>Host:</b> ", data_row$host))
    }
    
    if (!is.null(data_row$virus_type) && data_row$virus_type != "" && 
        data_row$virus_type != "Unknown") {
      popup_lines <- c(popup_lines, 
                      paste0("<b>Virus Type:</b> ", data_row$virus_type))
    }
    
    # Isolate information (truncated if too long)
    if (!is.null(data_row$isolate) && data_row$isolate != "") {
      isolate_text <- if (nchar(data_row$isolate) > 50) {
        paste0(substr(data_row$isolate, 1, 50), "...")
      } else {
        data_row$isolate
      }
      popup_lines <- c(popup_lines, 
                      paste0("<b>Isolate:</b> ", isolate_text))
    }
    
    # PubMed link (if available)
    if (!is.null(data_row$pubmed_id) && !is.na(data_row$pubmed_id) && 
        data_row$pubmed_id != "" && data_row$pubmed_id != "0") {
      pubmed_link <- paste0(
        "<b>PubMed:</b> <a href='https://pubmed.ncbi.nlm.nih.gov/",
        data_row$pubmed_id, "' target='_blank'>", data_row$pubmed_id, "</a>"
      )
      popup_lines <- c(popup_lines, pubmed_link)
    }
    
    # Coordinate information (for debugging/quality control)
    if (!is.null(data_row$match_method) && data_row$match_method != "") {
      popup_lines <- c(popup_lines, 
        paste0("<small><i>Coordinates: ", data_row$match_method, "</i></small>"))
    }
    
    # Combine all lines
    paste(popup_lines, collapse = "<br>")
    
  }, error = function(e) {
    handle_map_error(e, "creating marker popup")
    return(paste0("<b>ID:</b> ", data_row$ID %||% "Error loading data"))
  })
}

#' Render the main outbreak map
#' @param data Data frame with outbreak data
#' @param color_var Character, variable to color markers by
#' @param use_clustering Logical, whether to cluster markers
#' @return Leaflet map object
render_outbreak_map <- function(data, color_var = "continent", 
                                use_clustering = FALSE) {
  render_start <- Sys.time()
  
  tryCatch({
    log_app_event("map", "INFO", "Starting map render", 
                 paste("records:", nrow(data) %||% 0))
    
    # Handle empty data
    if (is.null(data) || !nrow(data)) {
      return(create_empty_map("No data available for selected filters"))
    }
    
    # Calculate optimal map view
    map_bounds <- calculate_map_bounds(data)
    
    # Create color palette
    color_palette <- create_map_color_palette(data, color_var)
    
    # Initialize base map
    map_obj <- leaflet::leaflet(data) %>%
      add_base_layers() %>%
      leaflet::setView(
        lng = map_bounds$center_lng,
        lat = map_bounds$center_lat, 
        zoom = map_bounds$zoom
      )
    
    # Add markers (clustered or individual)
    if (use_clustering) {
      map_obj <- add_clustered_markers(map_obj, data)
    } else {
      map_obj <- add_individual_markers(map_obj, data, color_palette, color_var)
    }
    
    # Add legend (only for individual markers with color palette)
    if (!use_clustering && !is.null(color_palette)) {
      map_obj <- add_color_legend(map_obj, color_palette, data, color_var)
    }
    
    # Add map controls
    map_obj <- add_map_controls(map_obj, use_clustering)
    
    # Record performance
    render_time <- as.numeric(difftime(Sys.time(), render_start, units = "secs"))
    record_map_performance(render_time)
    
    return(map_obj)
    
  }, error = function(e) {
    handle_map_error(e, "rendering outbreak map")
    return(create_empty_map("Error rendering map"))
  })
}

#' Add base map layers
#' @param map_obj Leaflet map object
#' @return Updated map object with base layers
add_base_layers <- function(map_obj) {
  map_obj %>%
    leaflet::addTiles(group = "OpenStreetMap") %>%
    leaflet::addProviderTiles(
      leaflet::providers$CartoDB.Positron, 
      group = "CartoDB Light"
    ) %>%
    leaflet::addProviderTiles(
      leaflet::providers$Esri.WorldImagery, 
      group = "Satellite"
    ) %>%
    leaflet::addProviderTiles(
      leaflet::providers$OpenTopoMap,
      group = "Topographic"
    )
}

#' Add individual colored markers to map
#' @param map_obj Leaflet map object
#' @param data Data frame with marker data
#' @param color_palette Color palette function
#' @param color_var Character, variable used for coloring
#' @return Updated map object with individual markers
add_individual_markers <- function(map_obj, data, color_palette, color_var) {
  log_app_event("map", "DEBUG", 
               paste("Adding", nrow(data), "individual markers colored by", 
                     color_var))
  
  # Determine marker colors
  marker_colors <- if (!is.null(color_palette) && color_var %in% names(data)) {
    color_palette(data[[color_var]])
  } else {
    rep(MARKER_OPTIONS$default_color, nrow(data))
  }
  
  # Create popups for all markers
  popups <- vapply(seq_len(nrow(data)), function(i) {
    create_marker_popup(data[i, ])
  }, FUN.VALUE = character(1))
  
  map_obj %>%
    leaflet::addCircleMarkers(
      lng = ~lon,
      lat = ~lat,
      radius = MARKER_OPTIONS$default_radius,
      color = MARKER_OPTIONS$border_color,
      weight = MARKER_OPTIONS$border_weight,
      fillColor = marker_colors,
      fillOpacity = MARKER_OPTIONS$fill_opacity,
      popup = popups,
      group = "Individual Markers"
    )
}

#' Add color legend to map
#' @param map_obj Leaflet map object
#' @param color_palette Color palette function
#' @param data Data frame with data
#' @param color_var Character, variable used for coloring
#' @return Updated map object with legend
add_color_legend <- function(map_obj, color_palette, data, color_var) {
  if (is.null(color_palette) || !color_var %in% names(data)) {
    return(map_obj)
  }
  
  # Create readable legend title
  legend_title <- tools::toTitleCase(gsub("_", " ", color_var))
  
  map_obj %>%
    leaflet::addLegend(
      position = "bottomright",
      pal = color_palette,
      values = data[[color_var]],
      title = legend_title,
      opacity = 0.8,
      group = "Legend"
    )
}

#' Add map controls and scale bar
#' @param map_obj Leaflet map object
#' @param use_clustering Logical, whether clustering is enabled
#' @return Updated map object with controls
add_map_controls <- function(map_obj, use_clustering) {
  overlay_groups <- if (use_clustering) {
    "Clustered Markers"
  } else {
    c("Individual Markers", "Legend")
  }
  
  map_obj %>%
    leaflet::addLayersControl(
      baseGroups = BASE_LAYERS$options,
      overlayGroups = overlay_groups,
      options = leaflet::layersControlOptions(collapsed = FALSE)
    ) %>%
    leaflet::addScaleBar(
      position = "bottomleft",
      options = leaflet::scaleBarOptions(imperial = FALSE)
    )
}

#' Create empty map with message
#' @param message Character, message to display
#' @return Leaflet map object
create_empty_map <- function(message = "No data available") {
  leaflet::leaflet() %>%
    add_base_layers() %>%
    leaflet::setView(
      lng = MAP_DEFAULTS$center_lng,
      lat = MAP_DEFAULTS$center_lat,
      zoom = MAP_DEFAULTS$default_zoom
    ) %>%
    leaflet::addControl(
      html = paste0(
        "<div style='background: white; padding: 10px; border-radius: 5px; ",
        "border: 1px solid #ccc;'>",
        "<strong>", message, "</strong></div>"
      ),
      position = "topright"
    ) %>%
    leaflet::addLayersControl(
      baseGroups = BASE_LAYERS$options,
      options = leaflet::layersControlOptions(collapsed = FALSE)
    )
}

log_app_event("map", "INFO", "Map rendering utilities loaded")