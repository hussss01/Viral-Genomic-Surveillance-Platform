# MAP SERVER LOGIC
# Purpose: Main server function for map module
# Contains:
# - Reactive data processing
# - Map rendering
# - Event handlers
# - Summary generation

#' Create reactive expression for map data
#' @param auth_values Reactive values with authentication state
#' @param data_values Reactive values with data state
#' @param input Shiny input object
#' @return Reactive expression returning filtered map data
create_map_data_reactive <- function(auth_values, data_values, input) {
  reactive({
    # Validate module inputs using standard pattern
    validation <- if (exists("validate_module_inputs", envir = .GlobalEnv)) {
      validate_module_inputs(auth_values, data_values)
    } else {
      list(both_valid = isTRUE(auth_values$authenticated) && 
                        !is.null(data_values$processed_data))
    }
    
    if (!validation$both_valid) {
      log_app_event("map", "DEBUG", "Map data reactive: validation failed")
      return(NULL)
    }
    
    # Get base data
    base_data <- data_values$processed_data
    
    if (is.null(base_data) || !nrow(base_data)) {
      log_app_event("map", "DEBUG", "Map data reactive: no base data available")
      return(NULL)
    }
    
    # Collect filter parameters
    filters <- list(
      year_range = input$year_range,
      continent_filter = input$continent_filter,
      host_filter = input$host_filter,
      country_filter = input$country_filter
    )
    
    # Apply filters
    filtered_data <- filter_map_data(base_data, filters)
    
    log_app_event("map", "DEBUG", 
                 paste("Map data reactive: returning", 
                       nrow(filtered_data) %||% 0, "records"))
    return(filtered_data)
  })
}

#' Map module server function
#' @param input Shiny input object
#' @param output Shiny output object
#' @param session Shiny session object
#' @param auth_values Reactive values with authentication state
#' @param data_values Reactive values with data state
#' @return Reactive expression returning map summary
map_server <- function(input, output, session, auth_values, data_values) {
  log_app_event("map", "INFO", "Map module server initialized")
  
  # Initialize performance tracking
  init_map_metrics()
  
  ## ---- REACTIVE DATA --------------------------------------------------------
  get_map_data <- create_map_data_reactive(auth_values, data_values, input)
  
  ## ---- MAIN MAP RENDER ------------------------------------------------------
  output$outbreak_map <- leaflet::renderLeaflet({
    # Performance timing
    render_timer <- if (exists("debug_timer", envir = .GlobalEnv)) {
      debug_timer("Map render")
    } else {
      function() NA
    }
    
    # Ensure cleanup happens regardless of success/failure
    on.exit({
      if (exists("perf_metrics", envir = .GlobalEnv) && !is.null(render_timer)) {
        elapsed_time <- render_timer()
        if (!is.na(elapsed_time)) {
          perf_metrics$map_render_time <- elapsed_time
          perf_metrics$last_update <- Sys.time()
        }
      }
    }, add = TRUE)
    
    tryCatch({
      # Get filtered data
      map_data <- get_map_data()
      
      if (is.null(map_data) || !nrow(map_data)) {
        log_app_event("map", "INFO", "Rendering empty map: no data available")
        return(create_empty_map("No data available for selected filters"))
      }
      
      # Get map configuration from inputs
      color_var <- input$map_color_by %||% "continent"
      use_clustering <- should_use_clustering(map_data, input$cluster_markers)
      
      log_app_event("map", "INFO", 
                   paste("Rendering map with", nrow(map_data), "records"), 
                   paste("color_by:", color_var, "clustered:", use_clustering))
      
      # Render the map
      map_result <- render_outbreak_map(map_data, color_var, use_clustering)
      
      log_app_event("map", "INFO", "Map render completed successfully")
      return(map_result)
      
    }, error = function(e) {
      handle_map_error(e, "rendering main map")
      return(create_empty_map("Error rendering map. Please try refreshing."))
    })
  })
  
  ## ---- MAP SUMMARY OUTPUT ---------------------------------------------------
  output$map_summary <- renderText({
    tryCatch({
      map_data <- get_map_data()
      summary_info <- generate_map_summary(map_data)
      
      # Add clustering information if relevant
      if (!is.null(map_data) && nrow(map_data) > 0) {
        use_clustering <- should_use_clustering(map_data, input$cluster_markers)
        if (use_clustering) {
          summary_info$summary_text <- paste0(
            summary_info$summary_text, 
            "\nMarkers are clustered for performance"
          )
        }
        
        # Add coordinate quality information
        coord_quality <- if ("match_method" %in% names(map_data)) {
          methods <- table(map_data$match_method[!is.na(map_data$match_method)])
          reliable_methods <- c("iso3_direct", "name_exact", "countrycode_fuzzy")
          reliable_count <- sum(methods[names(methods) %in% reliable_methods])
          total_with_coords <- sum(!is.na(map_data$lat) & !is.na(map_data$lon))
          
          if (total_with_coords > 0) {
            paste0("\nCoordinate reliability: ", 
                  round(100 * reliable_count / total_with_coords, 1), "%")
          } else {
            ""
          }
        } else {
          ""
        }
        
        summary_info$summary_text <- paste0(summary_info$summary_text, 
                                           coord_quality)
      }
      
      return(summary_info$summary_text)
      
    }, error = function(e) {
      handle_map_error(e, "generating map summary text")
      return("Error generating map summary")
    })
  })
  
  ## ---- MAP CLICK HANDLER ----------------------------------------------------
  observeEvent(input$outbreak_map_marker_click, {
    tryCatch({
      click_info <- input$outbreak_map_marker_click
      
      if (is.null(click_info)) {
        return()
      }
      
      map_data <- get_map_data()
      
      if (is.null(map_data) || !nrow(map_data)) {
        return()
      }
      
      log_app_event("map", "DEBUG", "Map marker clicked", 
                   paste("lat:", round(click_info$lat, 4), 
                         "lng:", round(click_info$lng, 4)))
      
      # Find closest record to click location
      distances <- sqrt((map_data$lat - click_info$lat)^2 + 
                       (map_data$lon - click_info$lng)^2)
      closest_idx <- which.min(distances)
      
      if (length(closest_idx) > 0 && is.finite(closest_idx)) {
        selected_record <- map_data[closest_idx, ]
        
        # Generate detailed information for selected record
        detail_lines <- c(
          "=== Selected Record Details ===",
          paste("ID:", selected_record$ID %||% "Unknown"),
          paste("Accession:", selected_record$Accession %||% "Unknown"),
          paste("Location:", selected_record$geo_loc_name %||% "Unknown"),
          paste("Country Code:", selected_record$iso3c %||% "Unknown"),
          paste("Date:", if (!is.na(selected_record$date)) 
                format(selected_record$date, "%Y-%m-%d") else "Unknown"),
          paste("Host:", selected_record$host %||% "Unknown"),
          paste("Virus Type:", selected_record$virus_type %||% "Unknown")
        )
        
        if (!is.null(selected_record$isolate) && selected_record$isolate != "") {
          detail_lines <- c(detail_lines, 
                           paste("Isolate:", selected_record$isolate))
        }
        
        if (!is.null(selected_record$match_method) && 
            selected_record$match_method != "") {
          detail_lines <- c(detail_lines, 
                           paste("Coordinate Source:", 
                                 selected_record$match_method))
        }
        
        # Output to marker detail (if output exists)
        if (exists("marker_detail", where = output)) {
          output$marker_detail <- renderText({
            paste(detail_lines, collapse = "\n")
          })
        }
        
        log_app_event("map", "DEBUG", 
                     paste("Selected record:", selected_record$ID %||% "unknown"))
      }
      
    }, error = function(e) {
      handle_map_error(e, "handling map click")
    })
  })
  
  ## ---- MAP BOUNDS CHANGE HANDLER --------------------------------------------
  observeEvent(input$outbreak_map_bounds, {
    tryCatch({
      bounds_info <- input$outbreak_map_bounds
      
      if (!is.null(bounds_info)) {
        log_app_event("map", "DEBUG", "Map bounds changed", 
                     paste("center:", round(bounds_info$center$lat, 2), ",", 
                           round(bounds_info$center$lng, 2), 
                           "zoom:", bounds_info$zoom))
      }
      
    }, error = function(e) {
      handle_map_error(e, "handling bounds change")
    })
  })
  
  ## ---- RETURN MAP SUMMARY REACTIVE ------------------------------------------
  get_map_summary <- reactive({
    tryCatch({
      map_data <- get_map_data()
      summary_info <- generate_map_summary(map_data)
      
      # Add module-specific metadata
      summary_info$module_info <- list(
        render_count = map_state_env$render_count,
        last_render_time = map_state_env$last_render_time,
        cached_palettes = length(map_state_env$cached_palettes),
        clustering_used = if (!is.null(map_data)) {
          should_use_clustering(map_data, input$cluster_markers)
        } else {
          FALSE
        }
      )
      
      return(summary_info)
      
    }, error = function(e) {
      handle_map_error(e, "creating map summary reactive")
      return(NULL)
    })
  })
  
  log_app_event("map", "INFO", "Map module server setup completed")
  return(get_map_summary)
}

log_app_event("map", "INFO", "Map server logic loaded")