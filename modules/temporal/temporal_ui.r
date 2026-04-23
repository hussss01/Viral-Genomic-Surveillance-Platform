# TEMPORAL UI COMPONENTS
# Purpose: UI helper functions for temporal analysis module
# Contains:
# - Reactive data creation
# - UI validation helpers
# - Export data handlers

## ---- REACTIVE DATA PROCESSING -----------------------------------------------
#' Create reactive expression for temporal data
#' @param auth_values Reactive values with authentication state
#' @param data_values Reactive values with data state
#' @return Reactive expression returning prepared temporal data
create_temporal_data_reactive <- function(auth_values, data_values) {
  reactive({
    # Validate module inputs using standard pattern
    validation <- if (exists("validate_module_inputs", envir = .GlobalEnv)) {
      validate_module_inputs(auth_values, data_values)
    } else {
      list(both_valid = isTRUE(auth_values$authenticated) && 
                       !is.null(data_values$processed_data))
    }
    
    if (!validation$both_valid) {
      log_app_event("temporal", "DEBUG", "Temporal data reactive: validation failed")
      return(NULL)
    }
    
    # Get and prepare temporal data
    raw_data <- data_values$processed_data
    temporal_data <- prepare_temporal_data(raw_data)
    
    log_app_event("temporal", "DEBUG", 
                  paste("Temporal data reactive: returning", 
                        nrow(temporal_data) %||% 0, "records"))
    return(temporal_data)
  })
}

## ---- TEMPORAL SUMMARY REACTIVE ----------------------------------------------
#' Create reactive expression for temporal summary
#' @param get_temporal_data Reactive expression for temporal data
#' @return Reactive expression returning temporal summary statistics
create_temporal_summary_reactive <- function(get_temporal_data) {
  reactive({
    tryCatch({
      temporal_data <- get_temporal_data()
      
      if (is.null(temporal_data)) {
        return(list(
          available = FALSE,
          total_sequences = 0,
          message = "No temporal data available"
        ))
      }
      
      # Calculate comprehensive statistics
      stats <- calculate_temporal_statistics(temporal_data)
      
      # Add module performance metrics
      stats$module_performance <- list(
        plot_render_times = temporal_state_env$plot_render_times,
        cached_aggregations = length(temporal_state_env$cached_aggregations)
      )
      
      # Add data quality metrics
      stats$data_quality <- list(
        total_records = nrow(temporal_data),
        valid_dates = sum(!is.na(temporal_data$date)),
        date_completeness = sum(!is.na(temporal_data$date)) / nrow(temporal_data),
        temporal_coverage = stats$active_years / max(1, stats$time_span_years)
      )
      
      stats$available <- TRUE
      return(stats)
      
    }, error = function(e) {
      handle_temporal_error(e, "creating temporal summary reactive")
      return(list(
        available = FALSE,
        error = e$message
      ))
    })
  })
}

## ---- DATA EXPORT HANDLER ----------------------------------------------------
#' Handle temporal data export requests
#' @param input Shiny input object
#' @param auth_values Reactive values with authentication
#' @param get_temporal_data Reactive expression for temporal data
handle_temporal_export <- function(input, auth_values, get_temporal_data) {
  observe({
    # Handle temporal data export requests (if user has permission)
    if (!is.null(input$export_temporal_data) && input$export_temporal_data > 0) {
      
      if (exists("has_permission", envir = .GlobalEnv) && 
          has_permission(auth_values, "download_data")) {
        
        tryCatch({
          temporal_data <- get_temporal_data()
          
          if (!is.null(temporal_data) && nrow(temporal_data) > 0) {
            # Create temporal summary for export
            stats <- calculate_temporal_statistics(temporal_data)
            year_summary <- aggregate_temporal_data(temporal_data, "year")
            
            # Generate filename
            timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
            filename <- paste0("temporal_analysis_", timestamp, ".csv")
            
            # Prepare export data
            export_data <- year_summary
            export_data$temporal_stats <- paste("Generated:", Sys.time())
            
            # Write to exports directory
            export_dir <- if (exists("DATA_CONFIG", envir = .GlobalEnv)) {
              DATA_CONFIG$export_dir %||% "exports/"
            } else {
              "exports/"
            }
            
            if (!dir.exists(export_dir)) {
              dir.create(export_dir, recursive = TRUE)
            }
            
            file_path <- file.path(export_dir, filename)
            utils::write.csv(export_data, file_path, row.names = FALSE)
            
            showNotification(
              paste("Temporal analysis exported to:", filename),
              type = "message",
              duration = 5
            )
            
            log_app_event("temporal", "INFO", 
                         "Temporal data exported successfully", 
                         paste("user:", auth_values$username %||% "unknown"))
          }
          
        }, error = function(e) {
          handle_temporal_error(e, "exporting temporal data")
          showNotification(
            "Error exporting temporal data",
            type = "error",
            duration = 5
          )
        })
        
      } else {
        showNotification(
          "You do not have permission to export data",
          type = "warning",
          duration = 5
        )
        
        log_app_event("temporal", "WARN", 
                     "Unauthorized temporal data export attempt", 
                     paste("user:", auth_values$username %||% "unknown"))
      }
    }
  })
}

log_app_event("temporal", "INFO", "Temporal UI components loaded")