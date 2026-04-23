# TEMPORAL MODULE SERVER
# Purpose: Main server logic for temporal analysis module
# Contains:
# - Module server function
# - Plot output handlers
# - Summary text output handlers
# - Statistics output handlers
# - Module initialization and cleanup

## ---- SERVER FUNCTION --------------------------------------------------------
#' Temporal module server function
#' @param input Shiny input object
#' @param output Shiny output object
#' @param session Shiny session object
#' @param auth_values Reactive values with authentication state
#' @param data_values Reactive values with data state
#' @return Reactive expression returning temporal summary
temporal_server <- function(input, output, session, auth_values, data_values) {
  log_app_event("temporal", "INFO", "Temporal module server initialized")
  
  # Initialize performance tracking
  init_temporal_metrics()
  
  ## ---- REACTIVE DATA --------------------------------------------------------
  get_temporal_data <- create_temporal_data_reactive(auth_values, data_values)
  
  ## ---- YEAR PLOT OUTPUT -----------------------------------------------------
  output$year_plot <- plotly::renderPlotly({
    tryCatch({
      temporal_data <- get_temporal_data()
      
      if (is.null(temporal_data)) {
        log_app_event("temporal", "INFO", "Year plot: no temporal data available")
        return(create_empty_temporal_plot("Please log in and ensure data is loaded"))
      }
      
      log_app_event("temporal", "INFO", "Rendering year plot", 
                   paste("records:", nrow(temporal_data)))
      return(create_year_plot(temporal_data))
      
    }, error = function(e) {
      handle_temporal_error(e, "rendering year plot")
      return(create_empty_temporal_plot("Error rendering year plot"))
    })
  })
  
  ## ---- CONTINENT PLOT OUTPUT ------------------------------------------------
  output$continent_plot <- plotly::renderPlotly({
    tryCatch({
      temporal_data <- get_temporal_data()
      
      if (is.null(temporal_data)) {
        log_app_event("temporal", "INFO", "Continent plot: no temporal data available")
        return(create_empty_temporal_plot("Please log in and ensure data is loaded"))
      }
      
      log_app_event("temporal", "INFO", "Rendering continent plot", 
                   paste("records:", nrow(temporal_data)))
      return(create_continent_plot(temporal_data))
      
    }, error = function(e) {
      handle_temporal_error(e, "rendering continent plot")
      return(create_empty_temporal_plot("Error rendering continent plot"))
    })
  })
  
  ## ---- TEMPORAL TREND PLOT OUTPUT -------------------------------------------
  output$temporal_trend_plot <- plotly::renderPlotly({
    tryCatch({
      temporal_data <- get_temporal_data()
      
      if (is.null(temporal_data)) {
        log_app_event("temporal", "INFO", "Trend plot: no temporal data available")
        return(create_empty_temporal_plot("Please log in and ensure data is loaded"))
      }
      
      # Get grouping variable from input if available
      group_var <- input$temporal_group_by %||% NULL
      
      log_app_event("temporal", "INFO", "Rendering temporal trend plot", 
                   paste("records:", nrow(temporal_data), "group_by:", 
                         group_var %||% "none"))
      
      return(create_temporal_trend_plot(temporal_data, group_var))
      
    }, error = function(e) {
      handle_temporal_error(e, "rendering temporal trend plot")
      return(create_empty_temporal_plot("Error rendering trend plot"))
    })
  })
  
  ## ---- TEMPORAL SUMMARY OUTPUT ----------------------------------------------
  output$temporal_summary_simple <- renderText({
    tryCatch({
      temporal_data <- get_temporal_data()
      
      if (is.null(temporal_data)) {
        return("No temporal data available. Please log in and ensure data is loaded.")
      }
      
      log_app_event("temporal", "INFO", "Generating temporal summary", 
                   paste("records:", nrow(temporal_data)))
      summary_text <- generate_temporal_summary_text(temporal_data)
      
      log_app_event("temporal", "INFO", "Temporal summary generated successfully")
      return(summary_text)
      
    }, error = function(e) {
      handle_temporal_error(e, "generating temporal summary")
      return("Error generating temporal summary. Please try refreshing the page.")
    })
  })
  
  ## ---- TEMPORAL STATISTICS OUTPUT -------------------------------------------
  output$temporal_statistics <- renderText({
    tryCatch({
      temporal_data <- get_temporal_data()
      
      if (is.null(temporal_data)) {
        return("No data available for temporal statistics")
      }
      
      stats <- calculate_temporal_statistics(temporal_data)
      
      if ("error" %in% names(stats)) {
        return(paste("Error calculating statistics:", stats$error))
      }
      
      # Format key statistics for quick reference
      quick_stats <- c(
        paste("Total Sequences:", stats$total_sequences),
        paste("Time Span:", stats$time_span_years, "years"),
        paste("Rate:", stats$sequences_per_year, "sequences/year"),
        paste("Peak Year:", stats$peak_year, "(", stats$peak_count, "sequences)"),
        paste("Trend:", stats$trend$description %||% "No trend calculated")
      )
      
      return(paste(quick_stats, collapse = " | "))
      
    }, error = function(e) {
      handle_temporal_error(e, "generating temporal statistics")
      return("Error generating temporal statistics")
    })
  })
  
  ## ---- TEMPORAL SUMMARY REACTIVE --------------------------------------------
  get_temporal_summary <- create_temporal_summary_reactive(get_temporal_data)
  
  ## ---- TEMPORAL DATA EXPORT -------------------------------------------------
  handle_temporal_export(input, auth_values, get_temporal_data)
  
  ## ---- MODULE CLEANUP -------------------------------------------------------
  # Clean up when session ends
  session$onSessionEnded(function() {
    log_app_event("temporal", "INFO", "Temporal module session ended - cleaning up")
    clear_temporal_cache()
  })
  
  log_app_event("temporal", "INFO", "Temporal module server setup completed")
  return(get_temporal_summary)
}

## ---- MODULE EXPORTS ---------------------------------------------------------
# Functions exported for use by other modules:
# - temporal_server()
# - prepare_temporal_data()
# - calculate_temporal_statistics()
# - aggregate_temporal_data()
# - get_temporal_filter_options()
# - create_year_plot()
# - create_continent_plot()
# - create_temporal_trend_plot()

log_app_event("temporal", "INFO", "Temporal module server functions loaded")