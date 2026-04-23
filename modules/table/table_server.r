# TABLE SERVER LOGIC
# Purpose: Main server function for table module
# Contains:
# - Reactive data processing
# - Table rendering
# - Selection handling
# - Event observers

#' Create reactive expression for table data
#' @param auth_values Reactive values with authentication state
#' @param data_values Reactive values with data state
#' @return Reactive expression returning prepared table data
create_table_data_reactive <- function(auth_values, data_values) {
  reactive({
    # Validate module inputs using standard pattern
    validation <- if (exists("validate_module_inputs", envir = .GlobalEnv)) {
      validate_module_inputs(auth_values, data_values)
    } else {
      list(
        auth_valid = isTRUE(auth_values$authenticated),
        data_valid = !is.null(data_values$processed_data),
        both_valid = isTRUE(auth_values$authenticated) && 
                     !is.null(data_values$processed_data)
      )
    }
    
    # Return appropriate data based on validation state
    if (!validation$auth_valid) {
      log_app_event("table", "DEBUG", "Table data reactive: user not authenticated")
      return(data.frame(
        Status = "Authentication Required",
        Message = "Please log in to view data",
        stringsAsFactors = FALSE
      ))
    }
    
    if (!validation$data_valid) {
      log_app_event("table", "DEBUG", "Table data reactive: no data available") 
      return(data.frame(
        Status = "No Data Available", 
        Message = "Data is loading or unavailable. Please check data configuration.",
        stringsAsFactors = FALSE
      ))
    }
    
    # Get and prepare the data
    raw_data <- data_values$processed_data
    prepared_data <- prepare_table_data(raw_data)
    
    log_app_event("table", "DEBUG", 
                 paste("Table data reactive: returning", 
                       nrow(prepared_data), "rows"))
    return(prepared_data)
  })
}

#' Table module server function
#' @param input Shiny input object
#' @param output Shiny output object
#' @param session Shiny session object
#' @param auth_values Reactive values with authentication state  
#' @param data_values Reactive values with data state
#' @return Reactive expression returning table summary
table_server <- function(input, output, session, auth_values, data_values) {
  log_app_event("table", "INFO", "Table module server initialized")
  
  init_table_metrics()
  
  ## ---- REACTIVE DATA --------------------------------------------------------
  get_table_data <- create_table_data_reactive(auth_values, data_values)
  
  ## ---- MAIN TABLE RENDER ----------------------------------------------------
  output$data_table <- DT::renderDataTable({
    render_timer <- if (exists("debug_timer", envir = .GlobalEnv)) {
      debug_timer("Table render")
    } else {
      function() NA
    }

    on.exit({
      if (exists("perf_metrics", envir = .GlobalEnv) && !is.null(render_timer)) {
        elapsed_time <- render_timer()
        if (!is.na(elapsed_time)) {
          perf_metrics$table_render_time <- elapsed_time
          perf_metrics$last_update <- Sys.time()
        }
      }
    }, add = TRUE)
    
    tryCatch({
      table_data <- get_table_data()
      
      log_app_event("table", "INFO", "Rendering data table", 
                   paste("rows:", nrow(table_data)))
      
      dt_result <- create_interactive_table(table_data, "data_table")
      
      log_app_event("table", "INFO", "Data table render completed successfully")
      return(dt_result)
      
    }, error = function(e) {
      handle_table_error(e, "rendering data table")
      return(create_empty_datatable())
    })
  }, server = FALSE)  # Client-side processing for better performance
  
  outputOptions(output, "data_table", suspendWhenHidden = FALSE)
  
  ## ---- SELECTION SUMMARY OUTPUT ---------------------------------------------
  output$selection_summary <- renderText({
    tryCatch({
      table_data <- get_table_data()
      selected_rows <- input$data_table_rows_selected
      
      selection_info <- process_table_selection(selected_rows, table_data)
      
      return(selection_info$summary)
      
    }, error = function(e) {
      handle_table_error(e, "generating selection summary")
      return("Error generating selection summary")
    })
  })
  
  ## ---- TABLE SEARCH STATE TRACKING ------------------------------------------
  observe({
    search_state <- input$data_table_search
    
    if (!is.null(search_state) && search_state != "") {
      log_app_event("table", "DEBUG", 
                   paste("Table search performed:", substr(search_state, 1, 50)))
    }
  })
  
  ## ---- EXPORT FUNCTIONALITY -------------------------------------------------
  observe({
    if (!is.null(input$data_table_buttons) && 
        exists("has_permission", envir = .GlobalEnv)) {
      
      if (has_permission(auth_values, "download_data")) {
        log_app_event("table", "INFO", 
                     "Data export attempted by authorized user", 
                     paste("user:", auth_values$username %||% "unknown"))
      } else {
        log_app_event("table", "WARN", 
                     "Data export attempted without permission", 
                     paste("user:", auth_values$username %||% "unknown"))
        
        showNotification(
          "You do not have permission to export data. Please contact an administrator.",
          type = "warning",
          duration = 5
        )
      }
    }
  })
  
  ## ---- SELECTION CHANGE HANDLER ---------------------------------------------
  observeEvent(input$data_table_rows_selected, {
    tryCatch({
      selected_rows <- input$data_table_rows_selected
      
      if (is.null(selected_rows) || length(selected_rows) == 0) {
        log_app_event("table", "DEBUG", "Table selection cleared")
      } else {
        log_app_event("table", "DEBUG", 
                     paste("Table selection changed:", length(selected_rows), 
                           "rows selected"))
        
        # Store selected row indices for other modules to use
        if (exists("data_values", envir = parent.frame())) {
          data_values$selected_table_rows <- selected_rows
        }
      }
      
    }, error = function(e) {
      handle_table_error(e, "handling selection change")
    })
  })
  
  ## ---- TABLE SUMMARY REACTIVE -----------------------------------------------
  get_table_summary <- reactive({
    tryCatch({
      table_data <- get_table_data()
      
      # Don't generate summary for placeholder data
      if (identical(names(table_data), c("Status", "Message"))) {
        return(list(
          total_records = 0,
          available = FALSE,
          status = table_data$Status[1],
          message = table_data$Message[1]
        ))
      }
      
      # Generate full summary for real data
      summary_info <- generate_table_summary(table_data)
      
      # Add selection information
      selected_rows <- input$data_table_rows_selected
      if (!is.null(selected_rows) && length(selected_rows) > 0) {
        selection_info <- process_table_selection(selected_rows, table_data)
        summary_info$current_selection <- selection_info
      }
      
      # Add module performance metrics
      summary_info$module_performance <- list(
        render_count = get_render_count(),
        last_render_time = table_state_env$last_render_time,
        selection_history_count = length(get_selection_history())
      )
      
      summary_info$available <- TRUE
      return(summary_info)
      
    }, error = function(e) {
      handle_table_error(e, "creating table summary reactive")
      return(list(
        total_records = 0,
        available = FALSE,
        error = e$message
      ))
    })
  })
  
  log_app_event("table", "INFO", "Table module server setup completed")
  return(get_table_summary)
}

log_app_event("table", "INFO", "Table server logic loaded")