# UI MODULE SERVER
# Purpose: Server logic for UI interactions, filters, and dynamic updates
# Contains:
# - Filter management server logic
# - Dynamic UI updates
# - Tab navigation handling
# - Sidebar state management
# - Filter reactive expressions

## ---- FILTER SERVER LOGIC ----------------------------------------------------
#' Create reactive expression for filtered data
#' @param data_values Reactive values with data state
#' @param input Shiny input object
#' @return Reactive expression returning filtered data
create_filtered_data_reactive <- function(data_values, input) {
  reactive({
    # Get base data
    base_data <- data_values$processed_data
    
    if (is.null(base_data) || !is.data.frame(base_data) || nrow(base_data) == 0) {
      log_app_event("ui", "DEBUG", "Filtered data reactive: no base data available")
      return(NULL)
    }
    
    # Extract filter values
    filter_values <- extract_filter_values(input)
    
    # Apply filters
    filtered <- apply_data_filters(base_data, filter_values)
    
    log_app_event("ui", "DEBUG", 
                  paste("Filtered data reactive: returning", 
                        nrow(filtered) %||% 0, "records"))
    
    return(filtered)
  })
}

#' Create reactive expression for filter summary
#' @param data_values Reactive values with data state
#' @param get_filtered_data Reactive expression for filtered data
#' @return Reactive expression returning filter summary text
create_filter_summary_reactive <- function(data_values, get_filtered_data, input) {
  reactive({
    base_data <- data_values$processed_data
    filtered_data <- get_filtered_data()
    
    if (is.null(base_data) || is.null(filtered_data)) {
      return("No data available")
    }
    
    filter_values <- extract_filter_values(input)
    generate_filter_summary(
      filter_values, 
      nrow(base_data), 
      nrow(filtered_data)
    )
  })
}

## ---- DYNAMIC UI UPDATES -----------------------------------------------------
#' Update filter widgets based on data
#' @param session Shiny session object
#' @param data Data frame to update filters for
update_filter_widgets <- function(session, data) {
  if (is.null(data) || !is.data.frame(data)) {
    log_app_event("ui", "WARN", "Cannot update filters: no data available")
    return(invisible(NULL))
  }
  
  tryCatch({
    log_app_event("ui", "DEBUG", "Updating filter widgets")
    
    # Update country choices
    if ("iso3c" %in% names(data)) {
      countries <- sort(unique(data$iso3c[!is.na(data$iso3c)]))
      country_labels <- suppressWarnings(
        countrycode::countrycode(countries, "iso3c", "country.name")
      )
      country_choices <- setNames(countries, 
                                  ifelse(is.na(country_labels), countries, country_labels))
      
      updateSelectInput(session, "filter_country", 
                       choices = country_choices,
                       selected = NULL)
    }
    
    # Update virus type choices
    if ("virus_type" %in% names(data)) {
      virus_types <- sort(unique(data$virus_type[
        !is.na(data$virus_type) & data$virus_type != "Unknown"
      ]))
      updateSelectInput(session, "filter_virus_type", 
                       choices = virus_types,
                       selected = NULL)
    }
    
    # Update host choices
    if ("host" %in% names(data)) {
      hosts <- sort(unique(data$host[
        !is.na(data$host) & data$host != "Unknown"
      ]))
      updateSelectInput(session, "filter_host", 
                       choices = hosts,
                       selected = NULL)
    }
    
    # Update continent choices
    if ("continent" %in% names(data)) {
      continents <- sort(unique(data$continent[
        !is.na(data$continent) & data$continent != "Unknown"
      ]))
      updateSelectInput(session, "filter_continent", 
                       choices = continents,
                       selected = NULL)
    }
    
    # Update date range
    if ("date" %in% names(data)) {
      valid_dates <- data$date[!is.na(data$date)]
      if (length(valid_dates) > 0) {
        date_range <- range(valid_dates)
        updateDateRangeInput(session, "filter_date_range",
                            start = date_range[1],
                            end = date_range[2],
                            min = date_range[1],
                            max = date_range[2])
      }
    }
    
    log_app_event("ui", "INFO", "Filter widgets updated successfully")
    
  }, error = function(e) {
    handle_ui_error(e, "updating filter widgets")
  })
  
  invisible(NULL)
}

#' Reset all filter inputs
#' @param session Shiny session object
#' @param data Data frame for resetting to defaults
reset_all_filters <- function(session, data) {
  tryCatch({
    log_app_event("ui", "INFO", "Resetting all filters")
    
    updateSelectInput(session, "filter_country", selected = character(0))
    updateSelectInput(session, "filter_virus_type", selected = character(0))
    updateSelectInput(session, "filter_host", selected = character(0))
    updateSelectInput(session, "filter_continent", selected = character(0))
    updateCheckboxGroupInput(session, "filter_quality", selected = character(0))
    
    # Reset date range to full range
    if (!is.null(data) && "date" %in% names(data)) {
      valid_dates <- data$date[!is.na(data$date)]
      if (length(valid_dates) > 0) {
        date_range <- range(valid_dates)
        updateDateRangeInput(session, "filter_date_range",
                            start = date_range[1],
                            end = date_range[2])
      }
    }
    
    showNotification("All filters reset", type = "message", duration = 2)
    log_app_event("ui", "INFO", "All filters reset successfully")
    
  }, error = function(e) {
    handle_ui_error(e, "resetting filters")
    showNotification("Error resetting filters", type = "error", duration = 3)
  })
  
  invisible(NULL)
}

## ---- TAB NAVIGATION ---------------------------------------------------------
#' Handle tab switching
#' @param input Shiny input object
#' @param session Shiny session object
handle_tab_navigation <- function(input, session) {
  observeEvent(input$sidebar_menu, {
    new_tab <- input$sidebar_menu
    
    if (!is.null(new_tab)) {
      set_active_tab(new_tab)
      log_app_event("ui", "INFO", paste("Switched to tab:", new_tab))
    }
  })
}

## ---- SIDEBAR STATE ----------------------------------------------------------
#' Toggle sidebar collapse state
#' @param session Shiny session object
toggle_sidebar <- function(session) {
  current_state <- ui_state_env$sidebar_collapsed
  ui_state_env$sidebar_collapsed <- !current_state
  
  log_app_event("ui", "DEBUG", 
                paste("Sidebar toggled:", 
                      if (ui_state_env$sidebar_collapsed) "collapsed" else "expanded"))
  
  invisible(NULL)
}

## ---- UI SERVER FUNCTION -----------------------------------------------------
#' UI module server function
#' @param input Shiny input object
#' @param output Shiny output object
#' @param session Shiny session object
#' @param auth_values Reactive values with authentication state
#' @param data_values Reactive values with data state
#' @return List with reactive expressions for filtered data
ui_server <- function(input, output, session, auth_values, data_values) {
  log_app_event("ui", "INFO", "UI module server initialized")
  
  # Initialize UI state
  init_ui_state()
  
  ## ---- FILTERED DATA REACTIVE -----------------------------------------------
  get_filtered_data <- create_filtered_data_reactive(data_values, input)
  
  ## ---- FILTER SUMMARY REACTIVE ----------------------------------------------
  get_filter_summary <- create_filter_summary_reactive(data_values, get_filtered_data, input)
  
  ## ---- DATA LOAD OBSERVER ---------------------------------------------------
  # Update filter widgets when data loads
  observe({
    if (isTRUE(data_values$data_loaded) && !is.null(data_values$processed_data)) {
      update_filter_widgets(session, data_values$processed_data)
    }
  })
  
  ## ---- FILTER RESET HANDLER -------------------------------------------------
  observeEvent(input$reset_filters, {
    reset_all_filters(session, data_values$processed_data)
  })
  
  ## ---- FILTER APPLY HANDLER -------------------------------------------------
  observeEvent(input$apply_filters, {
    filter_values <- extract_filter_values(input)
    
    if (are_filters_active(filter_values)) {
      log_app_event("ui", "INFO", "Filters applied by user")
      showNotification("Filters applied", type = "message", duration = 2)
    } else {
      showNotification("No filters to apply", type = "warning", duration = 2)
    }
  })
  
  ## ---- TAB NAVIGATION HANDLER -----------------------------------------------
  handle_tab_navigation(input, session)
  
  ## ---- SIDEBAR TOGGLE HANDLER -----------------------------------------------
  observeEvent(input$toggle_filters, {
    toggle_sidebar(session)
  })
  
  ## ---- FILTER SUMMARY OUTPUT ------------------------------------------------
  output$filter_summary_text <- renderText({
    get_filter_summary()
  })
  
  ## ---- ACTIVE FILTERS DISPLAY -----------------------------------------------
  output$active_filters_display <- renderUI({
    filter_values <- extract_filter_values(input)
    
    if (!are_filters_active(filter_values)) {
      return(p(class = "text-muted", "No active filters"))
    }
    
    badges <- list()
    
    if (!is.null(filter_values$country) && length(filter_values$country) > 0) {
      badges <- c(badges, list(
        create_badge(paste(length(filter_values$country), "countries"), "primary")
      ))
    }
    
    if (!is.null(filter_values$virus_type) && length(filter_values$virus_type) > 0) {
      badges <- c(badges, list(
        create_badge(paste(length(filter_values$virus_type), "virus types"), "success")
      ))
    }
    
    if (!is.null(filter_values$host) && length(filter_values$host) > 0) {
      badges <- c(badges, list(
        create_badge(paste(length(filter_values$host), "hosts"), "info")
      ))
    }
    
    if (!is.null(filter_values$quality) && length(filter_values$quality) > 0) {
      badges <- c(badges, list(
        create_badge(paste(length(filter_values$quality), "quality"), "warning")
      ))
    }
    
    div(class = "active-filters", badges)
  })
  
  ## ---- PERFORMANCE MONITORING -----------------------------------------------
  # Monitor filter application performance
  observe({
    filter_values <- extract_filter_values(input)
    
    if (are_filters_active(filter_values)) {
      filter_start <- Sys.time()
      filtered_data <- get_filtered_data()
      filter_time <- as.numeric(difftime(Sys.time(), filter_start, units = "secs"))
      
      if (filter_time > 1) {
        log_app_event("ui", "WARN", 
                      paste("Slow filter operation:", round(filter_time, 2), "seconds"))
      }
    }
  })
  
  ## ---- SESSION CLEANUP ------------------------------------------------------
  session$onSessionEnded(function() {
    log_app_event("ui", "INFO", "UI module session ended")
    # Clean up UI state
    init_ui_state()
  })
  
  log_app_event("ui", "INFO", "UI module server setup completed")
  
  # Return reactive expressions for use by other modules
  return(list(
    filtered_data = get_filtered_data,
    filter_summary = get_filter_summary,
    filter_values = reactive(extract_filter_values(input))
  ))
}

## ---- MODULE EXPORTS ---------------------------------------------------------
# Functions exported for use by other modules:
# - build_dashboard_ui()
# - create_filter_panel()
# - apply_data_filters()
# - ui_server()

log_app_event("ui", "INFO", "UI module server functions loaded")