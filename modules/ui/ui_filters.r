# UI FILTER COMPONENTS
# Purpose: Filter widget builders and filter processing
# Contains:
# - Filter widget creation
# - Filter value extraction
# - Data filtering logic
# - Filter state management
# - Filter reset functionality

## ---- FILTER WIDGET BUILDERS -------------------------------------------------
#' Create country filter widget
#' @param data Data frame with country data
#' @param input_id Character, input ID
#' @return Shiny UI element
create_country_filter <- function(data, input_id = "filter_country") {
  if (is.null(data) || !"iso3c" %in% names(data)) {
    return(NULL)
  }
  
  countries <- sort(unique(data$iso3c[!is.na(data$iso3c)]))
  
  if (length(countries) == 0) {
    return(p(class = "text-muted", "No countries available"))
  }
  
  # Get country names for display
  country_labels <- suppressWarnings(
    countrycode::countrycode(countries, "iso3c", "country.name")
  )
  country_choices <- setNames(countries, 
                              ifelse(is.na(country_labels), countries, country_labels))
  
  selectInput(
    inputId = input_id,
    label = FILTER_CONFIG$country$label,
    choices = country_choices,
    selected = NULL,
    multiple = FILTER_CONFIG$country$multiple,
    selectize = TRUE,
    width = "100%"
  )
}

#' Create virus type filter widget
#' @param data Data frame with virus type data
#' @param input_id Character, input ID
#' @return Shiny UI element
create_virus_type_filter <- function(data, input_id = "filter_virus_type") {
  if (is.null(data) || !"virus_type" %in% names(data)) {
    return(NULL)
  }
  
  virus_types <- sort(unique(data$virus_type[
    !is.na(data$virus_type) & data$virus_type != "Unknown"
  ]))
  
  if (length(virus_types) == 0) {
    return(p(class = "text-muted", "No virus types available"))
  }
  
  selectInput(
    inputId = input_id,
    label = FILTER_CONFIG$virus_type$label,
    choices = virus_types,
    selected = NULL,
    multiple = FILTER_CONFIG$virus_type$multiple,
    selectize = TRUE,
    width = "100%"
  )
}

#' Create host filter widget
#' @param data Data frame with host data
#' @param input_id Character, input ID
#' @return Shiny UI element
create_host_filter <- function(data, input_id = "filter_host") {
  if (is.null(data) || !"host" %in% names(data)) {
    return(NULL)
  }
  
  hosts <- sort(unique(data$host[
    !is.na(data$host) & data$host != "Unknown"
  ]))
  
  if (length(hosts) == 0) {
    return(p(class = "text-muted", "No hosts available"))
  }
  
  selectInput(
    inputId = input_id,
    label = FILTER_CONFIG$host$label,
    choices = hosts,
    selected = NULL,
    multiple = FILTER_CONFIG$host$multiple,
    selectize = TRUE,
    width = "100%"
  )
}

#' Create continent filter widget
#' @param data Data frame with continent data
#' @param input_id Character, input ID
#' @return Shiny UI element
create_continent_filter <- function(data, input_id = "filter_continent") {
  if (is.null(data) || !"continent" %in% names(data)) {
    return(NULL)
  }
  
  continents <- sort(unique(data$continent[
    !is.na(data$continent) & data$continent != "Unknown"
  ]))
  
  if (length(continents) == 0) {
    return(p(class = "text-muted", "No continents available"))
  }
  
  selectInput(
    inputId = input_id,
    label = FILTER_CONFIG$continent$label,
    choices = continents,
    selected = NULL,
    multiple = FILTER_CONFIG$continent$multiple,
    selectize = TRUE,
    width = "100%"
  )
}

#' Create date range filter widget
#' @param data Data frame with date data
#' @param input_id Character, input ID
#' @return Shiny UI element
create_date_range_filter <- function(data, input_id = "filter_date_range") {
  if (is.null(data) || !"date" %in% names(data)) {
    return(NULL)
  }
  
  valid_dates <- data$date[!is.na(data$date)]
  
  if (length(valid_dates) == 0) {
    return(p(class = "text-muted", "No valid dates available"))
  }
  
  date_range <- range(valid_dates)
  
  dateRangeInput(
    inputId = input_id,
    label = FILTER_CONFIG$date_range$label,
    start = date_range[1],
    end = date_range[2],
    min = date_range[1],
    max = date_range[2],
    format = FILTER_CONFIG$date_range$format,
    separator = FILTER_CONFIG$date_range$separator,
    width = "100%"
  )
}

#' Create year range slider filter
#' @param data Data frame with year data
#' @param input_id Character, input ID
#' @return Shiny UI element
create_year_range_filter <- function(data, input_id = "filter_year_range") {
  if (is.null(data) || !"year" %in% names(data)) {
    return(NULL)
  }
  
  valid_years <- data$year[!is.na(data$year)]
  
  if (length(valid_years) == 0) {
    return(p(class = "text-muted", "No valid years available"))
  }
  
  year_range <- range(valid_years)
  
  sliderInput(
    inputId = input_id,
    label = FILTER_CONFIG$year_range$label,
    min = year_range[1],
    max = year_range[2],
    value = year_range,
    step = FILTER_CONFIG$year_range$step,
    sep = "",
    width = "100%"
  )
}

#' Create quality filter checkboxes
#' @param input_id Character, input ID
#' @return Shiny UI element
create_quality_filter <- function(input_id = "filter_quality") {
  checkboxGroupInput(
    inputId = input_id,
    label = FILTER_CONFIG$quality$label,
    choices = FILTER_CONFIG$quality$options,
    selected = NULL,
    width = "100%"
  )
}

## ---- FILTER PANEL ASSEMBLY --------------------------------------------------
#' Create complete filter panel
#' @param data Data frame to create filters for
#' @return Shiny UI element
create_filter_panel <- function(data) {
  if (is.null(data) || !is.data.frame(data)) {
    return(div(
      class = "alert alert-warning",
      "No data available for filters"
    ))
  }
  
  tryCatch({
    div(
      class = "filter-panel",
      
      # Header
      h4("Data Filters", style = "margin-top: 0;"),
      p(class = "text-muted", "Filter the dataset using the controls below"),
      
      # Country filter
      create_country_filter(data),
      
      # Virus type filter
      create_virus_type_filter(data),
      
      # Host filter
      create_host_filter(data),
      
      # Continent filter
      create_continent_filter(data),
      
      # Date range filter
      create_date_range_filter(data),
      
      # Year range filter (alternative to date range)
      # create_year_range_filter(data),
      
      # Quality filters
      create_quality_filter(),
      
      hr(),
      
      # Filter actions
      div(
        class = "filter-actions",
        style = "margin-top: 15px;",
        actionButton(
          "apply_filters",
          "Apply Filters",
          icon = icon("filter"),
          class = "btn-primary btn-block"
        ),
        actionButton(
          "reset_filters",
          "Reset All",
          icon = icon("times-circle"),
          class = "btn-default btn-block",
          style = "margin-top: 5px;"
        )
      )
    )
    
  }, error = function(e) {
    handle_ui_error(e, "creating filter panel")
    div(class = "alert alert-danger", "Error creating filters")
  })
}

## ---- FILTER VALUE EXTRACTION ------------------------------------------------
#' Extract all filter values from input
#' @param input Shiny input object
#' @return List with filter values
extract_filter_values <- function(input) {
  list(
    country = input$filter_country,
    virus_type = input$filter_virus_type,
    host = input$filter_host,
    continent = input$filter_continent,
    date_range = input$filter_date_range,
    year_range = input$filter_year_range,
    quality = input$filter_quality
  )
}

#' Check if any filters are active
#' @param filter_values List of filter values from extract_filter_values()
#' @return Logical, TRUE if any filters are set
are_filters_active <- function(filter_values) {
  any(
    !is.null(filter_values$country) && length(filter_values$country) > 0,
    !is.null(filter_values$virus_type) && length(filter_values$virus_type) > 0,
    !is.null(filter_values$host) && length(filter_values$host) > 0,
    !is.null(filter_values$continent) && length(filter_values$continent) > 0,
    !is.null(filter_values$quality) && length(filter_values$quality) > 0
  )
}

## ---- DATA FILTERING LOGIC ---------------------------------------------------
#' Apply filters to data
#' @param data Data frame to filter
#' @param filter_values List of filter values
#' @return Filtered data frame
apply_data_filters <- function(data, filter_values) {
  if (is.null(data) || !is.data.frame(data) || nrow(data) == 0) {
    log_app_event("ui", "WARN", "No data to filter")
    return(data)
  }
  
  if (!are_filters_active(filter_values)) {
    log_app_event("ui", "DEBUG", "No filters active, returning unfiltered data")
    return(data)
  }
  
  log_app_event("ui", "DEBUG", "Applying filters to data")
  filtered <- data
  original_rows <- nrow(data)
  
  tryCatch({
    # Country filter
    if (!is.null(filter_values$country) && length(filter_values$country) > 0) {
      filtered <- filtered[filtered$iso3c %in% filter_values$country, ]
      log_app_event("ui", "DEBUG", 
                    paste("Country filter applied:", nrow(filtered), "rows remaining"))
    }
    
    # Virus type filter
    if (!is.null(filter_values$virus_type) && length(filter_values$virus_type) > 0) {
      filtered <- filtered[filtered$virus_type %in% filter_values$virus_type, ]
      log_app_event("ui", "DEBUG", 
                    paste("Virus type filter applied:", nrow(filtered), "rows remaining"))
    }
    
    # Host filter
    if (!is.null(filter_values$host) && length(filter_values$host) > 0) {
      filtered <- filtered[filtered$host %in% filter_values$host, ]
      log_app_event("ui", "DEBUG", 
                    paste("Host filter applied:", nrow(filtered), "rows remaining"))
    }
    
    # Continent filter
    if (!is.null(filter_values$continent) && length(filter_values$continent) > 0) {
      filtered <- filtered[filtered$continent %in% filter_values$continent, ]
      log_app_event("ui", "DEBUG", 
                    paste("Continent filter applied:", nrow(filtered), "rows remaining"))
    }
    
    # Date range filter
    if (!is.null(filter_values$date_range) && length(filter_values$date_range) == 2) {
      filtered <- filtered[
        !is.na(filtered$date) & 
        filtered$date >= filter_values$date_range[1] & 
        filtered$date <= filter_values$date_range[2],
      ]
      log_app_event("ui", "DEBUG", 
                    paste("Date range filter applied:", nrow(filtered), "rows remaining"))
    }
    
    # Year range filter (alternative to date range)
    if (!is.null(filter_values$year_range) && length(filter_values$year_range) == 2) {
      filtered <- filtered[
        !is.na(filtered$year) & 
        filtered$year >= filter_values$year_range[1] & 
        filtered$year <= filter_values$year_range[2],
      ]
      log_app_event("ui", "DEBUG", 
                    paste("Year range filter applied:", nrow(filtered), "rows remaining"))
    }
    
    # Quality filters
    if (!is.null(filter_values$quality) && length(filter_values$quality) > 0) {
      quality_mask <- rep(TRUE, nrow(filtered))
      
      if ("complete" %in% filter_values$quality && "complete_metadata" %in% names(filtered)) {
        quality_mask <- quality_mask & filtered$complete_metadata
      }
      if ("coordinates" %in% filter_values$quality && "has_coordinates" %in% names(filtered)) {
        quality_mask <- quality_mask & filtered$has_coordinates
      }
      if ("pubmed" %in% filter_values$quality && "has_pubmed" %in% names(filtered)) {
        quality_mask <- quality_mask & filtered$has_pubmed
      }
      if ("date" %in% filter_values$quality && "has_valid_date" %in% names(filtered)) {
        quality_mask <- quality_mask & filtered$has_valid_date
      }
      
      filtered <- filtered[quality_mask, ]
      log_app_event("ui", "DEBUG", 
                    paste("Quality filters applied:", nrow(filtered), "rows remaining"))
    }
    
    final_rows <- nrow(filtered)
    log_app_event("ui", "INFO", 
                  paste("Filtering complete:", original_rows, "->", final_rows, 
                        "rows (", round(100 * final_rows / original_rows, 1), "%)"))
    
    return(filtered)
    
  }, error = function(e) {
    handle_ui_error(e, "applying data filters", data)
  })
}

## ---- FILTER SUMMARY ---------------------------------------------------------
#' Generate filter summary text
#' @param filter_values List of filter values
#' @param original_count Integer, original row count
#' @param filtered_count Integer, filtered row count
#' @return Character, summary text
generate_filter_summary <- function(filter_values, original_count, filtered_count) {
  if (!are_filters_active(filter_values)) {
    return("No filters applied")
  }
  
  active_filters <- c()
  
  if (!is.null(filter_values$country) && length(filter_values$country) > 0) {
    active_filters <- c(active_filters, 
                       paste(length(filter_values$country), "countries"))
  }
  if (!is.null(filter_values$virus_type) && length(filter_values$virus_type) > 0) {
    active_filters <- c(active_filters, 
                       paste(length(filter_values$virus_type), "virus types"))
  }
  if (!is.null(filter_values$host) && length(filter_values$host) > 0) {
    active_filters <- c(active_filters, 
                       paste(length(filter_values$host), "hosts"))
  }
  if (!is.null(filter_values$quality) && length(filter_values$quality) > 0) {
    active_filters <- c(active_filters, 
                       paste(length(filter_values$quality), "quality filters"))
  }
  
  paste(
    "Showing", filtered_count, "of", original_count, "records",
    "(", paste(active_filters, collapse = ", "), "applied)"
  )
}

log_app_event("ui", "INFO", "UI filter components loaded")