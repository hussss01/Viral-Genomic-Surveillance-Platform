# MAP UI COMPONENTS
# Purpose: User interface elements for map module
# Contains:
# - Map control panels
# - Filter inputs
# - Display options

# Note: Main map UI is typically in ui_module.r
# This file contains helper functions for dynamic UI elements

#' Create map filter controls
#' @param data Data frame with data for filter options
#' @return tagList with filter inputs
create_map_filters <- function(data) {
  filter_options <- get_map_filter_options(data)
  
  tagList(
    selectInput(
      "continent_filter",
      "Filter by Continent:",
      choices = filter_options$continents,
      selected = "All"
    ),
    
    selectInput(
      "host_filter",
      "Filter by Host:",
      choices = filter_options$hosts,
      selected = "All"
    ),
    
    selectInput(
      "country_filter",
      "Filter by Country:",
      choices = filter_options$countries,
      selected = "All"
    )
  )
}

#' Create map display options
#' @param data Data frame with data for color options
#' @return tagList with display controls
create_map_display_options <- function(data) {
  filter_options <- get_map_filter_options(data)
  
  tagList(
    h5("Display Options"),
    
    selectInput(
      "map_color_by",
      "Color markers by:",
      choices = filter_options$color_variables,
      selected = "continent"
    ),
    
    checkboxInput(
      "cluster_markers",
      "Cluster markers",
      value = FALSE
    )
  )
}

log_app_event("map", "INFO", "Map UI components loaded")