# UI MODULE CONSTANTS AND CONFIGURATION
# Purpose: Configuration, themes, and UI element definitions
# Contains:
# - UI configuration settings
# - Color themes and styling
# - Tab definitions
# - Icon mappings
# - Filter configurations
# - Help text definitions

## ---- UI CONFIGURATION -------------------------------------------------------
# Core UI settings
UI_CONFIG <- list(
  app_title = "Viral Strain Analysis Dashboard",
  app_subtitle = "Interactive analysis of viral outbreak sequences",
  version = "2.0.0",
  theme = "flatly",  # Bootswatch theme
  
  # Layout settings
  sidebar_width = 300,
  sidebar_collapsed_width = 50,
  content_padding = 20,
  
  # Table settings
  default_page_length = 25,
  page_length_options = c(10, 25, 50, 100, 500),
  
  # Map settings
  default_zoom = 2,
  default_center_lat = 20,
  default_center_lon = 0,
  
  # Performance
  enable_progressive_loading = TRUE,
  debounce_delay_ms = 500
)

## ---- COLOR SCHEMES ----------------------------------------------------------
# Consistent color palette for the application
UI_COLORS <- list(
  # Brand colors
  primary = "#3498db",
  secondary = "#95a5a6",
  success = "#2ecc71",
  danger = "#e74c3c",
  warning = "#f39c12",
  info = "#1abc9c",
  
  # Background colors
  background_light = "#f8f9fa",
  background_dark = "#2c3e50",
  
  # Text colors
  text_primary = "#2c3e50",
  text_secondary = "#7f8c8d",
  text_light = "#ffffff",
  
  # Border colors
  border_light = "#dee2e6",
  border_dark = "#495057",
  
  # Status colors
  loading = "#3498db",
  error = "#e74c3c",
  success = "#2ecc71",
  
  # Visualization colors (matching temporal/map modules)
  viz_primary = "#1f77b4",
  viz_secondary = "#ff7f0e",
  viz_categorical = c("#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd")
)

## ---- TAB DEFINITIONS --------------------------------------------------------
# Main application tabs configuration
APP_TABS <- list(
  data_table = list(
    id = "data_table",
    label = "Data Table",
    icon = "table",
    description = "Browse and filter sequence data"
  ),
  
  geographic_map = list(
    id = "geographic_map",
    label = "Geographic Map",
    icon = "globe",
    description = "Visualize geographic distribution"
  ),
  
  temporal_analysis = list(
    id = "temporal_analysis",
    label = "Temporal Analysis",
    icon = "chart-line",
    description = "Analyze temporal patterns"
  ),
  
  phylogenetic = list(
    id = "phylogenetic",
    label = "Phylogenetic Analysis",
    icon = "project-diagram",
    description = "Build and visualize phylogenetic trees"
  ),
 
  auspice_viewer = list(
  id = "auspice_viewer",
  label = "Auspice Viewer",
  icon = "eye",
  description = "Browse and load previous phylogenetic results"
  ),
  
  debug_panel = list(
    id = "debug_panel",
    label = "Debug",
    icon = "bug",
    description = "System diagnostics and debugging"
  )
)

## ---- ICON MAPPINGS ----------------------------------------------------------
# Font Awesome icon mappings for common elements
UI_ICONS <- list(
  # Navigation
  home = "home",
  back = "arrow-left",
  forward = "arrow-right",
  
  # Actions
  download = "download",
  upload = "upload",
  refresh = "sync-alt",
  search = "search",
  filter = "filter",
  clear = "times-circle",
  save = "save",
  
  # Data
  table = "table",
  chart = "chart-bar",
  map = "map-marked-alt",
  tree = "project-diagram",
  
  # Status
  loading = "spinner",
  success = "check-circle",
  error = "exclamation-triangle",
  warning = "exclamation-circle",
  info = "info-circle",
  
  # User
  user = "user",
  login = "sign-in-alt",
  logout = "sign-out-alt",
  
  # Settings
  settings = "cog",
  help = "question-circle",
  
  # Quality flags
  complete = "check-circle",
  incomplete = "circle",
  coordinates = "map-marker-alt",
  date = "calendar",
  publication = "file-alt"
)

## ---- FILTER CONFIGURATIONS --------------------------------------------------
# Filter widget configurations
FILTER_CONFIG <- list(
  # Country filter
  country = list(
    label = "Country",
    placeholder = "Select countries...",
    multiple = TRUE,
    search = TRUE
  ),
  
  # Virus type filter
  virus_type = list(
    label = "Virus Type",
    placeholder = "Select virus types...",
    multiple = TRUE,
    search = TRUE
  ),
  
  # Host filter
  host = list(
    label = "Host Species",
    placeholder = "Select hosts...",
    multiple = TRUE,
    search = TRUE
  ),
  
  # Date range filter
  date_range = list(
    label = "Date Range",
    format = "yyyy-mm-dd",
    separator = " to "
  ),
  
  # Year range filter
  year_range = list(
    label = "Year Range",
    min = 1950,
    max = as.numeric(format(Sys.Date(), "%Y")),
    step = 1
  ),
  
  # Continent filter
  continent = list(
    label = "Continent",
    placeholder = "Select continents...",
    multiple = TRUE
  ),
  
  # Quality filters
  quality = list(
    label = "Data Quality",
    options = c(
      "Complete metadata" = "complete",
      "Has coordinates" = "coordinates",
      "Has PubMed ID" = "pubmed",
      "Valid date" = "date"
    )
  )
)

## ---- HELP TEXT DEFINITIONS --------------------------------------------------
# Help text and tooltips for UI elements
HELP_TEXT <- list(
  # Data table
  data_table_info = "Browse, search, and filter viral sequence data. Click column headers to sort. Use the search box to filter across all columns.",
  
  # Geographic map
  map_info = "Interactive map showing geographic distribution of sequences. Click markers for details. Use zoom controls to navigate.",
  
  # Temporal analysis
  temporal_info = "Analyze temporal patterns in sequence collection. View trends by year, month, or quarter.",
  
  # Phylogenetic
  phylo_info = "Build phylogenetic trees from selected sequences using Augur pipeline. Results displayed in interactive Auspice viewer.",
  
  # Filters
  filter_info = "Apply filters to narrow down the dataset. Multiple selections act as OR conditions within a filter, AND conditions between filters.",
  
  # Quality flags
  quality_info = "Quality indicators show data completeness: coordinates, dates, PubMed references, and metadata availability.",
  
  # Authentication
  auth_info = "Log in to access the full application features and data.",
  
  # Performance
  performance_info = "Large datasets may take time to load. Use filters to reduce the data size for better performance."
)

## ---- NOTIFICATION SETTINGS --------------------------------------------------
# Configuration for notification messages
NOTIFICATION_CONFIG <- list(
  # Duration in seconds
  duration_short = 3,
  duration_medium = 5,
  duration_long = 10,
  duration_persistent = NULL,
  
  # Position
  position = "top-right",
  
  # Auto-close
  close_button = TRUE,
  
  # Types
  types = c("default", "message", "warning", "error")
)

## ---- RESPONSIVE BREAKPOINTS -------------------------------------------------
# Responsive design breakpoints
BREAKPOINTS <- list(
  xs = 576,   # Extra small devices (phones)
  sm = 768,   # Small devices (tablets)
  md = 992,   # Medium devices (desktops)
  lg = 1200,  # Large devices (large desktops)
  xl = 1400   # Extra large devices
)

## ---- ERROR HANDLING ---------------------------------------------------------
#' Handle errors specific to UI module
#' @param error Error object from tryCatch
#' @param operation Character, what operation was being performed
#' @param return_value Any, what to return on error
#' @return The specified return value
handle_ui_error <- function(error, operation, return_value = NULL) {
  if (exists("handle_app_error", envir = .GlobalEnv)) {
    handle_app_error(error, "ui", operation)
  } else {
    log_app_event("ui", "ERROR", paste("Error in", operation, ":", error$message))
  }
  return(return_value)
}

## ---- UI STATE MANAGEMENT ----------------------------------------------------
# Module-level state for UI tracking
ui_state_env <- new.env(parent = emptyenv())
ui_state_env$active_tab <- "data_table"
ui_state_env$sidebar_collapsed <- FALSE
ui_state_env$filters_active <- list()

#' Initialize UI state
init_ui_state <- function() {
  ui_state_env$active_tab <- "data_table"
  ui_state_env$sidebar_collapsed <- FALSE
  ui_state_env$filters_active <- list()
  log_app_event("ui", "DEBUG", "UI state initialized")
}

#' Get current active tab
#' @return Character, active tab ID
get_active_tab <- function() {
  ui_state_env$active_tab %||% "data_table"
}

#' Set active tab
#' @param tab_id Character, tab ID to activate
set_active_tab <- function(tab_id) {
  ui_state_env$active_tab <- tab_id
  log_app_event("ui", "DEBUG", paste("Active tab set to:", tab_id))
}

## ---- MODULE INITIALIZATION --------------------------------------------------
log_app_event("ui", "INFO", "UI module constants loaded successfully")