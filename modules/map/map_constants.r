# MAP CONSTANTS
# Purpose: Module-specific constants and configuration
# Contains:
# - Map display defaults
# - Coordinate bounds
# - Color palette definitions
# - Clustering thresholds

# ---- MODULE METADATA -----------------------------------------------------------
MAP_MODULE <- list(
  name = "MAP",
  version = "1.0.0"
)

# ---- MAP DISPLAY DEFAULTS ------------------------------------------------------
MAP_DEFAULTS <- list(
  center_lat = -15,       # South America focus for FMDV
  center_lng = -60,
  default_zoom = 3,
  min_zoom = 1,
  max_zoom = 18
)

# ---- COORDINATE VALIDATION BOUNDS ----------------------------------------------
COORD_BOUNDS <- list(
  lat_min = -90, 
  lat_max = 90,
  lon_min = -180, 
  lon_max = 180
)

# ---- COLOR PALETTE CONFIGURATIONS ----------------------------------------------
COLOR_PALETTES <- list(
  categorical = list(
    small = c("#1f77b4", "#ff7f0e", "#2ca02c"),  # 3 colors
    medium = "Set2",                               # 8 colors (RColorBrewer)
    large = "rainbow"                              # Unlimited colors
  ),
  continuous = list(
    viridis = "viridis",
    plasma = "plasma", 
    inferno = "inferno",
    magma = "magma"
  )
)

# ---- CLUSTERING CONFIGURATION --------------------------------------------------
CLUSTERING_CONFIG <- list(
  auto_cluster_threshold = 100,  # Auto-enable clustering above this many points
  max_individual_markers = 500,  # Force clustering above this limit
  cluster_options = list(
    spiderfyOnMaxZoom = TRUE,
    showCoverageOnHover = TRUE,
    zoomToBoundsOnClick = TRUE,
    maxClusterRadius = 80
  )
)

# ---- MARKER DISPLAY OPTIONS ----------------------------------------------------
MARKER_OPTIONS <- list(
  default_radius = 8,
  default_color = "#1f77b4",
  border_color = "#000000",
  border_weight = 1,
  fill_opacity = 0.8
)

# ---- MAP BASE LAYERS -----------------------------------------------------------
BASE_LAYERS <- list(
  default = "OpenStreetMap",
  options = c(
    "OpenStreetMap",
    "CartoDB Light",
    "Satellite",
    "Topographic"
  )
)

# ---- HELPER FUNCTIONS ----------------------------------------------------------
#' Handle errors specific to map module
#' @param error Error object from tryCatch
#' @param operation Character, what operation was being performed
#' @param return_value Any, what to return on error
#' @return return_value parameter
handle_map_error <- function(error, operation, return_value = NULL) {
  if (exists("handle_app_error", envir = .GlobalEnv)) {
    handle_app_error(error, "map", operation)
  } else {
    log_app_event("map", "ERROR", paste("Error in", operation, ":", error$message))
  }
  return(return_value)
}

# ---- MAP STATE ENVIRONMENT -----------------------------------------------------
# Module-level state for performance tracking
map_state_env <- new.env(parent = emptyenv())
map_state_env$render_count <- 0
map_state_env$last_render_time <- NA
map_state_env$cached_palettes <- list()

#' Initialize map performance metrics
init_map_metrics <- function() {
  map_state_env$render_count <- 0
  map_state_env$last_render_time <- Sys.time()
  map_state_env$cached_palettes <- list()
  log_app_event("map", "DEBUG", "Map performance metrics initialized")
}

#' Record map rendering performance
#' @param render_time Numeric, time taken to render map
record_map_performance <- function(render_time) {
  map_state_env$render_count <- map_state_env$render_count + 1
  map_state_env$last_render_time <- render_time
  
  log_app_event("map", "DEBUG", 
               paste("Map render", map_state_env$render_count, 
                     "completed in", round(render_time, 3), "seconds"))
}

log_app_event("map", "INFO", "Map constants loaded")