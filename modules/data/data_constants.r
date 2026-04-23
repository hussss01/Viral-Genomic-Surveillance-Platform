# DATA MODULE CONSTANTS AND CONFIGURATION
# Purpose: Configuration, validation rules, and error handling for data module
# Contains:
# - Required column definitions
# - Geographic coordinate bounds
# - Data quality thresholds
# - Date parsing formats
# - Error handling functions
# - Module state initialization

## ---- DEPENDENCIES -----------------------------------------------------------
# Geographic processing libraries
if (!requireNamespace("rnaturalearth", quietly = TRUE)) {
  stop("rnaturalearth package required for coordinate data")
}
if (!requireNamespace("sf", quietly = TRUE)) {
  stop("sf package required for spatial processing") 
}
if (!requireNamespace("countrycode", quietly = TRUE)) {
  stop("countrycode package required for country matching")
}
if (!requireNamespace("rnaturalearthdata", quietly = TRUE)) {
  stop("rnaturalearthdata package required (Natural Earth datasets). Install with install.packages('rnaturalearthdata').")
}

## ---- DATA VALIDATION CONSTANTS ----------------------------------------------
# Required columns that must be present in input data
REQUIRED_COLUMNS <- c("accession", "virus", "serotype", "date", "country")

## ---- GEOGRAPHIC BOUNDS ------------------------------------------------------
# Valid coordinate ranges for latitude and longitude
COORDINATE_BOUNDS <- list(
  lat_min = -90, 
  lat_max = 90,
  lon_min = -180, 
  lon_max = 180
)

## ---- DATA QUALITY THRESHOLDS ------------------------------------------------
# Thresholds for determining data quality issues
QUALITY_THRESHOLDS <- list(
  min_coordinate_coverage = 0.5,  # 50% of records should have coordinates
  max_duplicate_rate = 0.05,      # 5% duplicate tolerance
  min_date_coverage = 0.8         # 80% should have valid dates
)

## ---- DATE PARSING FORMATS ---------------------------------------------------
# Date formats to try when parsing date strings (in order of preference)
DATE_FORMATS <- c(
  "%Y-%m-%d", "%m/%d/%Y", "%d/%m/%Y", "%m-%d-%Y", "%d-%m-%Y",
  "%m/%d/%y", "%d/%m/%y", "%m-%d-%y", "%d-%m-%y",
  "%d-%b-%Y", "%d-%b-%y",
  "%Y-%m", "%Y"
)

## ---- CATEGORICAL MAPPINGS ---------------------------------------------------
# Standard mappings for host species normalization
HOST_MAPPINGS <- c(
  "Bovine" = "Cattle",
  "Bos Taurus" = "Cattle", 
  "Cow" = "Cattle",
  "Pig" = "Swine",
  "Porcine" = "Swine"
)

# Text columns that should be cleaned and trimmed
TEXT_COLUMNS <- c("isolate", "note", "pubmed_id")

## ---- UTILITY OPERATORS ------------------------------------------------------
# Null-or-NA coalescing operator
`%||%` <- function(x, y) {
  if (is.null(x)) return(y)
  if (is.atomic(x) && length(x) == 1 && is.na(x)) return(y)
  x
}

## ---- ERROR HANDLING ---------------------------------------------------------
#' Handle errors specific to data module
#' @param error Error object from tryCatch
#' @param operation Character, what operation was being performed
#' @param return_value Any, what to return on error (default: NULL)
#' @return The specified return value
handle_data_error <- function(error, operation, return_value = NULL) {
  log_app_event("data", "ERROR", paste(operation, ":", error$message))
  return_value
}

## ---- DATA STATE MANAGEMENT --------------------------------------------------
#' Initialize data module reactive values
#' @return reactiveValues object with standardized data state
init_data <- function() {
  log_app_event("data", "INFO", "Initializing data module state")
  
  reactiveValues(
    # Raw data from file
    raw_data = NULL,
    
    # Processed and enriched data
    processed_data = NULL,
    
    # Loading status flags
    data_loaded = FALSE,
    load_in_progress = FALSE,
    
    # Timing metrics
    last_update = NULL,
    load_time = NA_real_,
    coord_match_time = NA_real_,
    
    # Cache and quality info
    cache_used = FALSE,
    validation_issues = NULL,
    
    # Geographic enrichment results
    coordinate_match_rate = 0,
    unmatched_locations = character(0)
  )
}

## ---- FILE PATH CONFIGURATION ------------------------------------------------
#' Get the configured data file path
#' @return Character, path to the FMD data file
get_data_file_path <- function() {
  # Single source of truth for the app
  "data_in/data_in.csv"
}

## ---- DATA SIGNATURE HELPERS -------------------------------------------------
#' Generate cache signature from file info
#' @param file_path Character, path to data file
#' @return Character, unique signature or NULL if file doesn't exist
generate_file_signature <- function(file_path) {
  if (!file.exists(file_path)) {
    return(NULL)
  }
  
  tryCatch({
    file_info <- file.info(file_path)
    paste(file_info$mtime, file_info$size, sep = "::")
  }, error = function(e) {
    log_app_event("data", "WARN", paste("Could not generate file signature:", e$message))
    return(NULL)
  })
}

#' Check if signature matches cached signature
#' @param new_sig Character, new file signature
#' @param cached_sig Character, cached signature
#' @return Logical, TRUE if signatures match
signatures_match <- function(new_sig, cached_sig) {
  !is.null(new_sig) && !is.null(cached_sig) && identical(new_sig, cached_sig)
}

## ---- MODULE INITIALIZATION --------------------------------------------------
log_app_event("data", "INFO", "Data module constants loaded successfully")