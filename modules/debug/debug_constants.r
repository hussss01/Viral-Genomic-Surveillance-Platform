# DEBUG CONSTANTS
# Purpose: Module-specific constants and configuration
# Contains:
# - Performance thresholds
# - Memory limits
# - Log levels and settings
# - Test parameters

# ---- MODULE METADATA -----------------------------------------------------------
DEBUG_CONSTANTS <- list(
  module_name = "DEBUG",
  module_version = "1.0.0"
)

# ---- PERFORMANCE THRESHOLDS ----------------------------------------------------
# Timing thresholds in milliseconds
PERFORMANCE_THRESHOLDS <- list(
  excellent = 100,
  good = 500,
  acceptable = 1000,
  poor = 2000
)

# Memory thresholds in MB
MEMORY_THRESHOLDS <- list(
  low = 50,
  medium = 100,
  high = 200,
  critical = 500
)

# ---- LOGGING CONFIGURATION -----------------------------------------------------
LOG_LEVELS <- c("DEBUG", "INFO", "WARN", "ERROR")
DEFAULT_LOG_LEVEL <- "INFO"

# Display limits
MAX_DEBUG_ROWS <- 100
MAX_LOG_ENTRIES <- 500
DEBUG_SAMPLE_SIZE <- 10

# ---- TEST DATA CONFIGURATION ---------------------------------------------------
# Test locations for coordinate matching validation
COORD_TEST_LOCATIONS <- c(
  "Ethiopia: Addis Ababa",
  "United Kingdom: Hampshire", 
  "Nigeria: Kanke, Plateau State",
  "Brazil",
  "Egypt",
  "State of Palestine: Nablus, West Bank",
  "Argentina: Buenos Aires",
  "China: Guangzhou"
)

# Test data generation parameters
TEST_DATA_SIZES <- c(10, 50, 100, 500, 1000)
DEFAULT_TEST_SIZE <- 50

# ---- UI REFRESH INTERVALS ------------------------------------------------------
# All intervals in milliseconds
REFRESH_INTERVALS <- list(
  performance = 5000,   # 5 seconds
  memory = 10000,       # 10 seconds
  system = 30000        # 30 seconds
)

# ---- CRITICAL PACKAGES ---------------------------------------------------------
# Packages to monitor and report versions
CRITICAL_PACKAGES <- c(
  "shiny", 
  "shinydashboard", 
  "DT", 
  "leaflet", 
  "plotly", 
  "dplyr", 
  "ggplot2", 
  "rnaturalearth", 
  "sf"
)

# Optional performance packages
OPTIONAL_PACKAGES <- c("pryr", "profvis")

# ---- HELPER FUNCTIONS ----------------------------------------------------------
#' Log debug messages
#' @param message Character, message to log
#' @param level Character, log level
log_debug <- function(message, level = "INFO") {
  if (exists("debug_log")) {
    debug_log(message, level, DEBUG_CONSTANTS$module_name)
  } else if (exists("log_app_event")) {
    log_app_event("debug", level, message)
  } else {
    timestamp <- format(Sys.time(), "%H:%M:%S.%OS3")
    cat(paste0("[", timestamp, "] [", level, "] [", 
               DEBUG_CONSTANTS$module_name, "] ", message, "\n"))
  }
}

#' Handle debug module errors
#' @param error Error object from tryCatch
#' @param context Character, operation context
#' @return List with error details
handle_debug_error <- function(error, context = "debug operation") {
  error_msg <- paste("Debug module error in", context, ":", error$message)
  log_app_event("debug", "ERROR", error_msg)
  
  list(
    type = "error",
    message = paste("Debug error:", context),
    technical_details = error$message,
    timestamp = Sys.time()
  )
}

#' Validate debug inputs
#' @param ... Named inputs to validate
#' @return Logical, TRUE if valid
validate_debug_inputs <- function(...) {
  inputs <- list(...)
  
  tryCatch({
    for (input_name in names(inputs)) {
      input_value <- inputs[[input_name]]
      
      # Check for NULL values
      if (is.null(input_value)) {
        log_app_event("debug", "WARN", 
                     paste("Debug input", input_name, "is NULL"))
        return(FALSE)
      }
      
      # Validate log level
      if (grepl("_level$", input_name) && !input_value %in% LOG_LEVELS) {
        log_app_event("debug", "WARN", paste("Invalid log level:", input_value))
        return(FALSE)
      }
      
      # Validate size parameters
      if (grepl("_size$", input_name) && 
          (!is.numeric(input_value) || input_value <= 0)) {
        log_app_event("debug", "WARN", paste("Invalid size parameter:", input_value))
        return(FALSE)
      }
    }
    
    TRUE
  }, error = function(e) {
    handle_debug_error(e, "input validation")
    FALSE
  })
}

log_app_event("debug", "INFO", "Debug constants loaded")