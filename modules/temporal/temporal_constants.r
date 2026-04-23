# TEMPORAL MODULE CONSTANTS AND CONFIGURATION
# Purpose: Configuration, thresholds, colors, and error handling for temporal analysis
# Contains:
# - Temporal analysis configuration
# - Color schemes for visualizations
# - Time aggregation options
# - Statistical thresholds
# - Error handling functions
# - Module state management
# - Performance tracking

## ---- DEPENDENCIES -----------------------------------------------------------
if (!requireNamespace("ggplot2", quietly = TRUE)) {
  stop("ggplot2 package required for temporal plots")
}
if (!requireNamespace("plotly", quietly = TRUE)) {
  stop("plotly package required for interactive temporal visualizations")
}
if (!requireNamespace("dplyr", quietly = TRUE)) {
  stop("dplyr package required for temporal data processing")
}

## ---- TEMPORAL CONFIGURATION -------------------------------------------------
# Core temporal analysis settings
TEMPORAL_CONFIG <- list(
  min_year = 1950,              # Minimum plausible year for outbreak data
  max_year = as.numeric(format(Sys.Date(), "%Y")) + 1,  # Allow one year in future
  default_time_span = 10,       # Default years to display if too much data
  min_sequences_for_trend = 5,  # Minimum sequences needed for trend analysis
  trend_smoothing_span = 0.3    # LOESS smoothing parameter
)

## ---- COLOR SCHEMES ----------------------------------------------------------
# Consistent color palettes for temporal visualizations
TEMPORAL_COLORS <- list(
  primary = "#1f77b4",          # Primary blue
  secondary = "#ff7f0e",        # Orange
  success = "#2ca02c",          # Green
  warning = "#d62728",          # Red
  categorical = c("#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd", 
                  "#8c564b", "#e377c2", "#7f7f7f", "#bcbd22", "#17becf"),
  gradient = c("#440154", "#31688e", "#35b779", "#fde725")  # Viridis-like
)

## ---- TIME AGGREGATION OPTIONS -----------------------------------------------
# Supported time aggregation levels
TIME_AGGREGATIONS <- list(
  year = list(
    format = "%Y",
    label = "Year",
    group_by = "year"
  ),
  quarter = list(
    format = "%Y-Q%q",
    label = "Quarter", 
    group_by = "year_quarter"
  ),
  month = list(
    format = "%Y-%m",
    label = "Month",
    group_by = "month_year"
  )
)

## ---- STATISTICAL THRESHOLDS -------------------------------------------------
# Thresholds for statistical analysis and outbreak detection
STATS_THRESHOLDS <- list(
  outbreak_threshold = 10,      # Sequences per time unit indicating outbreak
  seasonal_min_years = 3,       # Minimum years needed for seasonality analysis
  trend_significance = 0.05     # P-value threshold for trend significance
)

## ---- ERROR HANDLING ---------------------------------------------------------
#' Handle errors specific to temporal module
#' @param error Error object from tryCatch
#' @param operation Character, what operation was being performed
#' @param return_value Any, what to return on error
#' @return The specified return value
handle_temporal_error <- function(error, operation, return_value = NULL) {
  if (exists("handle_app_error", envir = .GlobalEnv)) {
    handle_app_error(error, "temporal", operation)
  } else {
    log_app_event("temporal", "ERROR", paste("Error in", operation, ":", error$message))
  }
  return(return_value)
}

## ---- MODULE STATE MANAGEMENT ------------------------------------------------
# Module-level state for caching and performance tracking
temporal_state_env <- new.env(parent = emptyenv())
temporal_state_env$cached_aggregations <- list()
temporal_state_env$plot_render_times <- list()
temporal_state_env$last_data_signature <- NULL

#' Initialize temporal analysis metrics
#' @description Resets all temporal module state and performance tracking
init_temporal_metrics <- function() {
  temporal_state_env$cached_aggregations <- list()
  temporal_state_env$plot_render_times <- list()
  temporal_state_env$last_data_signature <- NULL
  log_app_event("temporal", "DEBUG", "Temporal analysis metrics initialized")
}

#' Record temporal plot performance
#' @param plot_name Character, name of the plot
#' @param render_time Numeric, time taken to render in seconds
record_temporal_performance <- function(plot_name, render_time) {
  temporal_state_env$plot_render_times[[plot_name]] <- list(
    time = render_time,
    timestamp = Sys.time()
  )
  
  log_app_event("temporal", "DEBUG", 
                paste("Plot", plot_name, "rendered in", round(render_time, 3), "seconds"))
}

#' Get cached aggregation if available
#' @param cache_key Character, unique key for cached data
#' @return Cached data frame or NULL if not found
get_cached_aggregation <- function(cache_key) {
  temporal_state_env$cached_aggregations[[cache_key]]
}

#' Store aggregation in cache
#' @param cache_key Character, unique key for cached data
#' @param data Data frame to cache
set_cached_aggregation <- function(cache_key, data) {
  temporal_state_env$cached_aggregations[[cache_key]] <- data
  log_app_event("temporal", "DEBUG", paste("Cached aggregation:", cache_key))
}

#' Clear temporal module cache
#' @description Useful when data has been updated
clear_temporal_cache <- function() {
  temporal_state_env$cached_aggregations <- list()
  log_app_event("temporal", "DEBUG", "Temporal cache cleared")
}

## ---- VALIDATION HELPERS -----------------------------------------------------
#' Check if temporal data has required columns
#' @param data Data frame to validate
#' @return Logical, TRUE if valid
has_temporal_columns <- function(data) {
  if (is.null(data) || !is.data.frame(data)) {
    return(FALSE)
  }
  "date" %in% names(data)
}

#' Check if data has sufficient records for analysis
#' @param data Data frame to check
#' @param min_records Integer, minimum required records
#' @return Logical, TRUE if sufficient
has_sufficient_data <- function(data, min_records = 1) {
  !is.null(data) && is.data.frame(data) && nrow(data) >= min_records
}

## ---- MODULE INITIALIZATION --------------------------------------------------
log_app_event("temporal", "INFO", "Temporal module constants loaded successfully")