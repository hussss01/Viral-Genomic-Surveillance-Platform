# DATA CACHE MANAGEMENT
# Purpose: Caching utilities for raw data, processed data, and coordinates
# Contains:
# - Cache environment setup
# - Cache configuration helpers
# - Cache storage and retrieval
# - Cache expiration logic
# - Cache clearing utilities

## ---- CACHE ENVIRONMENT ------------------------------------------------------
# Module-level cache environment
data_cache_env <- new.env(parent = emptyenv())

## ---- CACHE CONFIGURATION ----------------------------------------------------
#' Check if caching is enabled
#' @return Logical, TRUE if caching should be used
is_cache_enabled <- function() {
  if (exists("PERFORMANCE_CONFIG", envir = .GlobalEnv)) {
    isTRUE(PERFORMANCE_CONFIG$enable_caching)
  } else {
    FALSE  # Default to no caching if config unavailable
  }
}

#' Get cache timeout in seconds
#' @return Numeric, cache timeout or 0 if unlimited
get_cache_timeout <- function() {
  if (exists("PERFORMANCE_CONFIG", envir = .GlobalEnv)) {
    timeout_minutes <- PERFORMANCE_CONFIG$cache_timeout_minutes %||% 60
    as.numeric(timeout_minutes) * 60
  } else {
    3600  # Default 1 hour
  }
}

#' Check if cache entry has expired
#' @param expiry_time POSIXct, expiration timestamp or NULL for no expiry
#' @return Logical, TRUE if expired or invalid
is_cache_expired <- function(expiry_time) {
  if (is.null(expiry_time)) {
    return(FALSE)  # No expiry set
  }
  
  if (!inherits(expiry_time, "POSIXct")) {
    return(TRUE)  # Invalid expiry time
  }
  
  Sys.time() > expiry_time
}

## ---- RAW DATA CACHE ---------------------------------------------------------
#' Get cached raw data if available and valid
#' @param file_signature Character, current file signature
#' @return Data frame or NULL if cache invalid/unavailable
get_cached_raw_data <- function(file_signature) {
  if (!is_cache_enabled()) {
    return(NULL)
  }
  
  cached <- data_cache_env$raw_data
  
  if (is.null(cached)) {
    return(NULL)
  }
  
  # Check if signature matches
  if (!identical(cached$signature, file_signature)) {
    log_app_event("data", "DEBUG", "Raw data cache signature mismatch")
    return(NULL)
  }
  
  log_app_event("data", "DEBUG", "Using cached raw data")
  return(cached$data)
}

#' Store raw data in cache
#' @param data Data frame to cache
#' @param signature Character, file signature
set_cached_raw_data <- function(data, signature) {
  if (!is_cache_enabled()) {
    return(invisible(NULL))
  }
  
  data_cache_env$raw_data <- list(
    data = data,
    signature = signature,
    loaded_at = Sys.time()
  )
  
  log_app_event("data", "DEBUG", "Raw data cached")
  invisible(NULL)
}

## ---- PROCESSED DATA CACHE ---------------------------------------------------
#' Get cached processed data if available and valid
#' @param raw_signature Character, raw data signature
#' @return Data frame or NULL if cache invalid/unavailable
get_cached_processed_data <- function(raw_signature) {
  if (!is_cache_enabled()) {
    return(NULL)
  }
  
  cached <- data_cache_env$processed_data
  
  if (is.null(cached)) {
    return(NULL)
  }
  
  # Check if signature matches
  if (!identical(cached$signature, raw_signature)) {
    log_app_event("data", "DEBUG", "Processed data cache signature mismatch")
    return(NULL)
  }
  
  log_app_event("data", "DEBUG", "Using cached processed data")
  return(cached)
}

#' Store processed data in cache
#' @param data Data frame to cache
#' @param signature Character, raw data signature
#' @param load_time Numeric, processing time in seconds
#' @param coord_time Numeric, coordinate matching time in seconds
set_cached_processed_data <- function(data, signature, load_time, coord_time) {
  if (!is_cache_enabled()) {
    return(invisible(NULL))
  }
  
  data_cache_env$processed_data <- list(
    data = data,
    signature = signature,
    load_time = load_time,
    coord_time = coord_time,
    last_update = Sys.time()
  )
  
  log_app_event("data", "DEBUG", "Processed data cached")
  invisible(NULL)
}

## ---- COORDINATE CACHE -------------------------------------------------------
#' Get cached coordinates if available and not expired
#' @return Data frame with coordinates or NULL
get_cached_coordinates <- function() {
  if (!is_cache_enabled()) {
    return(NULL)
  }
  
  cached_coords <- data_cache_env$coords
  cache_expiry <- data_cache_env$coords_expires
  
  if (is.null(cached_coords)) {
    return(NULL)
  }
  
  # Check expiration
  if (is_cache_expired(cache_expiry)) {
    log_app_event("data", "DEBUG", "Coordinate cache expired")
    return(NULL)
  }
  
  log_app_event("data", "DEBUG", "Using cached coordinates")
  return(cached_coords)
}

#' Store coordinates in cache with expiration
#' @param coords Data frame with coordinate data
set_cached_coordinates <- function(coords) {
  if (!is_cache_enabled()) {
    return(invisible(NULL))
  }
  
  data_cache_env$coords <- coords
  
  cache_timeout <- get_cache_timeout()
  data_cache_env$coords_expires <- if (cache_timeout > 0) {
    Sys.time() + cache_timeout
  } else {
    NULL  # No expiration
  }
  
  log_app_event("data", "DEBUG", paste("Coordinates cached with", 
                                       if (cache_timeout > 0) paste(cache_timeout, "second timeout") else "no expiration"))
  invisible(NULL)
}

## ---- CACHE MANAGEMENT -------------------------------------------------------
#' Clear all data module caches
#' @param verbose Logical, log cache clearing
clear_data_cache <- function(verbose = TRUE) {
  if (verbose) {
    log_app_event("data", "INFO", "Clearing data module cache")
  }
  
  data_cache_env$coords <- NULL
  data_cache_env$coords_expires <- NULL
  data_cache_env$raw_data <- NULL
  data_cache_env$processed_data <- NULL
  
  gc()  # Force garbage collection
  
  if (verbose) {
    log_app_event("data", "INFO", "Cache cleared successfully")
  }
  
  invisible(NULL)
}

#' Get cache statistics
#' @return List with cache status information
get_cache_stats <- function() {
  list(
    enabled = is_cache_enabled(),
    timeout_seconds = get_cache_timeout(),
    has_raw_data = !is.null(data_cache_env$raw_data),
    has_processed_data = !is.null(data_cache_env$processed_data),
    has_coordinates = !is.null(data_cache_env$coords),
    coords_expires = data_cache_env$coords_expires,
    raw_data_loaded_at = if (!is.null(data_cache_env$raw_data)) {
      data_cache_env$raw_data$loaded_at
    } else {
      NULL
    },
    processed_data_updated_at = if (!is.null(data_cache_env$processed_data)) {
      data_cache_env$processed_data$last_update
    } else {
      NULL
    }
  )
}

#' Invalidate cache entries by type
#' @param type Character, cache type to invalidate ("raw", "processed", "coords", "all")
invalidate_cache <- function(type = "all") {
  if (type %in% c("raw", "all")) {
    data_cache_env$raw_data <- NULL
    log_app_event("data", "DEBUG", "Raw data cache invalidated")
  }
  
  if (type %in% c("processed", "all")) {
    data_cache_env$processed_data <- NULL
    log_app_event("data", "DEBUG", "Processed data cache invalidated")
  }
  
  if (type %in% c("coords", "all")) {
    data_cache_env$coords <- NULL
    data_cache_env$coords_expires <- NULL
    log_app_event("data", "DEBUG", "Coordinate cache invalidated")
  }
  
  invisible(NULL)
}

log_app_event("data", "INFO", "Data cache management functions loaded")