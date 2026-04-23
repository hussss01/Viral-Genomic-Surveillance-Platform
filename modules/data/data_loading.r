# DATA LOADING FUNCTIONS
# Purpose: CSV file loading with validation and caching
# Contains:
# - Robust CSV parsing
# - File validation
# - Cache integration
# - Column normalization
# - Basic data cleaning

## ---- ROBUST CSV LOADING -----------------------------------------------------
#' Load FMD data with robust error handling
#' @param file_path Character, path to CSV file
#' @return Data frame or NULL on error
load_fmd_data_robust <- function(file_path) {
  if (!file.exists(file_path)) {
    log_app_event("data", "ERROR", paste("Data file not found:", file_path))
    return(NULL)
  }
  
  tryCatch({
    # Read CSV with robust settings
    df <- read.csv(
      file_path, 
      stringsAsFactors = FALSE,
      na.strings = c("", "NA", "NULL"),
      strip.white = TRUE
    )
    
    # Validate non-empty
    if (!nrow(df)) {
      log_app_event("data", "ERROR", "CSV file is empty")
      return(NULL)
    }
    
    # Check required columns
    missing_cols <- setdiff(REQUIRED_COLUMNS, names(df))
    if (length(missing_cols)) {
      log_app_event("data", "ERROR", 
                    paste("Missing required columns:", paste(missing_cols, collapse = ", ")))
      return(NULL)
    }
    
    # Normalize PubMed ID if present
    if ("pubmed_id" %in% names(df)) {
      df$pubmed_id <- gsub("[^0-9]", "", trimws(df$pubmed_id))
      df$pubmed_id[df$pubmed_id == ""] <- NA_character_
    }
    
    log_app_event("data", "INFO", paste("Loaded", nrow(df), "records from CSV"))
    return(df)
    
  }, error = function(e) {
    log_app_event("data", "ERROR", paste("CSV loading failed:", e$message))
    return(NULL)
  })
}

## ---- MAIN DATA LOADING FUNCTION ---------------------------------------------
#' Load FMD data with caching support
#' @param force Logical, bypass cache and reload data
#' @return Data frame or NULL on error
load_fmd_data <- function(force = FALSE) {
  file_path <- get_data_file_path()
  
  log_app_event("data", "INFO",
                paste("Loading FMD data from:", file_path),
                if (force) "forced reload" else "normal load")
  
  # Validate file exists
  if (!file.exists(file_path)) {
    log_app_event("data", "ERROR", paste("Data file not found:", file_path))
    return(NULL)
  }
  
  # Generate file signature for cache validation
  signature <- generate_file_signature(file_path)
  if (is.null(signature)) {
    log_app_event("data", "WARN", "Could not generate file signature")
  }
  
  # Check cache if not forcing reload
  if (!force && !is.null(signature)) {
    cached_data <- get_cached_raw_data(signature)
    if (!is.null(cached_data)) {
      log_app_event("data", "INFO", "Using cached raw data")
      return(cached_data)
    }
  }
  
  # Load fresh data
  data <- load_fmd_data_robust(file_path)
  if (is.null(data)) {
    return(NULL)
  }
  
  # Ensure id column exists
  if (!"id" %in% names(data)) {
    data$id <- data$accession
  }
  
  # Attach signature for downstream caching
  if (!is.null(signature)) {
    attr(data, "cache_signature") <- signature
  }
  
  # Cache the loaded data
  if (!is.null(signature)) {
    set_cached_raw_data(data, signature)
  }
  
  log_app_event("data", "INFO",
                paste("Successfully loaded", nrow(data), "records with", 
                      ncol(data), "columns"))
  return(data)
}

## ---- DATA NORMALIZATION -----------------------------------------------------
#' Normalize loaded data columns
#' @param data Data frame from CSV
#' @return Data frame with normalized columns
normalize_loaded_data <- function(data) {
  if (is.null(data) || !is.data.frame(data)) {
    return(data)
  }
  
  tryCatch({
    # Trim whitespace from character columns
    char_cols <- names(data)[sapply(data, is.character)]
    for (col in char_cols) {
      data[[col]] <- trimws(data[[col]])
    }
    
    # Normalize empty strings to NA
    for (col in char_cols) {
      data[[col]][data[[col]] == ""] <- NA_character_
    }
    
    # Ensure numeric columns are properly typed
    if ("year" %in% names(data) && !is.numeric(data$year)) {
      data$year <- suppressWarnings(as.numeric(data$year))
    }
    
    if ("month" %in% names(data) && !is.numeric(data$month)) {
      data$month <- suppressWarnings(as.numeric(data$month))
    }
    
    log_app_event("data", "DEBUG", "Data columns normalized")
    return(data)
    
  }, error = function(e) {
    log_app_event("data", "WARN", paste("Column normalization failed:", e$message))
    return(data)
  })
}

## ---- FILE VALIDATION HELPERS ------------------------------------------------
#' Validate data file exists and is readable
#' @param file_path Character, path to check
#' @return List with validation results
validate_data_file <- function(file_path) {
  result <- list(
    exists = FALSE,
    readable = FALSE,
    size_bytes = NA,
    modified = NA,
    valid = FALSE,
    message = NULL
  )
  
  # Check existence
  if (!file.exists(file_path)) {
    result$message <- paste("File does not exist:", file_path)
    return(result)
  }
  result$exists <- TRUE
  
  # Get file info
  tryCatch({
    info <- file.info(file_path)
    result$size_bytes <- info$size
    result$modified <- info$mtime
    
    # Check if readable
    result$readable <- file.access(file_path, mode = 4) == 0
    
    if (!result$readable) {
      result$message <- "File exists but is not readable"
      return(result)
    }
    
    # Check if empty
    if (info$size == 0) {
      result$message <- "File is empty"
      return(result)
    }
    
    result$valid <- TRUE
    result$message <- "File is valid and readable"
    
  }, error = function(e) {
    result$message <- paste("Error validating file:", e$message)
  })
  
  return(result)
}

#' Get data file metadata
#' @return List with file information
get_data_file_info <- function() {
  file_path <- get_data_file_path()
  validation <- validate_data_file(file_path)
  
  list(
    path = file_path,
    exists = validation$exists,
    readable = validation$readable,
    size_bytes = validation$size_bytes,
    size_mb = if (!is.na(validation$size_bytes)) {
      round(validation$size_bytes / 1024 / 1024, 2)
    } else {
      NA
    },
    last_modified = validation$modified,
    signature = generate_file_signature(file_path),
    valid = validation$valid,
    message = validation$message
  )
}

log_app_event("data", "INFO", "Data loading functions loaded")