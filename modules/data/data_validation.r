# DATA VALIDATION AND QUALITY CHECKS
# Purpose: Comprehensive data validation and quality assessment
# Contains:
# - Required column validation
# - Data quality checks
# - Duplicate detection
# - Date range validation
# - Coordinate coverage checks
# - Metadata completeness assessment

## ---- MAIN VALIDATION FUNCTION -----------------------------------------------
#' Validate processed data quality
#' @param data Data frame to validate
#' @return List with validation results (critical, warning, info)
validate_data <- function(data) {
  if (is.null(data) || !is.data.frame(data) || !nrow(data)) {
    return(list(critical = "No data available for validation"))
  }
  
  log_app_event("data", "DEBUG", "Validating data quality")
  
  issues <- list(
    critical = NULL, 
    warning = NULL, 
    info = NULL
  )
  
  # Check required columns
  column_issues <- validate_required_columns(data)
  if (!is.null(column_issues)) {
    issues$critical <- column_issues
    return(issues)  # Critical failure - can't continue
  }
  
  # Check for duplicates
  duplicate_issues <- check_duplicates(data)
  if (!is.null(duplicate_issues)) {
    issues$warning <- c(issues$warning, duplicate_issues)
  }
  
  # Check date quality
  date_issues <- validate_dates(data)
  if (!is.null(date_issues$warning)) {
    issues$warning <- c(issues$warning, date_issues$warning)
  }
  if (!is.null(date_issues$info)) {
    issues$info <- c(issues$info, date_issues$info)
  }
  
  # Check coordinate coverage
  coord_issues <- validate_coordinates(data)
  if (!is.null(coord_issues$warning)) {
    issues$warning <- c(issues$warning, coord_issues$warning)
  }
  if (!is.null(coord_issues$info)) {
    issues$info <- c(issues$info, coord_issues$info)
  }
  
  # Check metadata completeness
  metadata_issues <- validate_metadata_completeness(data)
  if (!is.null(metadata_issues)) {
    issues$warning <- c(issues$warning, metadata_issues)
  }
  
  log_app_event("data", "INFO", "Data validation completed",
                paste("Warnings:", length(issues$warning), 
                      "Info:", length(issues$info)))
  
  return(issues)
}

## ---- COLUMN VALIDATION ------------------------------------------------------
#' Validate required columns are present
#' @param data Data frame to check
#' @return Character with error message or NULL if valid
validate_required_columns <- function(data) {
  missing_cols <- setdiff(tolower(REQUIRED_COLUMNS), tolower(names(data)))
  
  if (length(missing_cols)) {
    error_msg <- paste("Missing required columns:", 
                       paste(missing_cols, collapse = ", "))
    log_app_event("data", "ERROR", error_msg)
    return(error_msg)
  }
  
  return(NULL)
}

#' Check for empty or all-NA columns
#' @param data Data frame to check
#' @return Character vector of problematic column names
check_empty_columns <- function(data) {
  empty_cols <- character(0)
  
  for (col in names(data)) {
    if (all(is.na(data[[col]])) || all(data[[col]] == "", na.rm = TRUE)) {
      empty_cols <- c(empty_cols, col)
    }
  }
  
  if (length(empty_cols) > 0) {
    log_app_event("data", "WARN", 
                  paste("Empty columns found:", paste(empty_cols, collapse = ", ")))
  }
  
  return(empty_cols)
}

## ---- DUPLICATE DETECTION ----------------------------------------------------
#' Check for duplicate records
#' @param data Data frame to check
#' @return Character with warning message or NULL
check_duplicates <- function(data) {
  if (!"accession" %in% names(data)) {
    return(NULL)
  }
  
  dup_count <- sum(duplicated(data$accession))
  
  if (dup_count > 0) {
    dup_rate <- dup_count / nrow(data)
    
    msg <- paste("Found", dup_count, "duplicate accessions")
    
    if (dup_rate > QUALITY_THRESHOLDS$max_duplicate_rate) {
      log_app_event("data", "WARN", 
                    paste("High duplicate rate:", round(dup_rate * 100, 1), "%"))
    } else {
      log_app_event("data", "INFO", msg)
    }
    
    return(msg)
  }
  
  return(NULL)
}

#' Get duplicate accessions for debugging
#' @param data Data frame to check
#' @return Character vector of duplicate accession IDs
get_duplicate_accessions <- function(data) {
  if (!"accession" %in% names(data)) {
    return(character(0))
  }
  
  unique(data$accession[duplicated(data$accession)])
}

## ---- DATE VALIDATION --------------------------------------------------------
#' Validate date quality and coverage
#' @param data Data frame with date column
#' @return List with warning and info messages
validate_dates <- function(data) {
  result <- list(warning = NULL, info = NULL)
  
  if (!"date" %in% names(data)) {
    result$warning <- "No date column found in data"
    return(result)
  }
  
  # Count invalid dates
  invalid_dates <- sum(is.na(data$date))
  
  if (invalid_dates > 0) {
    invalid_rate <- invalid_dates / nrow(data)
    coverage_threshold <- QUALITY_THRESHOLDS$min_date_coverage
    
    if (invalid_rate > (1 - coverage_threshold)) {
      result$warning <- paste(
        "High rate of invalid dates:", 
        round(invalid_rate * 100, 1), "%"
      )
      log_app_event("data", "WARN", result$warning)
    } else {
      result$info <- paste(invalid_dates, "records with invalid dates")
      log_app_event("data", "INFO", result$info)
    }
  }
  
  # Check date range plausibility
  if (any(!is.na(data$date))) {
    date_range <- range(data$date, na.rm = TRUE)
    current_year <- as.numeric(format(Sys.Date(), "%Y"))
    min_year <- as.numeric(format(date_range[1], "%Y"))
    max_year <- as.numeric(format(date_range[2], "%Y"))
    
    if (min_year < 1950) {
      result$warning <- c(result$warning, 
                         paste("Dates before 1950 detected (earliest:", min_year, ")"))
    }
    
    if (max_year > current_year + 1) {
      result$warning <- c(result$warning, 
                         paste("Future dates detected (latest:", max_year, ")"))
    }
  }
  
  return(result)
}

#' Check for temporal gaps in data
#' @param data Data frame with year column
#' @return List with gap information
check_temporal_gaps <- function(data) {
  if (!"year" %in% names(data)) {
    return(list(has_gaps = FALSE))
  }
  
  years <- sort(unique(data$year[!is.na(data$year)]))
  
  if (length(years) < 2) {
    return(list(has_gaps = FALSE))
  }
  
  year_range <- min(years):max(years)
  missing_years <- setdiff(year_range, years)
  
  list(
    has_gaps = length(missing_years) > 0,
    missing_years = missing_years,
    gap_count = length(missing_years),
    total_span = length(year_range)
  )
}

## ---- COORDINATE VALIDATION --------------------------------------------------
#' Validate coordinate coverage and quality
#' @param data Data frame with lat/lon columns
#' @return List with warning and info messages
validate_coordinates <- function(data) {
  result <- list(warning = NULL, info = NULL)
  
  if (!"lat" %in% names(data) || !"lon" %in% names(data)) {
    result$warning <- "No coordinate columns found in data"
    return(result)
  }
  
  # Count missing coordinates
  missing_coords <- sum(is.na(data$lat) | is.na(data$lon))
  
  if (missing_coords > 0) {
    coverage <- 1 - (missing_coords / nrow(data))
    
    if (coverage < QUALITY_THRESHOLDS$min_coordinate_coverage) {
      result$warning <- paste(
        "Low coordinate coverage:", 
        round(coverage * 100, 1), "%"
      )
      log_app_event("data", "WARN", result$warning)
    } else {
      result$info <- paste(missing_coords, "records missing coordinates")
      log_app_event("data", "INFO", result$info)
    }
  }
  
  # Check for out-of-bounds coordinates
  valid_coords <- are_coordinates_valid(data$lat, data$lon)
  invalid_count <- sum(!valid_coords & !is.na(data$lat) & !is.na(data$lon))
  
  if (invalid_count > 0) {
    result$warning <- c(result$warning, 
                       paste(invalid_count, "records with invalid coordinates"))
    log_app_event("data", "WARN", 
                  paste(invalid_count, "coordinates out of valid bounds"))
  }
  
  return(result)
}

## ---- METADATA COMPLETENESS --------------------------------------------------
#' Validate metadata completeness
#' @param data Data frame with metadata columns
#' @return Character with warning message or NULL
validate_metadata_completeness <- function(data) {
  if (!"complete_metadata" %in% names(data)) {
    return(NULL)
  }
  
  completeness_rate <- sum(data$complete_metadata, na.rm = TRUE) / nrow(data)
  
  if (completeness_rate < 0.7) {
    msg <- paste("Low metadata completeness:", 
                 round(completeness_rate * 100, 1), "%")
    log_app_event("data", "WARN", msg)
    return(msg)
  }
  
  return(NULL)
}

#' Calculate field coverage statistics
#' @param data Data frame to analyze
#' @return Data frame with coverage statistics by field
calculate_field_coverage <- function(data) {
  if (is.null(data) || !is.data.frame(data)) {
    return(NULL)
  }
  
  coverage_stats <- data.frame(
    field = character(),
    total = integer(),
    non_missing = integer(),
    coverage_pct = numeric(),
    stringsAsFactors = FALSE
  )
  
  for (col in names(data)) {
    non_missing <- if (is.character(data[[col]])) {
      sum(!is.na(data[[col]]) & data[[col]] != "")
    } else {
      sum(!is.na(data[[col]]))
    }
    
    coverage_stats <- rbind(coverage_stats, data.frame(
      field = col,
      total = nrow(data),
      non_missing = non_missing,
      coverage_pct = round(100 * non_missing / nrow(data), 1),
      stringsAsFactors = FALSE
    ))
  }
  
  coverage_stats <- coverage_stats[order(coverage_stats$coverage_pct), ]
  return(coverage_stats)
}

## ---- COMPREHENSIVE DATA REPORT ----------------------------------------------
#' Generate comprehensive data quality report
#' @param data Data frame to analyze
#' @return List with detailed quality metrics
generate_data_quality_report <- function(data) {
  if (is.null(data) || !is.data.frame(data)) {
    return(list(error = "No data available for quality report"))
  }
  
  report <- list(
    timestamp = Sys.time(),
    total_records = nrow(data),
    total_fields = ncol(data)
  )
  
  # Validation results
  report$validation <- validate_data(data)
  
  # Field coverage
  report$field_coverage <- calculate_field_coverage(data)
  
  # Geographic statistics
  report$geographic <- calculate_geographic_stats(data)
  
  # Temporal gaps
  report$temporal_gaps <- check_temporal_gaps(data)
  
  # Duplicate information
  report$duplicates <- list(
    count = sum(duplicated(data$accession)),
    rate = sum(duplicated(data$accession)) / nrow(data),
    ids = get_duplicate_accessions(data)
  )
  
  # Empty columns
  report$empty_columns <- check_empty_columns(data)
  
  return(report)
}

log_app_event("data", "INFO", "Data validation functions loaded")