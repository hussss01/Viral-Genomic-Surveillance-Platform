# TEMPORAL DATA PROCESSING
# Purpose: Data validation, preparation, filtering, and aggregation for temporal analysis
# Contains:
# - Data validation and preparation
# - Date filtering and validation
# - Temporal grouping column generation
# - Quality flag assignment
# - Time-based aggregation functions
# - Geographic and host temporal patterns

## ---- DATA VALIDATION AND PREPARATION ----------------------------------------
#' Validate and prepare temporal data
#' @param data Data frame with outbreak data
#' @return Data frame with validated temporal columns or NULL on error
prepare_temporal_data <- function(data) {
  if (is.null(data) || !is.data.frame(data) || nrow(data) == 0) {
    log_app_event("temporal", "WARN", "No data available for temporal analysis")
    return(NULL)
  }
  
  log_app_event("temporal", "DEBUG", paste("Preparing temporal data from", nrow(data), "records"))
  
  tryCatch({
    # Ensure required temporal columns exist
    if (!"date" %in% names(data)) {
      log_app_event("temporal", "ERROR", "No date column found in data")
      return(NULL)
    }
    
    # Convert date column to Date type if needed
    if (!inherits(data$date, "Date")) {
      data$date <- as.Date(data$date)
    }
    
    # Filter out invalid dates
    valid_dates <- !is.na(data$date)
    invalid_count <- sum(!valid_dates)
    
    if (invalid_count > 0) {
      log_app_event("temporal", "WARN", 
                    paste("Filtering out", invalid_count, "records with invalid dates"))
      data <- data[valid_dates, ]
    }
    
    if (nrow(data) == 0) {
      log_app_event("temporal", "ERROR", "No records with valid dates")
      return(NULL)
    }
    
    # Validate date ranges
    data <- filter_plausible_dates(data)
    
    # Ensure temporal grouping columns exist
    data <- add_temporal_grouping_columns(data)
    
    # Add temporal quality flags
    data <- add_temporal_quality_flags(data)
    
    log_app_event("temporal", "INFO", 
                  paste("Temporal data preparation completed:", nrow(data), "valid records"))
    return(data)
    
  }, error = function(e) {
    handle_temporal_error(e, "preparing temporal data")
    return(NULL)
  })
}

## ---- DATE FILTERING ---------------------------------------------------------
#' Filter data to plausible date ranges
#' @param data Data frame with date column
#' @return Filtered data frame
filter_plausible_dates <- function(data) {
  if (!"date" %in% names(data)) {
    return(data)
  }
  
  min_date <- as.Date(paste0(TEMPORAL_CONFIG$min_year, "-01-01"))
  max_date <- as.Date(paste0(TEMPORAL_CONFIG$max_year, "-12-31"))
  
  plausible_dates <- data$date >= min_date & data$date <= max_date
  implausible_count <- sum(!plausible_dates, na.rm = TRUE)
  
  if (implausible_count > 0) {
    log_app_event("temporal", "WARN", 
                  paste("Filtering out", implausible_count, "records with implausible dates"))
    data <- data[plausible_dates, ]
  }
  
  return(data)
}

## ---- TEMPORAL GROUPING COLUMNS ----------------------------------------------
#' Add temporal grouping columns
#' @param data Data frame with date column
#' @return Data frame with additional temporal columns
add_temporal_grouping_columns <- function(data) {
  if (!"date" %in% names(data)) {
    return(data)
  }
  
  # Add basic time components if not already present
  if (!"year" %in% names(data)) {
    data$year <- as.numeric(format(data$date, "%Y"))
  }
  
  if (!"month" %in% names(data)) {
    data$month <- as.numeric(format(data$date, "%m"))
  }
  
  if (!"quarter" %in% names(data)) {
    data$quarter <- paste0("Q", ceiling(data$month / 3))
  }
  
  # Add grouped time variables
  if (!"month_year" %in% names(data)) {
    data$month_year <- format(data$date, "%Y-%m")
  }
  
  if (!"year_quarter" %in% names(data)) {
    data$year_quarter <- paste0(data$year, "-", data$quarter)
  }
  
  # Add day of year for seasonality analysis
  if (!"day_of_year" %in% names(data)) {
    data$day_of_year <- as.numeric(format(data$date, "%j"))
  }
  
  # Add week information
  if (!"week" %in% names(data)) {
    data$week <- as.numeric(format(data$date, "%U"))
  }
  
  return(data)
}

## ---- QUALITY FLAGS ----------------------------------------------------------
#' Add temporal quality flags
#' @param data Data frame with temporal data
#' @return Data frame with quality flags
add_temporal_quality_flags <- function(data) {
  if (!"date" %in% names(data)) {
    return(data)
  }
  
  # Flag recent vs historical data
  current_year <- as.numeric(format(Sys.Date(), "%Y"))
  data$is_recent <- data$year >= (current_year - 5)
  data$is_historical <- data$year < (current_year - 10)
  
  # Flag potential outbreak periods (high sequence counts)
  if ("year" %in% names(data)) {
    year_counts <- table(data$year)
    outbreak_years <- names(year_counts)[year_counts >= STATS_THRESHOLDS$outbreak_threshold]
    data$in_outbreak_year <- data$year %in% as.numeric(outbreak_years)
  }
  
  return(data)
}

## ---- TEMPORAL AGGREGATION ---------------------------------------------------
#' Aggregate data by time periods
#' @param data Data frame with temporal data
#' @param time_unit Character, time aggregation unit ("year", "quarter", "month")
#' @param group_by Character, additional grouping variable (optional)
#' @return Data frame with aggregated temporal data or NULL on error
aggregate_temporal_data <- function(data, time_unit = "year", group_by = NULL) {
  if (is.null(data) || !nrow(data)) {
    return(NULL)
  }
  
  # Generate cache key for performance
  cache_key <- paste(nrow(data), time_unit, group_by %||% "none", sep = "_")
  cached_result <- get_cached_aggregation(cache_key)
  
  if (!is.null(cached_result)) {
    log_app_event("temporal", "DEBUG", paste("Using cached aggregation for", time_unit))
    return(cached_result)
  }
  
  tryCatch({
    log_app_event("temporal", "DEBUG", paste("Aggregating temporal data by", time_unit))
    
    # Determine grouping column
    time_col <- switch(time_unit,
                      "year" = "year",
                      "quarter" = "year_quarter", 
                      "month" = "month_year",
                      "year")  # Default to year
    
    if (!time_col %in% names(data)) {
      log_app_event("temporal", "ERROR", paste("Time column", time_col, "not found in data"))
      return(NULL)
    }
    
    # Create grouping variables
    if (is.null(group_by)) {
      # Simple time aggregation
      aggregated <- data %>%
        dplyr::group_by(!!rlang::sym(time_col)) %>%
        dplyr::summarise(
          count = dplyr::n(),
          date_min = min(date, na.rm = TRUE),
          date_max = max(date, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        dplyr::arrange(!!rlang::sym(time_col))
      
    } else if (group_by %in% names(data)) {
      # Grouped time aggregation
      aggregated <- data %>%
        dplyr::group_by(!!rlang::sym(time_col), !!rlang::sym(group_by)) %>%
        dplyr::summarise(
          count = dplyr::n(),
          date_min = min(date, na.rm = TRUE),
          date_max = max(date, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        dplyr::arrange(!!rlang::sym(time_col), !!rlang::sym(group_by))
      
    } else {
      log_app_event("temporal", "WARN", 
                    paste("Grouping variable", group_by, "not found in data"))
      return(NULL)
    }
    
    # Add percentage calculations
    if (is.null(group_by)) {
      total_count <- sum(aggregated$count)
      aggregated$percentage <- round(100 * aggregated$count / total_count, 1)
    } else {
      aggregated <- aggregated %>%
        dplyr::group_by(!!rlang::sym(time_col)) %>%
        dplyr::mutate(
          total_in_period = sum(count),
          percentage = round(100 * count / total_in_period, 1)
        ) %>%
        dplyr::ungroup()
    }
    
    # Cache the result
    set_cached_aggregation(cache_key, aggregated)
    
    log_app_event("temporal", "INFO", 
                  paste("Temporal aggregation completed:", nrow(aggregated), "time periods"))
    return(aggregated)
    
  }, error = function(e) {
    handle_temporal_error(e, "aggregating temporal data")
    return(NULL)
  })
}

## ---- GEOGRAPHIC TEMPORAL PATTERNS ------------------------------------------
#' Calculate geographic temporal statistics
#' @param data Data frame with temporal and geographic data
#' @return List with geographic temporal patterns
calculate_geographic_temporal_stats <- function(data) {
  if (!"iso3c" %in% names(data) || !"year" %in% names(data)) {
    return(list())
  }
  
  tryCatch({
    # Countries active over time
    country_years <- data %>%
      dplyr::group_by(iso3c, year) %>%
      dplyr::summarise(count = dplyr::n(), .groups = "drop")
    
    # Geographic expansion over time
    countries_per_year <- country_years %>%
      dplyr::group_by(year) %>%
      dplyr::summarise(
        countries_active = dplyr::n_distinct(iso3c),
        total_sequences = sum(count),
        .groups = "drop"
      )
    
    return(list(
      countries_per_year = countries_per_year,
      total_countries = length(unique(data$iso3c)),
      geographic_expansion = "calculated"
    ))
    
  }, error = function(e) {
    return(list(error = "Error calculating geographic temporal stats"))
  })
}

## ---- HOST TEMPORAL PATTERNS -------------------------------------------------
#' Calculate host temporal statistics
#' @param data Data frame with temporal and host data
#' @return List with host temporal patterns
calculate_host_temporal_stats <- function(data) {
  if (!"host" %in% names(data) || !"year" %in% names(data)) {
    return(list())
  }
  
  tryCatch({
    # Host distribution over time
    host_years <- data %>%
      dplyr::filter(!is.na(host), host != "Unknown") %>%
      dplyr::group_by(host, year) %>%
      dplyr::summarise(count = dplyr::n(), .groups = "drop")
    
    # Host diversity over time
    hosts_per_year <- host_years %>%
      dplyr::group_by(year) %>%
      dplyr::summarise(
        hosts_active = dplyr::n_distinct(host),
        total_sequences = sum(count),
        .groups = "drop"
      )
    
    return(list(
      hosts_per_year = hosts_per_year,
      total_hosts = length(unique(data$host[data$host != "Unknown"])),
      host_diversity = "calculated"
    ))
    
  }, error = function(e) {
    return(list(error = "Error calculating host temporal stats"))
  })
}

## ---- OUTLIER DETECTION ------------------------------------------------------
#' Detect temporal outliers
#' @param data Data frame with temporal data
#' @param method Character, outlier detection method ("iqr", "zscore")
#' @return Data frame with outlier flags
detect_temporal_outliers <- function(data, method = "iqr") {
  if (is.null(data) || !nrow(data) || !"year" %in% names(data)) {
    return(data)
  }
  
  tryCatch({
    # Aggregate by year
    year_counts <- as.data.frame(table(data$year))
    names(year_counts) <- c("year", "count")
    year_counts$year <- as.numeric(as.character(year_counts$year))
    
    # Detect outliers based on sequence counts
    if (method == "iqr") {
      q1 <- quantile(year_counts$count, 0.25)
      q3 <- quantile(year_counts$count, 0.75)
      iqr <- q3 - q1
      outlier_threshold_low <- q1 - 1.5 * iqr
      outlier_threshold_high <- q3 + 1.5 * iqr
      
      outlier_years <- year_counts$year[
        year_counts$count < outlier_threshold_low | 
        year_counts$count > outlier_threshold_high
      ]
    } else {
      # Z-score method
      mean_count <- mean(year_counts$count)
      sd_count <- sd(year_counts$count)
      z_scores <- abs(year_counts$count - mean_count) / sd_count
      outlier_years <- year_counts$year[z_scores > 2]
    }
    
    # Add outlier flag to original data
    data$temporal_outlier <- data$year %in% outlier_years
    
    log_app_event("temporal", "DEBUG", 
                  paste("Detected", length(outlier_years), "temporal outlier years:", 
                        paste(outlier_years, collapse = ", ")))
    
    return(data)
    
  }, error = function(e) {
    handle_temporal_error(e, "detecting temporal outliers")
    return(data)
  })
}

log_app_event("temporal", "INFO", "Temporal data processing functions loaded")