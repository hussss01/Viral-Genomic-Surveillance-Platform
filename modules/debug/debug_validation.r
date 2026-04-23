# DEBUG VALIDATION
# Purpose: Data quality validation and coordinate testing
# Contains:
# - Data quality checks
# - Coordinate matching tests
# - Data completeness analysis
# - Validation reporting

#' Test coordinate matching functionality
#' @param coords_df Data frame with country coordinates (optional)
#' @return List with test results
test_coordinate_matching <- function(coords_df = NULL) {
  tryCatch({
    if (is.null(coords_df)) {
      coords_df <- load_country_coordinates()
    }
    
    if (is.null(coords_df) || !nrow(coords_df)) {
      return(list(
        status = "error",
        message = "Failed to load coordinate database",
        results = NULL
      ))
    }
    
    test_results <- list()
    
    for (location in COORD_TEST_LOCATIONS) {
      result <- tryCatch({
        country <- extract_country_from_location(location)
        matches <- match_country_coordinates(location, coords_df)
        
        list(
          input = location,
          extracted_country = country %||% "NA",
          method = matches$match_method[1] %||% "NO_MATCH",
          coordinates = if (is.na(matches$lat[1]) || is.na(matches$lon[1])) {
            "NO_COORDINATES"
          } else {
            sprintf("%.2f, %.2f", round(matches$lat[1], 2), 
                   round(matches$lon[1], 2))
          },
          success = !is.na(matches$lat[1]) && !is.na(matches$lon[1])
        )
      }, error = function(e) {
        list(
          input = location,
          extracted_country = "ERROR",
          method = "ERROR",
          coordinates = "ERROR",
          success = FALSE,
          error = e$message
        )
      })
      
      test_results[[location]] <- result
    }
    
    # Calculate success rate
    success_count <- sum(sapply(test_results, function(x) x$success))
    success_rate <- round(100 * success_count / length(test_results), 1)
    
    list(
      status = if (success_rate >= 80) "good" 
               else if (success_rate >= 60) "warning" 
               else "error",
      success_rate = success_rate,
      total_tests = length(test_results),
      successful_tests = success_count,
      results = test_results,
      database_size = nrow(coords_df)
    )
    
  }, error = function(e) {
    handle_debug_error(e, "coordinate testing")
    list(
      status = "error",
      message = paste("Coordinate testing failed:", e$message),
      results = NULL
    )
  })
}

#' Validate data quality and consistency
#' @param data Data frame to validate
#' @return List with validation results
validate_data_quality <- function(data) {
  tryCatch({
    if (is.null(data) || !is.data.frame(data) || nrow(data) == 0) {
      return(list(
        status = "error",
        message = "No data available for validation",
        issues = list()
      ))
    }
    
    issues <- list()
    warnings <- list()
    
    # Required columns check
    required_cols <- c("ID", "Accession", "date", "iso3c", "geo_loc_name")
    missing_cols <- setdiff(required_cols, names(data))
    if (length(missing_cols) > 0) {
      issues$missing_columns <- missing_cols
    }
    
    # Duplicate checks
    if (any(duplicated(data$ID))) {
      issues$duplicate_ids <- sum(duplicated(data$ID))
    }
    
    if (any(duplicated(data$Accession))) {
      issues$duplicate_accessions <- sum(duplicated(data$Accession))
    }
    
    # Data completeness
    completeness <- sapply(data, function(x) {
      round(100 * sum(!is.na(x)) / length(x), 1)
    })
    low_completeness <- completeness[completeness < 80]
    if (length(low_completeness) > 0) {
      warnings$low_completeness <- low_completeness
    }
    
    # Date validation
    if ("date" %in% names(data)) {
      invalid_dates <- sum(is.na(data$date))
      if (invalid_dates > 0) {
        warnings$invalid_dates <- invalid_dates
      }
      
      future_dates <- sum(data$date > Sys.Date(), na.rm = TRUE)
      if (future_dates > 0) {
        warnings$future_dates <- future_dates
      }
    }
    
    # Coordinate validation
    if (all(c("lat", "lon") %in% names(data))) {
      invalid_coords <- sum(
        is.na(data$lat) | is.na(data$lon) |
        data$lat < -90 | data$lat > 90 |
        data$lon < -180 | data$lon > 180, 
        na.rm = TRUE
      )
      if (invalid_coords > 0) {
        warnings$invalid_coordinates <- invalid_coords
      }
    }
    
    # Determine overall status
    status <- if (length(issues) > 0) "error" 
              else if (length(warnings) > 0) "warning" 
              else "good"
    
    list(
      status = status,
      total_records = nrow(data),
      issues = issues,
      warnings = warnings,
      completeness = completeness,
      timestamp = Sys.time()
    )
    
  }, error = function(e) {
    handle_debug_error(e, "data validation")
    list(
      status = "error",
      message = paste("Data validation failed:", e$message)
    )
  })
}

#' Format coordinate test results for display
#' @param coord_results List from test_coordinate_matching()
#' @return Character, formatted text
format_coord_test_results <- function(coord_results) {
  if (is.null(coord_results)) {
    return("No coordinate test results available. Click 'Test Coordinates' to run tests.")
  }
  
  if (coord_results$status == "error") {
    return(paste("Coordinate Test Error:", coord_results$message))
  }
  
  output_lines <- c(
    "=== COORDINATE MATCHING TEST ===",
    paste("Database Size:", format(coord_results$database_size, big.mark = ","), 
          "countries"),
    paste("Test Locations:", coord_results$total_tests),
    paste("Successful Matches:", coord_results$successful_tests),
    paste("Success Rate:", paste0(coord_results$success_rate, "%")),
    paste("Overall Status:", tools::toTitleCase(coord_results$status)),
    "",
    "=== TEST RESULTS ==="
  )
  
  # Individual test results
  for (location in names(coord_results$results)) {
    result <- coord_results$results[[location]]
    status_icon <- if (result$success) "[OK]" else "[X]"
    
    output_lines <- c(
      output_lines,
      paste0(status_icon, " ", result$input),
      paste("   Country:", result$extracted_country),
      paste("   Method:", result$method),
      paste("   Coordinates:", result$coordinates)
    )
    
    if (!is.null(result$error)) {
      output_lines <- c(output_lines, paste("   Error:", result$error))
    }
    
    output_lines <- c(output_lines, "")
  }
  
  paste(output_lines, collapse = "\n")
}

#' Format validation results for display
#' @param validation_results List from validate_data_quality()
#' @return Character, formatted text
format_validation_results <- function(validation_results) {
  if (is.null(validation_results)) {
    return("No validation results available. Click 'Validate Data Quality' to run validation.")
  }
  
  if (!is.null(validation_results$message)) {
    return(paste("Validation Error:", validation_results$message))
  }
  
  output_lines <- c(
    "=== DATA VALIDATION RESULTS ===",
    paste("Overall Status:", tools::toTitleCase(validation_results$status)),
    paste("Total Records:", format(validation_results$total_records, big.mark = ",")),
    paste("Validation Time:", format(validation_results$timestamp, "%Y-%m-%d %H:%M:%S")),
    ""
  )
  
  # Critical issues
  if (length(validation_results$issues) > 0) {
    output_lines <- c(output_lines, "=== CRITICAL ISSUES ===")
    for (issue_name in names(validation_results$issues)) {
      issue_value <- validation_results$issues[[issue_name]]
      output_lines <- c(output_lines, paste("-", issue_name, ":", 
        if (is.numeric(issue_value)) issue_value 
        else paste(issue_value, collapse = ", ")))
    }
    output_lines <- c(output_lines, "")
  }
  
  # Warnings
  if (length(validation_results$warnings) > 0) {
    output_lines <- c(output_lines, "=== WARNINGS ===")
    for (warning_name in names(validation_results$warnings)) {
      warning_value <- validation_results$warnings[[warning_name]]
      output_lines <- c(output_lines, paste("-", warning_name, ":", 
        if (is.numeric(warning_value)) warning_value 
        else paste(warning_value, collapse = ", ")))
    }
    output_lines <- c(output_lines, "")
  }
  
  # Completeness summary
  if (!is.null(validation_results$completeness)) {
    output_lines <- c(output_lines, "=== COMPLETENESS SUMMARY ===")
    completeness <- validation_results$completeness
    low_completeness <- completeness[completeness < 80]
    
    if (length(low_completeness) > 0) {
      output_lines <- c(output_lines, "Columns with low completeness (<80%):")
      for (col_name in names(low_completeness)) {
        output_lines <- c(output_lines, 
          paste("-", col_name, ":", paste0(low_completeness[[col_name]], "%")))
      }
    } else {
      output_lines <- c(output_lines, 
        "All columns have adequate completeness (≥80%)")
    }
  }
  
  paste(output_lines, collapse = "\n")
}

#' Get data overview summary
#' @param data Data frame to summarize
#' @param load_time Numeric, data load time in seconds
#' @return Character, formatted text
get_data_overview <- function(data, load_time = NULL) {
  if (is.null(data)) {
    return("No data loaded")
  }
  
  # Basic statistics
  total_rows <- nrow(data)
  total_cols <- ncol(data)
  memory_size <- format(object.size(data), units = "MB")
  
  # Geographic coverage
  with_coords <- sum(!is.na(data$lat) & !is.na(data$lon), na.rm = TRUE)
  coord_coverage <- round(100 * with_coords / total_rows, 1)
  
  # Temporal coverage
  date_range <- range(data$date, na.rm = TRUE)
  temporal_span <- if (all(is.finite(date_range))) {
    round(as.numeric(difftime(date_range[2], date_range[1], 
          units = "days")) / 365.25, 1)
  } else {
    NA
  }
  
  # Unique counts
  unique_countries <- length(unique(data$geo_loc_name[!is.na(data$geo_loc_name)]))
  unique_hosts <- length(unique(data$host[data$host != "Unknown"]))
  unique_virus_types <- length(unique(data$virus_type[!is.na(data$virus_type)]))
  
  paste(
    "=== DATA OVERVIEW ===",
    paste("Total Records:", format(total_rows, big.mark = ",")),
    paste("Total Columns:", total_cols),
    paste("Memory Size:", memory_size),
    paste("Load Time:", if (!is.null(load_time)) 
          paste(round(load_time, 3), "seconds") else "Unknown"),
    "",
    "=== GEOGRAPHIC DATA ===",
    paste("Records with Coordinates:", format(with_coords, big.mark = ",")),
    paste("Geographic Coverage:", paste0(coord_coverage, "%")),
    paste("Unique Countries:", unique_countries),
    "",
    "=== TEMPORAL DATA ===",
    paste("Date Range:", if (all(is.finite(date_range))) {
      paste(format(date_range[1], "%Y-%m-%d"), "to", 
            format(date_range[2], "%Y-%m-%d"))
    } else {
      "Invalid or missing dates"
    }),
    paste("Temporal Span:", if (!is.na(temporal_span)) 
          paste(temporal_span, "years") else "Unknown"),
    "",
    "=== BIOLOGICAL DATA ===",
    paste("Unique Hosts:", unique_hosts),
    paste("Virus Types:", unique_virus_types),
    sep = "\n"
  )
}

#' Get data quality summary
#' @param data Data frame to assess
#' @return Character, formatted text
get_data_quality_summary <- function(data) {
  if (is.null(data)) {
    return("No data for quality assessment")
  }
  
  # Quality flags summary
  quality_summary <- paste(
    "=== QUALITY METRICS ===",
    paste("Records with PubMed ID:", 
          sum(data$has_pubmed %||% FALSE, na.rm = TRUE)),
    paste("Records with Coordinates:", 
          sum(data$has_coordinates %||% FALSE, na.rm = TRUE)),
    paste("Complete Metadata:", 
          sum(data$complete_metadata %||% FALSE, na.rm = TRUE)),
    "",
    "=== COMPLETENESS BY COLUMN ===",
    sep = "\n"
  )
  
  # Column completeness
  completeness_lines <- character(0)
  key_columns <- c("ID", "Accession", "date", "geo_loc_name", "iso3c", 
                   "host", "virus_type", "isolate")
  existing_columns <- intersect(key_columns, names(data))
  
  for (col in existing_columns) {
    complete_count <- sum(!is.na(data[[col]]) & data[[col]] != "", na.rm = TRUE)
    completeness_pct <- round(100 * complete_count / nrow(data), 1)
    completeness_lines <- c(completeness_lines, 
      paste0(col, ": ", completeness_pct, "% (", complete_count, "/", 
             nrow(data), ")"))
  }
  
  paste(c(quality_summary, completeness_lines), collapse = "\n")
}

log_app_event("debug", "INFO", "Debug validation utilities loaded")