# TABLE SUMMARY
# Purpose: Summary statistics and quality metrics
# Contains:
# - Summary generation
# - Quality metrics calculation
# - Data completeness analysis

#' Generate comprehensive table summary statistics  
#' @param data Data frame being displayed
#' @return List with summary information
generate_table_summary <- function(data) {
  if (is.null(data) || !is.data.frame(data) || nrow(data) == 0) {
    return(list(
      total_records = 0,
      columns = 0,
      date_range = c(NA, NA),
      countries = character(0),
      hosts = character(0),
      virus_types = character(0),
      summary_text = "No data available in table"
    ))
  }
  
  tryCatch({
    # Basic statistics
    total_records <- nrow(data)
    total_columns <- ncol(data)
    
    # Geographic analysis
    countries <- if ("iso3c" %in% names(data)) {
      unique(data$iso3c[!is.na(data$iso3c) & data$iso3c != ""])
    } else {
      character(0)
    }
    
    # Temporal analysis
    date_range <- if ("date" %in% names(data) && any(!is.na(data$date))) {
      range(data$date, na.rm = TRUE)
    } else {
      c(NA, NA)
    }
    
    # Biological analysis
    hosts <- if ("host" %in% names(data)) {
      unique(data$host[!is.na(data$host) & data$host != "Unknown"])
    } else {
      character(0)
    }
    
    virus_types <- if ("virus_type" %in% names(data)) {
      unique(data$virus_type[!is.na(data$virus_type) & 
                             data$virus_type != "Unknown"])
    } else {
      character(0)
    }
    
    # Data quality metrics
    quality_metrics <- calculate_table_quality_metrics(data)
    
    return(list(
      total_records = total_records,
      columns = total_columns,
      date_range = date_range,
      countries = countries,
      hosts = hosts,
      virus_types = virus_types,
      quality_metrics = quality_metrics,
      render_performance = list(
        render_count = table_state_env$render_count,
        last_render_time = table_state_env$last_render_time
      )
    ))
    
  }, error = function(e) {
    handle_table_error(e, "generating table summary")
    return(list(
      total_records = 0,
      columns = 0,
      summary_text = "Error generating table summary"
    ))
  })
}

#' Calculate data quality metrics for table
#' @param data Data frame to analyze
#' @return List with quality metrics
calculate_table_quality_metrics <- function(data) {
  tryCatch({
    metrics <- list()
    
    # Completeness metrics
    if ("date" %in% names(data)) {
      metrics$date_completeness <- sum(!is.na(data$date)) / nrow(data)
    }
    
    if ("geo_loc_name" %in% names(data)) {
      metrics$location_completeness <- sum(!is.na(data$geo_loc_name) & 
                                           data$geo_loc_name != "") / nrow(data)
    }
    
    if ("host" %in% names(data)) {
      metrics$host_completeness <- sum(!is.na(data$host) & 
                                       data$host != "Unknown") / nrow(data)
    }
    
    if ("pubmed_id" %in% names(data)) {
      metrics$pubmed_completeness <- sum(!is.na(data$pubmed_id) & 
                                         data$pubmed_id != "") / nrow(data)
    }
    
    # Coordinate quality
    if ("lat" %in% names(data) && "lon" %in% names(data)) {
      metrics$coordinate_completeness <- sum(!is.na(data$lat) & 
                                             !is.na(data$lon)) / nrow(data)
    }
    
    # Coordinate reliability (if match_method available)
    if ("match_method" %in% names(data)) {
      reliable_methods <- c("iso3_direct", "name_exact", "countrycode_fuzzy")
      total_with_coords <- sum(!is.na(data$lat) & !is.na(data$lon))
      reliable_coords <- sum(data$match_method %in% reliable_methods, 
                            na.rm = TRUE)
      metrics$coordinate_reliability <- if (total_with_coords > 0) {
        reliable_coords / total_with_coords
      } else {
        0
      }
    }
    
    # Duplication metrics
    if ("id" %in% names(data)) {
      metrics$id_duplication_rate <- sum(duplicated(data$id)) / nrow(data)
    }
    
    if ("accession" %in% names(data)) {
      metrics$accession_duplication_rate <- sum(duplicated(data$accession)) / 
                                           nrow(data)
    }
    
    return(metrics)
    
  }, error = function(e) {
    handle_table_error(e, "calculating quality metrics")
    return(list())
  })
}

#' Format quality metrics for display
#' @param metrics List with quality metrics
#' @return Character, formatted text
format_quality_metrics <- function(metrics) {
  if (is.null(metrics) || length(metrics) == 0) {
    return("No quality metrics available")
  }
  
  lines <- c("=== DATA QUALITY METRICS ===")
  
  if (!is.null(metrics$date_completeness)) {
    lines <- c(lines, paste("Date completeness:", 
                           round(metrics$date_completeness * 100, 1), "%"))
  }
  
  if (!is.null(metrics$location_completeness)) {
    lines <- c(lines, paste("Location completeness:", 
                           round(metrics$location_completeness * 100, 1), "%"))
  }
  
  if (!is.null(metrics$coordinate_completeness)) {
    lines <- c(lines, paste("Coordinate completeness:", 
                           round(metrics$coordinate_completeness * 100, 1), "%"))
  }
  
  if (!is.null(metrics$coordinate_reliability)) {
    lines <- c(lines, paste("Coordinate reliability:", 
                           round(metrics$coordinate_reliability * 100, 1), "%"))
  }
  
  paste(lines, collapse = "\n")
}

log_app_event("table", "INFO", "Table summary utilities loaded")