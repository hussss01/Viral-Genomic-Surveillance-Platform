# DATA SUMMARY GENERATION
# Purpose: Generate comprehensive summaries and statistics for display
# Contains:
# - Dataset summary generation
# - Quality metrics formatting
# - Display-ready statistics
# - Summary data frame creation

## ---- MAIN SUMMARY FUNCTION --------------------------------------------------
#' Generate comprehensive data summary for display
#' @param data Processed data frame
#' @return Data frame with summary statistics in key-value format
generate_data_summary_df <- function(data) {
  if (is.null(data) || !is.data.frame(data) || nrow(data) == 0) {
    return(data.frame(
      Metric = "Status", 
      Value = "No data available", 
      stringsAsFactors = FALSE
    ))
  }
  
  log_app_event("data", "DEBUG", "Generating data summary")
  
  # Basic counts
  total_sequences <- nrow(data)
  countries <- length(unique(data$iso3c[!is.na(data$iso3c)]))
  
  # Date information
  date_span <- generate_date_span_text(data)
  
  # Geographic information
  continents <- generate_continent_list(data)
  
  # Host information
  hosts <- generate_host_list(data)
  
  # Virus types
  virus_types <- generate_virus_type_list(data)
  
  # Quality metrics
  with_pubmed <- format_quality_metric(data, "has_pubmed", total_sequences)
  with_coords <- format_quality_metric(data, "has_coordinates", total_sequences)
  complete_metadata <- format_quality_metric(data, "complete_metadata", total_sequences)
  
  # Create summary data frame
  summary_df <- data.frame(
    Metric = c(
      "Total sequences",
      "Countries represented", 
      "Date range",
      "Continents",
      "Host species",
      "Virus types",
      "Records with PubMed ID",
      "Records with coordinates", 
      "Complete metadata"
    ),
    Value = c(
      as.character(total_sequences),
      as.character(countries),
      date_span,
      continents,
      hosts,
      virus_types,
      with_pubmed,
      with_coords,
      complete_metadata
    ),
    stringsAsFactors = FALSE
  )
  
  log_app_event("data", "DEBUG", "Data summary generated successfully")
  return(summary_df)
}

## ---- DATE SPAN TEXT ---------------------------------------------------------
#' Generate human-readable date span text
#' @param data Data frame with date column
#' @return Character, formatted date range or status message
generate_date_span_text <- function(data) {
  if (!"date" %in% names(data) || !any(!is.na(data$date))) {
    return("No valid dates")
  }
  
  tryCatch({
    date_range <- range(data$date, na.rm = TRUE)
    paste(
      format(date_range[1], "%Y-%m-%d"), 
      "to", 
      format(date_range[2], "%Y-%m-%d")
    )
  }, error = function(e) {
    "Date range unavailable"
  })
}

## ---- GEOGRAPHIC LISTS -------------------------------------------------------
#' Generate comma-separated continent list
#' @param data Data frame with continent column
#' @return Character, formatted continent list
generate_continent_list <- function(data) {
  if (!"continent" %in% names(data)) {
    return("Not available")
  }
  
  continents <- unique(data$continent[!is.na(data$continent)])
  
  if (length(continents) == 0) {
    return("Not available")
  }
  
  paste(sort(continents), collapse = ", ")
}

#' Generate comma-separated country list
#' @param data Data frame with country/iso3c column
#' @return Character, formatted country list
generate_country_list <- function(data) {
  if (!"iso3c" %in% names(data)) {
    return("Not available")
  }
  
  countries <- unique(data$iso3c[!is.na(data$iso3c)])
  
  if (length(countries) == 0) {
    return("Not available")
  }
  
  # Limit display if too many countries
  if (length(countries) > 20) {
    paste(length(countries), "countries")
  } else {
    paste(sort(countries), collapse = ", ")
  }
}

## ---- HOST LISTS -------------------------------------------------------------
#' Generate comma-separated host species list
#' @param data Data frame with host column
#' @return Character, formatted host list
generate_host_list <- function(data) {
  if (!"host" %in% names(data)) {
    return("Not available")
  }
  
  hosts <- unique(data$host[!is.na(data$host) & data$host != "Unknown"])
  
  if (length(hosts) == 0) {
    return("Not available")
  }
  
  paste(sort(hosts), collapse = ", ")
}

## ---- VIRUS TYPE LISTS -------------------------------------------------------
#' Generate comma-separated virus type list
#' @param data Data frame with virus_type column
#' @return Character, formatted virus type list
generate_virus_type_list <- function(data) {
  if (!"virus_type" %in% names(data)) {
    return("Not available")
  }
  
  virus_types <- unique(data$virus_type[
    !is.na(data$virus_type) & data$virus_type != "Unknown"
  ])
  
  if (length(virus_types) == 0) {
    return("Not available")
  }
  
  paste(sort(virus_types), collapse = ", ")
}

## ---- QUALITY METRIC FORMATTING ----------------------------------------------
#' Format quality metric as count and percentage
#' @param data Data frame
#' @param flag_column Character, name of boolean flag column
#' @param total_sequences Integer, total number of sequences
#' @return Character, formatted metric
format_quality_metric <- function(data, flag_column, total_sequences) {
  if (!flag_column %in% names(data)) {
    return("Not calculated")
  }
  
  count <- sum(data[[flag_column]], na.rm = TRUE)
  percentage <- round(100 * count / total_sequences, 1)
  
  sprintf("%d (%.1f%%)", count, percentage)
}

## ---- DETAILED STATISTICS ----------------------------------------------------
#' Generate detailed statistics for each category
#' @param data Data frame to analyze
#' @return List with detailed statistics
generate_detailed_statistics <- function(data) {
  if (is.null(data) || !is.data.frame(data)) {
    return(list(error = "No data available"))
  }
  
  stats <- list()
  
  # Basic counts
  stats$basic <- list(
    total_sequences = nrow(data),
    total_countries = length(unique(data$iso3c[!is.na(data$iso3c)])),
    total_continents = length(unique(data$continent[
      !is.na(data$continent) & data$continent != "Unknown"
    ]))
  )
  
  # Temporal statistics
  if ("date" %in% names(data)) {
    valid_dates <- data$date[!is.na(data$date)]
    if (length(valid_dates) > 0) {
      stats$temporal <- list(
        date_range = range(valid_dates),
        span_years = as.numeric(difftime(
          max(valid_dates), 
          min(valid_dates), 
          units = "days"
        )) / 365.25,
        sequences_with_dates = length(valid_dates),
        date_coverage = length(valid_dates) / nrow(data)
      )
    }
  }
  
  # Geographic statistics
  stats$geographic <- calculate_geographic_stats(data)
  
  # Quality statistics
  stats$quality <- list(
    with_pubmed = sum(data$has_pubmed %||% FALSE, na.rm = TRUE),
    with_coordinates = sum(data$has_coordinates %||% FALSE, na.rm = TRUE),
    with_complete_metadata = sum(data$complete_metadata %||% FALSE, na.rm = TRUE),
    pubmed_rate = mean(data$has_pubmed %||% FALSE, na.rm = TRUE),
    coordinate_rate = mean(data$has_coordinates %||% FALSE, na.rm = TRUE),
    completeness_rate = mean(data$complete_metadata %||% FALSE, na.rm = TRUE)
  )
  
  # Host statistics
  if ("host" %in% names(data)) {
    host_counts <- table(data$host[!is.na(data$host)])
    stats$hosts <- list(
      total_hosts = length(host_counts),
      host_counts = as.list(host_counts),
      top_host = names(host_counts)[which.max(host_counts)]
    )
  }
  
  # Virus type statistics
  if ("virus_type" %in% names(data)) {
    type_counts <- table(data$virus_type[!is.na(data$virus_type)])
    stats$virus_types <- list(
      total_types = length(type_counts),
      type_counts = as.list(type_counts),
      top_type = names(type_counts)[which.max(type_counts)]
    )
  }
  
  return(stats)
}

## ---- SUMMARY TEXT GENERATION ------------------------------------------------
#' Generate human-readable summary text
#' @param data Data frame to summarize
#' @return Character, formatted summary text
generate_summary_text <- function(data) {
  if (is.null(data) || !is.data.frame(data) || nrow(data) == 0) {
    return("No data available for summary")
  }
  
  stats <- generate_detailed_statistics(data)
  
  lines <- c(
    "=== Dataset Summary ===",
    "",
    paste("Total sequences:", stats$basic$total_sequences),
    paste("Countries:", stats$basic$total_countries),
    paste("Continents:", stats$basic$total_continents)
  )
  
  # Add temporal info if available
  if (!is.null(stats$temporal)) {
    lines <- c(lines, "",
      paste("Date range:", 
            format(stats$temporal$date_range[1], "%Y-%m-%d"), 
            "to",
            format(stats$temporal$date_range[2], "%Y-%m-%d")),
      paste("Temporal span:", round(stats$temporal$span_years, 1), "years")
    )
  }
  
  # Add quality info
  lines <- c(lines, "",
    "Data Quality:",
    paste("  - PubMed IDs:", stats$quality$with_pubmed, 
          sprintf("(%.1f%%)", stats$quality$pubmed_rate * 100)),
    paste("  - Coordinates:", stats$quality$with_coordinates,
          sprintf("(%.1f%%)", stats$quality$coordinate_rate * 100)),
    paste("  - Complete metadata:", stats$quality$with_complete_metadata,
          sprintf("(%.1f%%)", stats$quality$completeness_rate * 100))
  )
  
  return(paste(lines, collapse = "\n"))
}

## ---- QUICK STATS SUMMARY ----------------------------------------------------
#' Generate quick one-line summary
#' @param data Data frame to summarize
#' @return Character, one-line summary
generate_quick_summary <- function(data) {
  if (is.null(data) || !is.data.frame(data) || nrow(data) == 0) {
    return("No data loaded")
  }
  
  paste(
    nrow(data), "sequences",
    "|",
    length(unique(data$iso3c[!is.na(data$iso3c)])), "countries",
    "|",
    sum(data$has_coordinates %||% FALSE, na.rm = TRUE), "with coordinates"
  )
}

log_app_event("data", "INFO", "Data summary generation functions loaded")