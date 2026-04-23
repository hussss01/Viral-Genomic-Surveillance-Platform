# TEMPORAL STATISTICS AND ANALYSIS
# Purpose: Statistical calculations, trend analysis, and summary generation
# Contains:
# - Comprehensive temporal statistics calculation
# - Simple trend analysis
# - Peak detection
# - Rate calculations
# - Summary text generation

## ---- TEMPORAL STATISTICS ----------------------------------------------------
#' Calculate temporal summary statistics
#' @param data Data frame with temporal data
#' @return List with temporal statistics
calculate_temporal_statistics <- function(data) {
  if (is.null(data) || !nrow(data) || !"date" %in% names(data)) {
    return(list(
      total_sequences = 0,
      date_range = c(NA, NA),
      time_span_years = NA,
      sequences_per_year = NA,
      peak_year = NA,
      trend = "insufficient_data"
    ))
  }
  
  tryCatch({
    log_app_event("temporal", "DEBUG", "Calculating temporal statistics")
    
    # Basic counts and ranges
    total_sequences <- nrow(data)
    date_range <- range(data$date, na.rm = TRUE)
    time_span_days <- as.numeric(difftime(date_range[2], date_range[1], units = "days"))
    time_span_years <- time_span_days / 365.25
    
    # Calculate rate statistics
    sequences_per_year <- if (time_span_years > 0) {
      total_sequences / time_span_years
    } else {
      NA
    }
    
    # Find peak periods
    year_counts <- table(data$year)
    peak_year <- as.numeric(names(year_counts)[which.max(year_counts)])
    peak_count <- max(year_counts)
    
    # Simple trend analysis
    trend_analysis <- calculate_simple_trend(data)
    
    # Geographic distribution over time
    geographic_stats <- if ("iso3c" %in% names(data)) {
      calculate_geographic_temporal_stats(data)
    } else {
      list()
    }
    
    # Host distribution over time
    host_stats <- if ("host" %in% names(data)) {
      calculate_host_temporal_stats(data)
    } else {
      list()
    }
    
    stats <- list(
      total_sequences = total_sequences,
      date_range = date_range,
      time_span_years = round(time_span_years, 1),
      sequences_per_year = round(sequences_per_year, 1),
      peak_year = peak_year,
      peak_count = peak_count,
      trend = trend_analysis,
      geographic_temporal = geographic_stats,
      host_temporal = host_stats,
      first_sequence = date_range[1],
      last_sequence = date_range[2],
      active_years = length(unique(data$year))
    )
    
    log_app_event("temporal", "INFO", "Temporal statistics calculation completed")
    return(stats)
    
  }, error = function(e) {
    handle_temporal_error(e, "calculating temporal statistics")
    return(list(error = e$message))
  })
}

## ---- TREND ANALYSIS ---------------------------------------------------------
#' Calculate simple trend analysis
#' @param data Data frame with temporal data
#' @return List with trend information
calculate_simple_trend <- function(data) {
  if (!"year" %in% names(data) || 
      length(unique(data$year)) < TEMPORAL_CONFIG$min_sequences_for_trend) {
    return(list(
      direction = "insufficient_data",
      strength = NA,
      description = "Not enough data for trend analysis"
    ))
  }
  
  tryCatch({
    # Aggregate by year
    year_counts <- as.data.frame(table(data$year))
    names(year_counts) <- c("year", "count")
    year_counts$year <- as.numeric(as.character(year_counts$year))
    
    # Simple linear regression
    trend_model <- lm(count ~ year, data = year_counts)
    slope <- coef(trend_model)[2]
    r_squared <- summary(trend_model)$r.squared
    p_value <- summary(trend_model)$coefficients[2, 4]
    
    # Interpret trend
    if (p_value > STATS_THRESHOLDS$trend_significance) {
      direction <- "stable"
      description <- "No significant trend detected"
    } else if (slope > 0) {
      direction <- "increasing"
      description <- paste("Increasing trend:", round(slope, 1), "sequences/year")
    } else {
      direction <- "decreasing"
      description <- paste("Decreasing trend:", round(abs(slope), 1), "sequences/year")
    }
    
    return(list(
      direction = direction,
      slope = slope,
      r_squared = r_squared,
      p_value = p_value,
      strength = r_squared,
      description = description
    ))
    
  }, error = function(e) {
    return(list(
      direction = "error",
      description = "Error calculating trend"
    ))
  })
}

## ---- SUMMARY TEXT GENERATION ------------------------------------------------
#' Generate comprehensive temporal summary text
#' @param data Data frame with temporal data
#' @return Character, formatted summary text
generate_temporal_summary_text <- function(data) {
  if (is.null(data) || !nrow(data)) {
    return("No temporal data available for analysis")
  }
  
  tryCatch({
    # Calculate comprehensive statistics
    stats <- calculate_temporal_statistics(data)
    
    if ("error" %in% names(stats)) {
      return(paste("Error generating temporal summary:", stats$error))
    }
    
    # Build summary text
    summary_lines <- c(
      "=== Temporal Analysis Summary ===",
      "",
      "Basic Statistics:",
      paste("• Total sequences:", stats$total_sequences),
      paste("• Date range:", format(stats$date_range[1], "%Y-%m-%d"), "to", 
            format(stats$date_range[2], "%Y-%m-%d")),
      paste("• Time span:", stats$time_span_years, "years"),
      paste("• Active years:", stats$active_years),
      ""
    )
    
    # Add rate information
    if (!is.na(stats$sequences_per_year)) {
      summary_lines <- c(summary_lines,
        "Temporal Patterns:",
        paste("• Average sequences per year:", stats$sequences_per_year),
        paste("• Peak year:", stats$peak_year, "(", stats$peak_count, "sequences)"))
    }
    
    # Add trend information
    if (!is.null(stats$trend) && "description" %in% names(stats$trend)) {
      summary_lines <- c(summary_lines,
        paste("• Trend:", stats$trend$description))
    }
    
    summary_lines <- c(summary_lines, "")
    
    # Add geographic temporal patterns
    if ("geographic_temporal" %in% names(stats) && 
        "total_countries" %in% names(stats$geographic_temporal)) {
      summary_lines <- c(summary_lines,
        "Geographic Patterns:",
        paste("• Countries represented:", stats$geographic_temporal$total_countries),
        "")
    }
    
    # Add host temporal patterns
    if ("host_temporal" %in% names(stats) && 
        "total_hosts" %in% names(stats$host_temporal)) {
      summary_lines <- c(summary_lines,
        "Host Patterns:",
        paste("• Host species represented:", stats$host_temporal$total_hosts),
        "")
    }
    
    # Add note about complex analysis
    summary_lines <- c(summary_lines,
      "Advanced Analysis:",
      "• For detailed temporal analysis including phylodynamics,",
      "  molecular clock analysis, and evolutionary rates,",
      "  please use the Phylogenetic Analysis tab.",
      "• This summary provides basic temporal statistics only."
    )
    
    return(paste(summary_lines, collapse = "\n"))
    
  }, error = function(e) {
    handle_temporal_error(e, "generating temporal summary text")
    return("Error generating temporal summary")
  })
}

## ---- FILTER OPTIONS HELPER --------------------------------------------------
#' Get temporal filter options for UI controls
#' @param data Data frame with temporal data
#' @return List with filter option choices
get_temporal_filter_options <- function(data) {
  if (is.null(data) || !nrow(data)) {
    return(list(
      years = c(),
      time_units = c("Year" = "year", "Quarter" = "quarter", "Month" = "month"),
      group_variables = c("None" = "")
    ))
  }
  
  tryCatch({
    # Year range options
    if ("year" %in% names(data)) {
      year_range <- range(data$year, na.rm = TRUE)
      years <- year_range[1]:year_range[2]
    } else {
      years <- c()
    }
    
    # Grouping variable options
    group_vars <- c("None" = "")
    
    if ("continent" %in% names(data)) {
      group_vars["Continent"] <- "continent"
    }
    
    if ("host" %in% names(data)) {
      group_vars["Host Species"] <- "host"
    }
    
    if ("virus_type" %in% names(data)) {
      group_vars["Virus Type"] <- "virus_type"
    }
    
    if ("region" %in% names(data)) {
      group_vars["Region"] <- "region"
    }
    
    return(list(
      years = years,
      time_units = c("Year" = "year", "Quarter" = "quarter", "Month" = "month"),
      group_variables = group_vars
    ))
    
  }, error = function(e) {
    handle_temporal_error(e, "generating temporal filter options")
    return(list(
      years = c(),
      time_units = c("Year" = "year"),
      group_variables = c("None" = "")
    ))
  })
}

log_app_event("temporal", "INFO", "Temporal statistics functions loaded")