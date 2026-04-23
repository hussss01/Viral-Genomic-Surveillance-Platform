# DATA PROCESSING AND TRANSFORMATION
# Purpose: Data transformation, date parsing, and metadata extraction
# Contains:
# - Date parsing with multiple formats
# - Categorical data standardization
# - Virus metadata extraction
# - Quality flag assignment
# - Data finalization

## ---- DATE PARSING -----------------------------------------------------------
#' Parse outbreak dates with multiple format support
#' @param data Data frame with date column
#' @return Data frame with parsed and enriched date columns
parse_outbreak_dates <- function(data) {
  if (!"date" %in% names(data)) {
    log_app_event("data", "WARN", "No date column found")
    return(data)
  }
  
  log_app_event("data", "DEBUG", "Parsing outbreak dates")
  
  tryCatch({
    # Initialize parsed dates vector
    parsed <- rep(as.Date(NA), nrow(data))
    
    # Try each format in order
    for (fmt in DATE_FORMATS) {
      try_parsed <- suppressWarnings(as.Date(data$date, format = fmt))
      fill <- is.na(parsed) & !is.na(try_parsed)
      parsed[fill] <- try_parsed[fill]
    }
    
    # Final attempt with automatic parsing for remaining unparsed dates
    need_parsing <- is.na(parsed)
    if (any(need_parsing)) {
      parsed[need_parsing] <- suppressWarnings(as.Date(data$date[need_parsing]))
    }
    
    # Assign parsed dates
    data$date <- parsed
    
    # Extract temporal components
    data$year <- as.integer(format(data$date, "%Y"))
    data$month <- as.integer(format(data$date, "%m"))
    data$month_year <- ifelse(is.na(data$date), NA_character_, 
                              format(data$date, "%Y-%m"))
    data$quarter <- ifelse(is.na(data$month), NA_character_, 
                          paste0("Q", ceiling(data$month / 3)))
    data$year_quarter <- ifelse(is.na(data$year) | is.na(data$quarter), 
                                NA_character_,
                                paste0(data$year, "-", data$quarter))
    
    valid_dates <- sum(!is.na(data$date))
    log_app_event("data", "INFO", 
                  paste("Date parsing:", valid_dates, "of", nrow(data), "dates parsed"))
    
    return(data)
    
  }, error = function(e) {
    handle_data_error(e, "parsing dates", data)
  })
}

## ---- CATEGORICAL STANDARDIZATION --------------------------------------------
#' Standardize categorical variables
#' @param data Data frame to standardize
#' @return Data frame with standardized categorical variables
standardize_categorical_data <- function(data) {
  log_app_event("data", "DEBUG", "Standardizing categorical variables")
  
  tryCatch({
    # Standardize host categories
    if ("host" %in% names(data)) {
      # Set empty/NA to Unknown
      data$host[is.na(data$host) | data$host == ""] <- "Unknown"
      
      # Title case normalization
      data$host <- tools::toTitleCase(tolower(trimws(data$host)))
      
      # Apply standard mappings
      for (old_name in names(HOST_MAPPINGS)) {
        data$host[data$host == old_name] <- HOST_MAPPINGS[[old_name]]
      }
      
      log_app_event("data", "DEBUG", 
                    paste("Standardized", length(unique(data$host)), "host categories"))
    }
    
    # Clean up text fields
    for (col in TEXT_COLUMNS) {
      if (col %in% names(data)) {
        data[[col]][is.na(data[[col]])] <- ""
        data[[col]] <- trimws(data[[col]])
      }
    }
    
    return(data)
    
  }, error = function(e) {
    handle_data_error(e, "standardizing categorical data", data)
  })
}

## ---- GEOGRAPHY NORMALIZATION ------------------------------------------------
#' Ensure geographic fields are present and normalized
#' @param data Data frame with country information
#' @return Data frame with iso3c, geo_loc_name, and continent
ensure_geo_fields <- function(data) {
  log_app_event("data", "DEBUG", "Normalizing geographic fields")
  
  tryCatch({
    # Determine if country column contains ISO3 codes
    looks_iso3 <- !is.na(data$country) & grepl("^[A-Z]{3}$", data$country)
    
    # Convert to ISO3 if needed
    iso3c <- ifelse(
      looks_iso3, 
      data$country,
      suppressWarnings(countrycode::countrycode(data$country, "country.name", "iso3c"))
    )
    
    # Get full country names and continents from ISO3
    name_from_iso3 <- suppressWarnings(
      countrycode::countrycode(iso3c, "iso3c", "country.name")
    )
    continent_from_iso3 <- suppressWarnings(
      countrycode::countrycode(iso3c, "iso3c", "continent")
    )
    
    # Assign normalized fields
    data$iso3c <- iso3c
    
    if (!"geo_loc_name" %in% names(data)) {
      data$geo_loc_name <- name_from_iso3
    }
    
    if (!"continent" %in% names(data)) {
      data$continent <- continent_from_iso3
    }
    
    log_app_event("data", "DEBUG", 
                  paste("Geographic normalization completed:",
                        sum(!is.na(data$iso3c)), "valid ISO3 codes"))
    
    return(data)
    
  }, error = function(e) {
    handle_data_error(e, "normalizing geographic fields", data)
  })
}

## ---- VIRUS METADATA EXTRACTION ----------------------------------------------
#' Extract virus/serotype metadata and derive unified virus_type
#' @param data Data frame with virus and serotype columns
#' @return Data frame with normalized virus information
extract_virus_metadata <- function(data) {
  log_app_event("data", "DEBUG", "Extracting virus metadata")
  
  tryCatch({
    # Ensure columns exist
    if (!"virus" %in% names(data)) {
      data$virus <- NA_character_
    }
    if (!"serotype" %in% names(data)) {
      data$serotype <- NA_character_
    }
    
    # Normalization helper
    norm <- function(x) {
      x <- trimws(as.character(x))
      x[x %in% c("", "NA", "N/A", "NULL", "null")] <- NA_character_
      x
    }
    
    # Normalize virus and serotype
    data$virus <- norm(data$virus)
    data$serotype <- toupper(norm(data$serotype))  # Serotypes usually uppercase: O, A, SAT1
    
    # Derive unified type field (preference: serotype > virus > Unknown)
    data$virus_type <- dplyr::coalesce(data$serotype, data$virus, "Unknown")
    
    log_app_event("data", "DEBUG", 
                  paste("Virus metadata extraction completed:",
                        length(unique(data$virus_type[data$virus_type != "Unknown"])), 
                        "distinct types"))
    
    return(data)
    
  }, error = function(e) {
    handle_data_error(e, "extracting virus metadata", data)
  })
}

## ---- QUALITY FLAGS ----------------------------------------------------------
#' Add quality control flags to processed data
#' @param data Data frame to add flags to
#' @return Data frame with quality flag columns
add_quality_flags <- function(data) {
  log_app_event("data", "DEBUG", "Adding quality control flags")
  
  tryCatch({
    # Basic presence flags
    data$has_pubmed <- !is.na(data$pubmed_id) & data$pubmed_id != ""
    data$has_coordinates <- !is.na(data$lat) & !is.na(data$lon)
    data$has_valid_date <- !is.na(data$date)
    
    # Host information flag
    data$has_host_info <- if ("host" %in% names(data)) {
      !is.na(data$host) & data$host != "Unknown"
    } else {
      rep(FALSE, nrow(data))
    }
    
    # Metadata completeness flag
    data$complete_metadata <- data$has_valid_date &
                              !is.na(data$geo_loc_name) & 
                              data$geo_loc_name != "" &
                              data$has_host_info
    
    # Coordinate reliability flag
    if (!"match_method" %in% names(data)) {
      data$match_method <- NA_character_
    }
    data$coordinate_method_reliable <- data$match_method %in% 
      c("iso3_direct", "name_exact", "countrycode_fuzzy")
    
    # Date plausibility flag
    current_year <- as.numeric(format(Sys.Date(), "%Y"))
    data$date_plausible <- !is.na(data$year) & 
                           data$year >= 1950 & 
                           data$year <= current_year
    
    log_app_event("data", "DEBUG", 
                  paste("Quality flags added:",
                        sum(data$complete_metadata, na.rm = TRUE), 
                        "records with complete metadata"))
    
    return(data)
    
  }, error = function(e) {
    handle_data_error(e, "adding quality flags", data)
  })
}

## ---- DATA FINALIZATION ------------------------------------------------------
#' Final validation and cleanup of processed data
#' @param data Data frame to finalize
#' @return Clean, validated data frame
finalize_processed_data <- function(data) {
  log_app_event("data", "DEBUG", "Finalizing processed data")
  
  tryCatch({
    # Remove completely empty rows
    empty_rows <- rowSums(is.na(data)) == ncol(data)
    if (any(empty_rows)) {
      data <- data[!empty_rows, ]
      log_app_event("data", "DEBUG", 
                    paste("Removed", sum(empty_rows), "completely empty rows"))
    }
    
    # Ensure critical columns exist
    if (!"lat" %in% names(data)) {
      data$lat <- NA_real_
    }
    if (!"lon" %in% names(data)) {
      data$lon <- NA_real_
    }
    if (!"year" %in% names(data) && "date" %in% names(data)) {
      data$year <- as.integer(format(data$date, "%Y"))
    }
    if (!"virus_type" %in% names(data)) {
      data$virus_type <- "Unknown"
    }
    
    # Backfill continent from coordinates if missing
    need_continent <- is.na(data$continent) | data$continent == ""
    if (any(need_continent) && "lat" %in% names(data) && "lon" %in% names(data)) {
      data$continent[need_continent] <- map_coordinates_to_continent(
        data$lat[need_continent], 
        data$lon[need_continent]
      )
    }
    
    log_app_event("data", "DEBUG", 
                  paste("Data finalization completed:", nrow(data), "final records"))
    
    return(data)
    
  }, error = function(e) {
    handle_data_error(e, "finalizing processed data", data)
  })
}

## ---- MAIN PROCESSING FUNCTION -----------------------------------------------
#' Process raw data into analysis-ready format
#' @param raw_data Data frame with raw outbreak data
#' @param force_coords Logical, force coordinate reloading
#' @return Data frame with processed and enriched data, or NULL on failure
process_data <- function(raw_data, force_coords = FALSE) {
  if (is.null(raw_data) || !is.data.frame(raw_data) || nrow(raw_data) == 0) {
    log_app_event("data", "WARN", "No raw data provided for processing")
    return(NULL)
  }
  
  log_app_event("data", "INFO", paste("Processing", nrow(raw_data), "records"))
  processing_start <- Sys.time()
  
  tryCatch({
    data <- raw_data
    
    # Step 1: Parse and validate dates
    log_app_event("data", "DEBUG", "Step 1: Parsing dates")
    data <- parse_outbreak_dates(data)
    
    # Step 2: Standardize categorical variables
    log_app_event("data", "DEBUG", "Step 2: Standardizing categorical variables")
    data <- standardize_categorical_data(data)
    
    # Step 3: Normalize geography
    log_app_event("data", "DEBUG", "Step 3: Normalizing geography")
    data <- ensure_geo_fields(data)
    
    # Step 4: Add geographic coordinates (timed separately)
    log_app_event("data", "DEBUG", "Step 4: Adding geographic coordinates")
    coord_start <- Sys.time()
    data <- add_geographic_coordinates(data, force_coords)
    coord_time <- as.numeric(difftime(Sys.time(), coord_start, units = "secs"))
    
    # Step 5: Extract virus types and metadata
    log_app_event("data", "DEBUG", "Step 5: Extracting virus metadata")
    data <- extract_virus_metadata(data)
    
    # Step 6: Add quality control flags
    log_app_event("data", "DEBUG", "Step 6: Adding quality flags")
    data <- add_quality_flags(data)
    
    # Step 7: Final validation and cleanup
    log_app_event("data", "DEBUG", "Step 7: Final validation")
    data <- finalize_processed_data(data)
    
    # Attach processing metadata
    processing_time <- as.numeric(difftime(Sys.time(), processing_start, units = "secs"))
    attr(data, "processing_time") <- processing_time
    attr(data, "coord_match_time") <- coord_time
    attr(data, "processed_at") <- Sys.time()
    
    log_app_event("data", "INFO", 
                  paste("Data processing completed in", 
                        round(processing_time, 2), "seconds"))
    
    return(data)
    
  }, error = function(e) {
    handle_data_error(e, "processing data")
    return(NULL)
  })
}

log_app_event("data", "INFO", "Data processing functions loaded")