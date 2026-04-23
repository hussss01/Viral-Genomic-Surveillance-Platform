# AUSPICE DATA CONVERSION
# Metadata processing and data transformation for Auspice format

#' Convert sequence data to Auspice metadata format
#' @param sequence_data Data frame with sequence information
#' @param include_quality_flags Logical, include quality assessment
#' @return Data frame in Auspice format
convert_to_auspice_metadata <- function(sequence_data, include_quality_flags = TRUE) {
  tryCatch({
    # Normalize / validate input
    if (is.null(sequence_data)) {
      log_app_event("auspice", "WARN", "No sequence data provided for metadata conversion")
      return(NULL)
    }
    
    if (is.function(sequence_data)) {
      sequence_data <- sequence_data()
    }

    # Validate it's a data frame
    if (is.atomic(sequence_data) && !is.list(sequence_data)) {
      stop("convert_to_auspice_metadata(): expected data.frame, got atomic vector.")
    }

    # Coerce to data frame
    if (!is.data.frame(sequence_data)) {
      sequence_data <- tryCatch(
        as.data.frame(sequence_data, stringsAsFactors = FALSE),
        error = function(e) sequence_data
      )
    }
    
    if (!is.data.frame(sequence_data) || nrow(sequence_data) == 0) {
      log_app_event("auspice", "WARN", 
                    "Sequence data not a non-empty data.frame after normalization")
      return(NULL)
    }

    # Check required columns
    needed <- c("accession", "date", "country")
    missing <- setdiff(needed, names(sequence_data))
    if (length(missing)) {
      stop(sprintf("convert_to_auspice_metadata(): missing required columns: %s",
                   paste(missing, collapse = ", ")))
    }

    # Helper function to get column or NA
    col_or_na <- function(df, nm) {
      if (nm %in% names(df)) df[[nm]] else rep(NA, nrow(df))
    }

    # Build metadata
    acc <- sequence_data[["accession"]]
    dt  <- sequence_data[["date"]]
    ctry <- sequence_data[["country"]]

    meta <- data.frame(
      strain        = make_valid_strain_names(acc),
      accession     = as.character(acc),
      date          = format_dates_for_auspice(dt),
      year          = extract_year_from_date(dt),
      month         = extract_month_from_date(dt),
      decimal_date  = convert_to_decimal_date(dt),
      country       = ctry,
      region        = col_or_na(sequence_data, "region"),
      continent     = col_or_na(sequence_data, "continent"),
      host          = col_or_na(sequence_data, "host"),
      virus         = col_or_na(sequence_data, "virus"),
      serotype      = col_or_na(sequence_data, "serotype"),
      virus_type    = if ("virus_type" %in% names(sequence_data))
                        sequence_data[["virus_type"]] 
                      else col_or_na(sequence_data, "serotype"),
      isolate       = col_or_na(sequence_data, "isolate"),
      latitude      = if ("lat" %in% names(sequence_data)) 
                        sequence_data[["lat"]] 
                      else col_or_na(sequence_data, "latitude"),
      longitude     = if ("lon" %in% names(sequence_data)) 
                        sequence_data[["lon"]] 
                      else col_or_na(sequence_data, "longitude"),
      pubmed_id     = col_or_na(sequence_data, "pubmed_id"),
      stringsAsFactors = FALSE
    )

    # Remove invalid strains
    ok_strain <- !is.na(meta$strain) & nzchar(meta$strain)
    if (sum(ok_strain) < nrow(meta)) {
      log_app_event("auspice", "WARN",
                    paste("Removed", nrow(meta) - sum(ok_strain), 
                          "rows with empty strain"))
      meta <- meta[ok_strain, , drop = FALSE]
    }
    
    # Ensure uniqueness
    if (any(duplicated(meta$strain))) {
      ndup <- sum(duplicated(meta$strain))
      log_app_event("auspice", "WARN", 
                    paste("Deduplicating", ndup, "duplicate strain names"))
      meta$strain <- make.unique(meta$strain, sep = "_")
    }
    
    rownames(meta) <- NULL
    
    if (!nrow(meta)) {
      log_app_event("auspice", "ERROR", 
                    "No valid sequences remaining after filtering")
      return(NULL)
    }

    # Add coordinate flag
    meta$has_coordinates <- !is.na(meta$latitude) & !is.na(meta$longitude)

    # Add quality flags
    if (isTRUE(include_quality_flags)) {
      meta$data_quality <- assess_sequence_quality(meta)
      meta$complete_metadata <- check_metadata_completeness(
        data.frame(
          strain  = meta$strain,
          date    = meta$date,
          country = meta$country,
          host    = meta$host,
          stringsAsFactors = FALSE
        )
      )
    } else {
      meta$data_quality <- NA_character_
      meta$complete_metadata <- FALSE
    }

    log_app_event("auspice", "INFO",
                  paste("Successfully converted", nrow(meta), 
                        "sequences to Auspice format"))
    meta

  }, error = function(e) {
    info <- handle_auspice_error(e, "metadata conversion")
    log_app_event("auspice", "ERROR", 
                  paste("Failed to convert metadata:", info$technical_details))
    NULL
  })
}

#' Create valid strain names from accessions
#' @param accessions Character vector of accession IDs
#' @return Character vector of valid strain names
make_valid_strain_names <- function(accessions) {
  nm <- as.character(accessions)
  nm[is.na(nm) | !nzchar(nm)] <- "NA"
  nm <- gsub("[^A-Za-z0-9._-]", "_", nm)
  nm <- gsub("_{2,}", "_", nm)
  nm <- gsub("^_|_$", "", nm)
  empties <- which(!nzchar(nm) | is.na(nm))
  if (length(empties)) nm[empties] <- paste0("seq_", empties)
  make.unique(nm, sep = "_")
}

#' Format dates for Auspice (ISO format)
#' @param dates Vector of dates
#' @return Character vector of formatted dates
format_dates_for_auspice <- function(dates) {
  formatted_dates <- character(length(dates))
  
  for (i in seq_along(dates)) {
    if (is.na(dates[i])) {
      formatted_dates[i] <- NA_character_
    } else {
      formatted_dates[i] <- format(as.Date(dates[i]), "%Y-%m-%d")
    }
  }
  
  formatted_dates
}

#' Convert dates to decimal year format
#' @param dates Vector of dates
#' @return Numeric vector of decimal years
convert_to_decimal_date <- function(dates) {
  sapply(dates, function(date) {
    if (is.na(date)) return(NA_real_)
    
    date_obj <- as.Date(date)
    year <- as.numeric(format(date_obj, "%Y"))
    start_of_year <- as.Date(paste0(year, "-01-01"))
    day_of_year <- as.numeric(date_obj - start_of_year) + 1
    days_in_year <- as.numeric(as.Date(paste0(year + 1, "-01-01")) - start_of_year)
    
    year + (day_of_year - 1) / days_in_year
  })
}

#' Extract year from dates
#' @param dates Vector of dates
#' @return Integer vector of years
extract_year_from_date <- function(dates) {
  sapply(dates, function(date) {
    if (is.na(date)) return(NA_integer_)
    as.integer(format(as.Date(date), "%Y"))
  })
}

#' Extract month from dates
#' @param dates Vector of dates
#' @return Integer vector of months
extract_month_from_date <- function(dates) {
  sapply(dates, function(date) {
    if (is.na(date)) return(NA_integer_)
    as.integer(format(as.Date(date), "%m"))
  })
}

#' Clean and standardize country names
#' @param geo_locations Character vector of location strings
#' @return Character vector of cleaned country names
clean_country_names <- function(geo_locations) {
  sapply(geo_locations, function(location) {
    if (is.na(location) || location == "") return("Unknown")
    
    if (grepl(":", location)) {
      country <- trimws(strsplit(location, ":")[[1]][1])
    } else {
      country <- trimws(location)
    }
    
    country <- gsub("^USA$|^United States$", "United States of America", country)
    country <- gsub("^UK$|^United Kingdom$", "United Kingdom", country)
    
    if (country == "" || is.na(country)) "Unknown" else country
  })
}

#' Clean and standardize host names
#' @param hosts Character vector of host names
#' @return Character vector of cleaned host names
clean_host_names <- function(hosts) {
  sapply(hosts, function(host) {
    if (is.na(host) || host == "") return("Unknown")
    
    host <- tools::toTitleCase(tolower(trimws(host)))
    
    host <- gsub("^Cattle$|^Cow$|^Bull$|^Calf$", "Cattle", host)
    host <- gsub("^Pig$|^Swine$|^Hog$", "Swine", host)
    host <- gsub("^Sheep$|^Lamb$", "Sheep", host)
    host <- gsub("^Goat$|^Kid$", "Goat", host)
    
    host
  })
}

#' Clean and truncate isolate names
#' @param isolates Character vector of isolate names
#' @return Character vector of cleaned isolates
clean_isolate_names <- function(isolates) {
  sapply(isolates, function(isolate) {
    if (is.na(isolate) || isolate == "") return("")
    
    isolate <- trimws(gsub("\\s+", " ", isolate))
    
    if (nchar(isolate) > 50) {
      isolate <- paste0(substr(isolate, 1, 47), "...")
    }
    
    isolate
  })
}

#' Check metadata completeness for each record
#' @param metadata Data frame with minimal metadata
#' @return Logical vector indicating completeness
check_metadata_completeness <- function(metadata) {
  vapply(seq_len(nrow(metadata)), function(i) {
    strain_ok <- !is.na(metadata$strain[i]) && 
      nzchar(as.character(metadata$strain[i])) && 
      as.character(metadata$strain[i]) != "Unknown"
    
    date_ok <- !is.na(metadata$date[i]) && 
      nzchar(as.character(metadata$date[i])) && 
      as.character(metadata$date[i]) != "Unknown"
    
    country_ok <- !is.na(metadata$country[i]) && 
      nzchar(as.character(metadata$country[i])) && 
      as.character(metadata$country[i]) != "Unknown"
    
    host_ok <- !is.na(metadata$host[i]) && 
      nzchar(as.character(metadata$host[i])) && 
      as.character(metadata$host[i]) != "Unknown"
    
    isTRUE(strain_ok) && isTRUE(date_ok) && isTRUE(country_ok) && isTRUE(host_ok)
  }, FUN.VALUE = logical(1))
}

#' Assess sequence data quality
#' @param metadata Data frame with metadata
#' @return Character vector of quality levels
assess_sequence_quality <- function(metadata) {
  vapply(seq_len(nrow(metadata)), function(i) {
    score <- 0
    
    date_val <- metadata$date[i]
    if (isTRUE(!is.na(date_val)) && isTRUE(nzchar(as.character(date_val)))) {
      score <- score + 3
    }
    
    lat_val <- metadata$latitude[i]
    lon_val <- metadata$longitude[i]
    if (isTRUE(!is.na(lat_val)) && isTRUE(!is.na(lon_val))) {
      score <- score + 2
    }
    
    country_val <- metadata$country[i]
    if (isTRUE(!is.na(country_val)) && 
        isTRUE(as.character(country_val) != "Unknown")) {
      score <- score + 1
    }
    
    host_val <- metadata$host[i]
    if (isTRUE(!is.na(host_val)) && 
        isTRUE(as.character(host_val) != "Unknown")) {
      score <- score + 1
    }
    
    virus_val <- metadata$virus_type[i]
    if (isTRUE(!is.na(virus_val)) && 
        isTRUE(as.character(virus_val) != "Unknown")) {
      score <- score + 1
    }
    
    pubmed_val <- metadata$pubmed_id[i]
    if (isTRUE(!is.na(pubmed_val)) && isTRUE(nzchar(as.character(pubmed_val)))) {
      score <- score + 1
    }
    
    if (score >= 8) "High" else if (score >= 5) "Medium" else "Low"
  }, FUN.VALUE = character(1))
}

#' Assess date precision level
#' @param dates Character vector of dates
#' @return Character vector of precision levels
assess_date_precision <- function(dates) {
  sapply(dates, function(d) {
    if (is.na(d)) return("Unknown")
    
    ds <- as.character(d)
    if (is.na(ds) || !nzchar(ds)) return("Unknown")
    
    if (grepl("^\\d{4}-\\d{2}-\\d{2}$", ds, perl = TRUE)) {
      return("Day")
    } else if (grepl("^\\d{4}-\\d{2}$", ds, perl = TRUE)) {
      return("Month")
    } else if (grepl("^\\d{4}$", ds, perl = TRUE)) {
      return("Year")
    } else {
      return("Unknown")
    }
  }, USE.NAMES = FALSE)
}

#' Subsample sequences intelligently
#' @param metadata Data frame with metadata
#' @param target_size Target number of sequences
#' @return Subsampled data frame
subsample_sequences <- function(metadata, target_size) {
  tryCatch({
    if (nrow(metadata) <= target_size) {
      return(metadata)
    }
    
    log_app_event("auspice", "INFO", 
                  paste("Subsampling", nrow(metadata), "sequences to", target_size))
    
    # Subsample by year if available
    if ("year" %in% names(metadata) && !all(is.na(metadata$year))) {
      year_counts <- table(metadata$year)
      target_per_year <- ceiling(target_size / length(year_counts))
      
      sampled_indices <- integer(0)
      for (year in names(year_counts)) {
        year_indices <- which(metadata$year == year)
        sample_size <- min(target_per_year, length(year_indices))
        sampled_indices <- c(sampled_indices, sample(year_indices, sample_size))
      }
      
      if (length(sampled_indices) > target_size) {
        sampled_indices <- sample(sampled_indices, target_size)
      }
      
    } else {
      sampled_indices <- sample(seq_len(nrow(metadata)), target_size)
    }
    
    subsampled <- metadata[sampled_indices, ]
    log_app_event("auspice", "INFO", 
                  paste("Subsampling completed:", nrow(subsampled), "sequences retained"))
    
    subsampled
    
  }, error = function(e) {
    error_info <- handle_auspice_error(e, "sequence subsampling")
    log_app_event("auspice", "WARN", "Subsampling failed, using random sample")
    metadata[sample(seq_len(nrow(metadata)), min(target_size, nrow(metadata))), ]
  })
}

#' Prepare metadata for export
#' @param metadata Data frame with metadata
#' @return Data frame ready for export
prepare_metadata_for_export <- function(metadata) {
  export_cols <- c(
    "strain", "accession", "date", "year", "month", "decimal_date",
    "country", "region", "continent", "latitude", "longitude",
    "host", "virus_type", "isolate", "pubmed_id",
    "data_quality", "has_coordinates", "complete_metadata"
  )
  
  available_cols <- intersect(export_cols, names(metadata))
  export_data <- metadata[, available_cols, drop = FALSE]
  
  attr(export_data, "export_date") <- Sys.time()
  attr(export_data, "source") <- "Outbreak Sequence Database"
  
  export_data
}

#' Export phylogenetic metadata
#' @param metadata Data frame with metadata
#' @param filename Output file path
#' @param format Export format (csv, tsv, json)
#' @return Logical, TRUE if successful
export_phylo_metadata <- function(metadata, filename, format = "csv") {
  tryCatch({
    if (is.null(metadata) || nrow(metadata) == 0) {
      log_app_event("auspice", "WARN", "No metadata available for export")
      return(FALSE)
    }
    
    log_app_event("auspice", "INFO", 
                  paste("Exporting metadata in", format, "format:", filename))
    
    export_metadata <- prepare_metadata_for_export(metadata)
    
    success <- switch(format,
      "csv" = {
        write.csv(export_metadata, filename, row.names = FALSE)
        TRUE
      },
      "tsv" = {
        write.table(export_metadata, filename, sep = "\t", 
                   row.names = FALSE, quote = FALSE)
        TRUE
      },
      "json" = {
        jsonlite::write_json(export_metadata, filename, pretty = TRUE)
        TRUE
      },
      {
        log_app_event("auspice", "ERROR", paste("Unsupported export format:", format))
        FALSE
      }
    )
    
    if (success) {
      log_app_event("auspice", "INFO", "Metadata export completed successfully")
    }
    
    success
    
  }, error = function(e) {
    error_info <- handle_auspice_error(e, "metadata export")
    log_app_event("auspice", "ERROR", 
                  paste("Metadata export failed:", error_info$technical_details))
    FALSE
  })
}

log_app_event("auspice", "INFO", "Auspice data utilities loaded")