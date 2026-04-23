# TABLE FORMATTING
# Purpose: Column standardization and data preparation
# Contains:
# - Column name standardization
# - Data cleaning
# - Column ordering
# - Content formatting
# - Display name generation

#' Standardize and validate column names for display
#' @param data Data frame with raw column names
#' @return Data frame with standardized column names
standardize_table_columns <- function(data) {
  if (is.null(data) || !is.data.frame(data) || ncol(data) == 0) {
    log_app_event("table", "WARN", "No data or columns to standardize")
    return(data)
  }
  
  log_app_event("table", "DEBUG", 
               paste("Standardizing", ncol(data), "columns for table display"))
  
  tryCatch({
    # Normalize column names to lowercase with underscores
    normalized_names <- tolower(names(data))
    normalized_names <- gsub("\\s+", "_", normalized_names)
    normalized_names <- gsub("\\.", "_", normalized_names)
    
    # Function to find best match for each column
    find_canonical_name <- function(col_name) {
      for (canonical in names(COLUMN_SYNONYMS)) {
        if (col_name %in% COLUMN_SYNONYMS[[canonical]]) {
          return(canonical)
        }
      }
      return(col_name)  # Keep original if no match found
    }
    
    # Apply canonical naming
    canonical_names <- sapply(normalized_names, find_canonical_name)
    names(data) <- canonical_names
    
    # Remove duplicate columns (keep first occurrence)
    data <- data[, !duplicated(names(data)), drop = FALSE]
    
    log_app_event("table", "INFO", 
                 paste("Column standardization completed:", ncol(data), 
                       "unique columns"))
    return(data)
    
  }, error = function(e) {
    handle_table_error(e, "standardizing columns", data)
  })
}

#' Prepare data for table display with formatting and validation
#' @param data Data frame with outbreak data
#' @return Data frame optimized for table display
prepare_table_data <- function(data) {
  if (is.null(data) || !is.data.frame(data) || nrow(data) == 0) {
    log_app_event("table", "WARN", "No data available for table preparation")
    return(create_empty_table_data())
  }
  
  log_app_event("table", "INFO", 
               paste("Preparing table data:", nrow(data), "rows,", 
                     ncol(data), "columns"))
  
  tryCatch({
    # Standardize column names
    display_data <- standardize_table_columns(data)
    
    # Handle missing or invalid data gracefully
    display_data <- clean_table_data(display_data)
    
    # Apply column ordering based on priority
    display_data <- order_table_columns(display_data)
    
    # Format data for display
    display_data <- format_table_content(display_data)
    
    # Limit columns if too many
    if (ncol(display_data) > TABLE_CONFIG$max_display_columns) {
      important_cols <- intersect(COLUMN_PRIORITY, names(display_data))
      other_cols <- setdiff(names(display_data), important_cols)
      selected_cols <- c(important_cols, 
                        other_cols[1:(TABLE_CONFIG$max_display_columns - 
                                     length(important_cols))])
      display_data <- display_data[, selected_cols, drop = FALSE]
      
      log_app_event("table", "INFO", 
                   paste("Limited display to", ncol(display_data), 
                         "most important columns"))
    }
    
    log_app_event("table", "INFO", 
                 paste("Table data preparation completed:", 
                       nrow(display_data), "rows"))
    return(display_data)
    
  }, error = function(e) {
    handle_table_error(e, "preparing table data")
    return(create_empty_table_data())
  })
}

#' Clean and validate table data
#' @param data Data frame to clean
#' @return Cleaned data frame
clean_table_data <- function(data) {
  # Handle missing values in character columns
  char_columns <- sapply(data, is.character)
  data[char_columns] <- lapply(data[char_columns], function(x) {
    x[is.na(x) | x == "NA" | x == "NULL"] <- ""
    trimws(x)
  })
  
  # Ensure date columns are properly formatted
  if ("date" %in% names(data)) {
    if (!inherits(data$date, "Date")) {
      data$date <- as.Date(data$date)
    }
  }
  
  # Ensure numeric columns are properly typed
  numeric_cols <- c("year", "month", "lat", "lon")
  for (col in intersect(numeric_cols, names(data))) {
    if (!is.numeric(data[[col]])) {
      data[[col]] <- as.numeric(data[[col]])
    }
  }
  
  return(data)
}

#' Order table columns by importance and logic
#' @param data Data frame to reorder
#' @return Data frame with reordered columns
order_table_columns <- function(data) {
  available_columns <- names(data)
  
  # Start with priority columns that exist
  ordered_columns <- intersect(COLUMN_PRIORITY, available_columns)
  
  # Add any remaining columns
  remaining_columns <- setdiff(available_columns, ordered_columns)
  ordered_columns <- c(ordered_columns, sort(remaining_columns))
  
  return(data[, ordered_columns, drop = FALSE])
}

#' Format table content for display
#' @param data Data frame to format
#' @return Formatted data frame
format_table_content <- function(data) {
  # Truncate long text content
  for (col in intersect(COLUMN_FORMATS$truncate_content, names(data))) {
    if (is.character(data[[col]])) {
      long_cells <- nchar(data[[col]]) > TABLE_CONFIG$max_cell_length
      data[[col]][long_cells] <- paste0(
        substr(data[[col]][long_cells], 1, TABLE_CONFIG$max_cell_length - 3),
        "..."
      )
    }
  }
  
  return(data)
}

#' Generate display names for table columns
#' @param data Data frame with column names
#' @return Named vector of display names
create_display_names <- function(data) {
  if (is.null(data) || ncol(data) == 0) {
    return(character(0))
  }
  
  column_names <- names(data)
  display_names <- ifelse(
    column_names %in% names(DISPLAY_NAME_MAP),
    DISPLAY_NAME_MAP[column_names],
    tools::toTitleCase(gsub("_", " ", column_names))
  )
  
  return(as.vector(display_names))
}

#' Create empty table data for error states
#' @return Data frame with placeholder content
create_empty_table_data <- function() {
  data.frame(
    Status = "No data available",
    Message = "Please log in and ensure data is loaded correctly",
    stringsAsFactors = FALSE
  )
}

log_app_event("table", "INFO", "Table formatting utilities loaded")