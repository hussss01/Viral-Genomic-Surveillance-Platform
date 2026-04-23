# TABLE SELECTION
# Purpose: Row selection processing and management
# Contains:
# - Selection validation
# - Selection summary generation
# - Selection history tracking
# - Selected data extraction

#' Process table row selection
#' @param selected_indices Integer vector of selected row indices
#' @param data Data frame being displayed
#' @return List with selection summary
process_table_selection <- function(selected_indices, data) {
  if (is.null(selected_indices) || length(selected_indices) == 0 || 
      is.null(data) || nrow(data) == 0) {
    return(list(
      count = 0,
      summary = "No rows selected",
      selected_data = NULL
    ))
  }
  
  tryCatch({
    # Validate indices
    valid_indices <- selected_indices[selected_indices > 0 & 
                                      selected_indices <= nrow(data)]
    
    if (length(valid_indices) == 0) {
      return(list(
        count = 0,
        summary = "Invalid selection",
        selected_data = NULL
      ))
    }
    
    selected_data <- data[valid_indices, , drop = FALSE]
    
    # Generate selection summary
    summary_lines <- c(
      paste("Selected rows:", length(valid_indices))
    )
    
    # Geographic summary
    if ("iso3c" %in% names(selected_data)) {
      unique_countries <- unique(selected_data$iso3c[
        !is.na(selected_data$iso3c)
      ])
      summary_lines <- c(summary_lines, 
                        paste("Countries:", length(unique_countries)))
      
      if (length(unique_countries) <= 5) {
        summary_lines <- c(summary_lines, 
          paste("Country codes:", paste(unique_countries, collapse = ", ")))
      }
    }
    
    # Temporal summary
    if ("date" %in% names(selected_data) && any(!is.na(selected_data$date))) {
      date_range <- range(selected_data$date, na.rm = TRUE)
      summary_lines <- c(summary_lines, 
        paste("Date range:", format(date_range[1], "%Y-%m-%d"), "to", 
              format(date_range[2], "%Y-%m-%d")))
    }
    
    # Host summary
    if ("host" %in% names(selected_data)) {
      unique_hosts <- unique(selected_data$host[
        !is.na(selected_data$host) & selected_data$host != "Unknown"
      ])
      if (length(unique_hosts) > 0) {
        summary_lines <- c(summary_lines, 
          paste("Host species:", paste(unique_hosts, collapse = ", ")))
      }
    }
    
    # Virus type summary
    if ("virus_type" %in% names(selected_data)) {
      unique_types <- unique(selected_data$virus_type[
        !is.na(selected_data$virus_type) & 
        selected_data$virus_type != "Unknown"
      ])
      if (length(unique_types) > 0) {
        summary_lines <- c(summary_lines, 
          paste("Virus types:", paste(unique_types, collapse = ", ")))
      }
    }
    
    summary_text <- paste(summary_lines, collapse = "\n")
    
    # Store selection in history
    selection_record <- list(
      timestamp = Sys.time(),
      count = length(valid_indices),
      indices = valid_indices,
      summary = summary_text
    )
    
    # Add to history
    add_to_selection_history(selection_record)
    
    log_app_event("table", "DEBUG", 
                 paste("Processed selection:", length(valid_indices), "rows"))
    
    return(list(
      count = length(valid_indices),
      summary = summary_text,
      selected_data = selected_data,
      selection_record = selection_record
    ))
    
  }, error = function(e) {
    handle_table_error(e, "processing table selection")
    return(list(
      count = 0,
      summary = "Error processing selection",
      selected_data = NULL
    ))
  })
}

#' Add selection to history
#' @param selection_record List with selection details
add_to_selection_history <- function(selection_record) {
  table_state_env$selection_history <- append(
    table_state_env$selection_history,
    list(selection_record),
    after = 0
  )
  
  # Keep only last 10 selections
  if (length(table_state_env$selection_history) > 10) {
    table_state_env$selection_history <- table_state_env$selection_history[1:10]
  }
}

#' Get selected data from table
#' @param table_data Data frame displayed in table
#' @param selected_indices Integer vector of selected row indices
#' @return Data frame with selected rows, or NULL if invalid selection
get_selected_table_data <- function(table_data, selected_indices) {
  if (is.null(selected_indices) || length(selected_indices) == 0 ||
      is.null(table_data) || nrow(table_data) == 0) {
    return(NULL)
  }
  
  tryCatch({
    valid_indices <- selected_indices[selected_indices > 0 & 
                                      selected_indices <= nrow(table_data)]
    
    if (length(valid_indices) == 0) {
      return(NULL)
    }
    
    return(table_data[valid_indices, , drop = FALSE])
    
  }, error = function(e) {
    handle_table_error(e, "getting selected table data")
    return(NULL)
  })
}

#' Export table data to CSV format
#' @param data Data frame to export
#' @param filename Character, filename for export
#' @param selected_only Logical, export only selected rows
#' @param selected_indices Integer vector of selected row indices
#' @return Character, file path of exported data or NULL on error
export_table_data <- function(data, filename = NULL, selected_only = FALSE, 
                              selected_indices = NULL) {
  tryCatch({
    # Determine what data to export
    export_data <- if (selected_only && !is.null(selected_indices)) {
      get_selected_table_data(data, selected_indices)
    } else {
      data
    }
    
    if (is.null(export_data) || nrow(export_data) == 0) {
      log_app_event("table", "WARN", "No data to export")
      return(NULL)
    }
    
    # Generate filename if not provided
    if (is.null(filename)) {
      timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
      suffix <- if (selected_only) "_selected" else "_all"
      filename <- paste0("outbreak_data", suffix, "_", timestamp, ".csv")
    }
    
    # Ensure export directory exists
    export_dir <- if (exists("DATA_CONFIG", envir = .GlobalEnv)) {
      DATA_CONFIG$export_dir %||% "exports/"
    } else {
      "exports/"
    }
    
    if (!dir.exists(export_dir)) {
      dir.create(export_dir, recursive = TRUE)
    }
    
    # Full file path
    file_path <- file.path(export_dir, filename)
    
    # Write CSV
    utils::write.csv(export_data, file_path, row.names = FALSE)
    
    log_app_event("table", "INFO", 
                 paste("Data exported successfully:", nrow(export_data), 
                       "rows to", file_path))
    return(file_path)
    
  }, error = function(e) {
    handle_table_error(e, "exporting table data")
    return(NULL)
  })
}

log_app_event("table", "INFO", "Table selection utilities loaded")