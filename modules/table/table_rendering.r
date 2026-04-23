# TABLE RENDERING
# Purpose: DT datatable creation and configuration
# Contains:
# - Interactive table creation
# - Column definitions
# - Table options
# - Callback functions
# - Empty/placeholder tables

#' Generate column definitions for DT
#' @param data Data frame to generate definitions for
#' @return List of DT column definitions
create_column_definitions <- function(data) {
  if (is.null(data) || ncol(data) == 0) {
    return(list())
  }
  
  tryCatch({
    column_defs <- list()
    
    # Apply width settings
    for (col_name in names(COLUMN_WIDTHS)) {
      col_index <- which(names(data) == col_name) - 1  # DT uses 0-based indexing
      if (length(col_index) > 0) {
        column_defs <- append(column_defs, list(list(
          width = COLUMN_WIDTHS[[col_name]],
          targets = col_index
        )))
      }
    }
    
    # Apply center alignment
    center_indices <- which(names(data) %in% COLUMN_FORMATS$center_align) - 1
    if (length(center_indices) > 0) {
      column_defs <- append(column_defs, list(list(
        className = "dt-center",
        targets = center_indices
      )))
    }
    
    # Ensure all columns remain searchable
    all_indices <- seq_len(ncol(data)) - 1
    for (idx in all_indices) {
      column_defs <- append(column_defs, list(list(
        targets = idx,
        searchable = TRUE
      )))
    }
    
    log_app_event("table", "DEBUG", 
                 paste("Created", length(column_defs), "column definitions"))
    return(column_defs)
    
  }, error = function(e) {
    handle_table_error(e, "creating column definitions")
    return(list())
  })
}

#' Create table options for DT
#' @param data Data frame being displayed
#' @param column_defs List of column definitions
#' @return List of DT options
create_table_options <- function(data, column_defs) {
  list(
    scrollX = TRUE,
    pageLength = TABLE_CONFIG$default_page_length,
    lengthMenu = c(
      TABLE_CONFIG$min_page_length, 
      TABLE_CONFIG$default_page_length, 
      25, 50, 
      TABLE_CONFIG$max_page_length
    ),
    searching = TRUE,
    ordering = TRUE,
    order = if ("id" %in% names(data)) {
      list(list(which(names(data) == "id") - 1, "asc"))
    } else {
      list()
    },
    columnDefs = column_defs,
    dom = "PlBfrtip",
    buttons = list(
      list(extend = "colvis", text = "Show/Hide Columns"),
      list(extend = "csv", text = "Export CSV"),
      list(extend = "excel", text = "Export Excel")
    ),
    stateSave = TRUE,
    searchHighlight = TRUE,
    orderCellsTop = TRUE,
    rowCallback = create_row_callback(data)
  )
}

#' Create row callback for conditional formatting
#' @param data Data frame being displayed  
#' @return DT JavaScript callback or NULL
create_row_callback <- function(data) {
  # Placeholder for future conditional formatting
  # Could implement row coloring based on date ranges, quality flags, etc.
  return(NULL)
}

#' Create interactive DT data table
#' @param data Data frame to display
#' @param table_id Character, HTML id for the table
#' @return DT datatable object
create_interactive_table <- function(data, table_id = "data_table") {
  tryCatch({
    log_app_event("table", "INFO", "Creating interactive data table", 
                 paste("rows:", nrow(data)))
    
    # Handle empty or error data
    if (is.null(data) || nrow(data) == 0) {
      return(create_empty_datatable())
    }
    
    # Check if this is an error/placeholder table
    if (identical(names(data), c("Status", "Message"))) {
      return(create_placeholder_datatable(data))
    }
    
    # Get display configuration
    display_names <- create_display_names(data)
    column_defs <- create_column_definitions(data)
    table_options <- create_table_options(data, column_defs)
    
    # Create the datatable
    dt_object <- DT::datatable(
      data,
      colnames = display_names,
      filter = "top",
      selection = "multiple",
      rownames = FALSE,
      class = "cell-border stripe hover compact",
      extensions = c("Buttons", "ColReorder", "Responsive"),
      options = table_options,
      elementId = table_id,
      escape = TRUE 
    )
    
    # Apply date formatting if date column exists
    if ("date" %in% names(data) && inherits(data$date, "Date")) {
      dt_object <- DT::formatDate(dt_object, "date", 
                                  method = "toLocaleDateString")
    }
    
    # Apply PubMed link formatting if column exists
    if ("pubmed_id" %in% names(data)) {
      dt_object <- format_pubmed_links(dt_object, data)
    }
    
    log_app_event("table", "INFO", "Interactive table created successfully")
    return(dt_object)
    
  }, error = function(e) {
    handle_table_error(e, "creating interactive table")
    return(create_empty_datatable())
  })
}

#' Format PubMed ID column as clickable links
#' @param dt_object DT datatable object
#' @param data Original data frame
#' @return Modified DT object with formatted links
format_pubmed_links <- function(dt_object, data) {
  if (!"pubmed_id" %in% names(data)) {
    return(dt_object)
  }
  
  tryCatch({
    pubmed_col_idx <- which(names(data) == "pubmed_id")
    
    # Create JavaScript function to format PubMed links
    dt_object %>%
      DT::formatStyle(
        columns = pubmed_col_idx,
        target = "cell",
        fontWeight = "bold",
        color = "#0066cc"
      )
    
  }, error = function(e) {
    handle_table_error(e, "formatting PubMed links")
    return(dt_object)
  })
}

#' Create empty datatable for no data state
#' @return DT datatable object
create_empty_datatable <- function() {
  DT::datatable(
    data.frame(Status = "No data available", stringsAsFactors = FALSE),
    options = list(
      paging = FALSE,
      searching = FALSE,
      info = FALSE,
      ordering = FALSE
    ),
    rownames = FALSE
  )
}

#' Create placeholder datatable for loading/error states
#' @param placeholder_data Data frame with status information
#' @return DT datatable object
create_placeholder_datatable <- function(placeholder_data) {
  DT::datatable(
    placeholder_data,
    filter = "none",
    options = list(
      paging = FALSE,
      searching = FALSE, 
      info = FALSE,
      ordering = FALSE,
      scrollX = TRUE
    ),
    rownames = FALSE,
    class = "cell-border stripe hover"
  )
}

log_app_event("table", "INFO", "Table rendering utilities loaded")