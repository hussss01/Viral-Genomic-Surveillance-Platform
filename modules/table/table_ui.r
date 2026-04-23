# TABLE UI COMPONENTS
# Purpose: User interface elements for table module
# Contains:
# - UI helper functions
# - Control panels

# Note: Main table UI is typically in ui_module.r
# This file contains helper functions for dynamic UI elements

#' Create table control panel
#' @return tagList with table controls
create_table_controls <- function() {
  tagList(
    h5("Table Options"),
    
    checkboxInput(
      "table_show_columns",
      "Show all columns",
      value = TRUE
    ),
    
    checkboxInput(
      "table_enable_filters",
      "Enable column filters",
      value = TRUE
    )
  )
}

#' Create selection summary display
#' @return UI element for selection summary
create_selection_display <- function() {
  div(
    class = "selection-summary",
    h5("Selection Summary"),
    verbatimTextOutput("selection_summary")
  )
}

log_app_event("table", "INFO", "Table UI components loaded")