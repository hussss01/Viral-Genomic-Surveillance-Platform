# AUGUR UI COMPONENTS
# Purpose: All Shiny UI components for Augur module
# Contains:
# - augur_ui() main function
# - Filter inputs (country, date, max sequences)
# - Action buttons (Run, Reset)
# - Data table display
# - Status box
# - Pipeline log box

#' Create Augur module UI
#' @param id Module namespace ID
#' @return tagList of UI components
augur_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    # Status box
    shinydashboard::box(
      title = "Augur Pipeline Status", 
      width = 12, 
      status = "info", 
      solidHeader = TRUE,
      textOutput(ns("augur_status"))
    ),
    
    # Selection box
    shinydashboard::box(
      title = "Select Sequences for Analysis", 
      width = 12, 
      status = "primary", 
      solidHeader = TRUE,
      
      fluidRow(
        column(4, 
          selectInput(
            ns("augur_country"), 
            "Filter by Country", 
            choices = "All", 
            multiple = TRUE
          )
        ),
        column(4, 
          dateRangeInput(
            ns("augur_date"), 
            "Date Range"
          )
        ),
        column(4, 
          numericInput(
            ns("augur_max_n"), 
            "Maximum Sequences", 
            value = 100, 
            min = 3, 
            step = 10
          )
        )
      ),
      
      DT::dataTableOutput(ns("augur_selection_table")),
      
      hr(),
      
      fluidRow(
        column(6, 
          checkboxInput(
            ns("augur_autoload"), 
            "Auto-open in Auspice after completion", 
            value = TRUE
          )
        ),
        column(6, 
          align = "right",
          actionButton(
            ns("augur_run"), 
            "Run Pipeline", 
            class = "btn-success",
            icon = icon("play")
          ),
          actionButton(
            ns("augur_reset"), 
            "Reset", 
            class = "btn-warning",
            icon = icon("undo")
          )
        )
      )
    ),
    
    # Pipeline log box
    shinydashboard::box(
      title = "Pipeline Log", 
      width = 12, 
      status = "info", 
      collapsible = TRUE, 
      collapsed = TRUE,
      verbatimTextOutput(ns("augur_log"))
    )
  )
}

log_app_event("augur", "INFO", "Augur UI components loaded")