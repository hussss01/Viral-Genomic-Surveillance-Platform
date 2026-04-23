#' Create Auspice Viewer tab UI
#' @return tagList for the viewer tab
create_auspice_viewer_ui <- function() {
  tagList(
    h2("Auspice Viewer"),
    p("Browse and load previous Augur results"),
    
    fluidRow(
      # Left sidebar - Results browser
      column(4,
        box(
          title = "Import Results", 
          width = NULL, 
          status = "primary", 
          solidHeader = TRUE,
          
          actionButton(
            "refresh_results", 
            "Refresh List", 
            icon = icon("sync"), 
            class = "btn-info btn-sm btn-block"
          ),
          br(),
          
          DT::dataTableOutput("results_table"),
          
          hr(),
          
          actionButton(
            "load_result", 
            "Load Selected", 
            icon = icon("play"), 
            class = "btn-success btn-block"
          ),
          br(),
          textOutput("viewer_status")
        )
      ),
      
      # Right side - Auspice viewer
      column(8,
        box(
          title = "Phylogenetic Tree", 
          width = NULL, 
          status = "primary", 
          solidHeader = TRUE,
          
          uiOutput("auspice_viewer_iframe")
        ),
        
        box(
          title = "Dataset Information",
          width = NULL,
          status = "info",
          solidHeader = TRUE,
          collapsible = TRUE,
          collapsed = TRUE,
          
          verbatimTextOutput("dataset_info")
        )
      )
    )
  )
}

log_app_event("auspice", "INFO", "Auspice UI components loaded")