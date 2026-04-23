# DEBUG UI COMPONENTS
# Purpose: User interface elements for debug panel
# Contains:
# - Main debug UI layout
# - Control panels
# - Display tabs
# - Quick stats widgets

#' Create debug UI interface
#' @param id Character, namespace ID
#' @return Shiny tagList with UI elements
debug_ui <- function(id) {
  ns <- NS(id)
  
  tryCatch({
    tagList(
      # Access control wrapper
      conditionalPanel(
        condition = sprintf("output['%s']", ns("debug_enabled")),
        
        # Debug header
        create_debug_header(),
        
        # Main debug layout
        fluidRow(
          # Left sidebar - controls
          column(
            width = 3,
            create_debug_controls(ns),
            create_quick_stats(ns)
          ),
          
          # Right panel - tabs
          column(
            width = 9,
            create_debug_tabs(ns)
          )
        )
      ),
      
      # Access denied message
      create_access_denied_panel(ns)
    )
    
  }, error = function(e) {
    error_info <- handle_debug_error(e, "UI creation")
    create_error_panel(error_info)
  })
}

#' Create debug header
#' @return Shiny div with header
create_debug_header <- function() {
  div(
    class = "debug-header",
    style = "margin-bottom: 20px; padding: 15px; background: #f8f9fa; 
             border-radius: 4px; border-left: 4px solid #007bff;",
    h4(
      icon("bug"), 
      "Debug & Diagnostics Panel",
      style = "margin: 0; color: #007bff;"
    ),
    p("System monitoring, data validation, and development utilities", 
      style = "margin: 5px 0 0 0; color: #6c757d;")
  )
}

#' Create debug controls panel
#' @param ns Namespace function
#' @return Shiny box with controls
create_debug_controls <- function(ns) {
  box(
    width = NULL,
    title = "Debug Controls",
    status = "primary",
    solidHeader = TRUE,
    
    # Logging controls
    h5(icon("file-alt"), "Logging"),
    selectInput(
      ns("debug_level"),
      "Log Level:",
      choices = setNames(LOG_LEVELS, LOG_LEVELS),
      selected = DEFAULT_LOG_LEVEL
    ),
    checkboxInput(ns("debug_verbose"), "Verbose logging", FALSE),
    checkboxInput(ns("debug_trace_reactive"), "Trace reactives", FALSE),
    
    hr(),
    
    # System actions
    h5(icon("cog"), "System Actions"),
    actionButton(
      ns("debug_reload_data"), 
      "Reload Data",
      class = "btn-warning btn-block",
      icon = icon("sync-alt")
    ),
    actionButton(
      ns("debug_clear_cache"),
      "Clear Cache", 
      class = "btn-info btn-block",
      icon = icon("trash")
    ),
    actionButton(
      ns("debug_memory_check"),
      "Memory Check",
      class = "btn-success btn-block", 
      icon = icon("memory")
    ),
    actionButton(
      ns("debug_run_gc"),
      "Force Garbage Collection",
      class = "btn-secondary btn-block",
      icon = icon("broom")
    ),
    
    hr(),
    
    # Testing actions
    h5(icon("vial"), "Testing"),
    actionButton(
      ns("debug_test_coords"),
      "Test Coordinates",
      class = "btn-primary btn-block",
      icon = icon("map-marker-alt")
    ),
    actionButton(
      ns("debug_validate_data"),
      "Validate Data Quality", 
      class = "btn-primary btn-block",
      icon = icon("check-circle")
    )
  )
}

#' Create quick stats panel
#' @param ns Namespace function
#' @return Shiny box with quick stats
create_quick_stats <- function(ns) {
  box(
    width = NULL,
    title = "Quick Stats",
    status = "info",
    solidHeader = TRUE,
    
    div(
      class = "debug-quick-stats",
      p(strong("Memory: "), textOutput(ns("quick_memory"), inline = TRUE)),
      p(strong("Records: "), textOutput(ns("quick_records"), inline = TRUE)),
      p(strong("Session: "), textOutput(ns("quick_session"), inline = TRUE)),
      p(strong("Status: "), 
        span(
          textOutput(ns("quick_status"), inline = TRUE),
          id = ns("status_indicator")
        )
      )
    )
  )
}

#' Create debug tabs container
#' @param ns Namespace function
#' @return Shiny tabBox with debug views
create_debug_tabs <- function(ns) {
  tabBox(
    width = NULL,
    
    # System Information Tab
    tabPanel(
      title = tagList(icon("info-circle"), "System Info"),
      fluidRow(
        column(6,
          h4("R Environment"),
          verbatimTextOutput(ns("debug_r_info"))
        ),
        column(6,
          h4("Package Versions"),
          verbatimTextOutput(ns("debug_package_info"))
        )
      ),
      fluidRow(
        column(12,
          h4("Session Information"),
          verbatimTextOutput(ns("debug_session_info"))
        )
      )
    ),
    
    # Performance Tab  
    tabPanel(
      title = tagList(icon("tachometer-alt"), "Performance"),
      fluidRow(
        column(6,
          h4("Timing Metrics"),
          verbatimTextOutput(ns("debug_performance_timing"))
        ),
        column(6,
          h4("Memory Usage"),
          verbatimTextOutput(ns("debug_memory_usage"))
        )
      ),
      fluidRow(
        column(12,
          h4("Performance Assessment"),
          verbatimTextOutput(ns("debug_performance_assessment"))
        )
      )
    ),
    
    # Data Quality Tab
    tabPanel(
      title = tagList(icon("database"), "Data Quality"),
      fluidRow(
        column(6,
          h4("Data Overview"),
          verbatimTextOutput(ns("debug_data_overview"))
        ),
        column(6,
          h4("Quality Metrics"),
          verbatimTextOutput(ns("debug_data_quality"))
        )
      ),
      fluidRow(
        column(12,
          h4("Data Validation Results"),
          verbatimTextOutput(ns("debug_validation_results"))
        )
      )
    ),
    
    # Coordinate Testing Tab
    tabPanel(
      title = tagList(icon("map"), "Coordinates"),
      fluidRow(
        column(12,
          h4("Geographic Coordinate Testing"),
          p("Testing coordinate matching functionality with known locations"),
          verbatimTextOutput(ns("debug_coord_test"))
        )
      )
    ),
    
    # Log Viewer Tab
    tabPanel(
      title = tagList(icon("list"), "Logs"),
      fluidRow(
        column(12,
          h4("Recent Log Entries"),
          div(
            style = "max-height: 400px; overflow-y: auto; background: #f8f9fa; 
                     padding: 10px; border-radius: 4px;",
            verbatimTextOutput(ns("debug_log_viewer"))
          )
        )
      )
    )
  )
}

#' Create access denied panel
#' @param ns Namespace function
#' @return Shiny conditionalPanel
create_access_denied_panel <- function(ns) {
  conditionalPanel(
    condition = sprintf("!output['%s']", ns("debug_enabled")),
    div(
      class = "alert alert-warning",
      style = "margin: 20px;",
      h4(icon("lock"), "Debug Panel Access Restricted"),
      p("The debug panel is not available. This could be due to:"),
      tags$ul(
        tags$li("Debug mode is disabled in the configuration"),
        tags$li("You are not authenticated"), 
        tags$li("Your account lacks debug permissions")
      ),
      p("Contact your system administrator for access.")
    )
  )
}

#' Create error panel
#' @param error_info List with error details
#' @return Shiny div with error message
create_error_panel <- function(error_info) {
  div(
    class = "alert alert-danger",
    style = "margin: 20px;",
    h4("Debug UI Error"),
    p("Unable to load debug interface."),
    p(strong("Technical details:"), error_info$technical_details)
  )
}

log_app_event("debug", "INFO", "Debug UI components loaded")