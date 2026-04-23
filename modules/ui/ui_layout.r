# UI LAYOUT ASSEMBLY
# Purpose: Main UI layout construction and page assembly
# Contains:
# - Dashboard header creation
# - Sidebar construction
# - Body/content layout
# - Tab panel assembly
# - Complete UI builder

## ---- DASHBOARD HEADER -------------------------------------------------------
#' Create dashboard header
#' @param auth_values Reactive values with authentication state (optional)
#' @return Dashboard header UI element
create_dashboard_header <- function(auth_values = NULL) {
  tryCatch({
    # Build header components
    header_items <- list(
      shinydashboard::dropdownMenu(
        type = "notifications",
        icon = icon("info-circle"),
        headerText = "Application Info",
        shinydashboard::notificationItem(
          text = paste("Version", UI_CONFIG$version),
          icon = icon("code-branch")
        ),
        shinydashboard::notificationItem(
          text = "View documentation",
          icon = icon("book"),
          href = "#"
        )
      )
    )
    
    # Add user menu if authenticated (optional)
    if (!is.null(auth_values)) {
      header_items <- c(header_items, list(
        shinydashboard::dropdownMenu(
          type = "messages",
          icon = icon("user"),
          headerText = "User",
          shinydashboard::messageItem(
            from = auth_values$username %||% "User",
            message = "Logged in",
            icon = icon("check")
          )
        )
      ))
    }
    
    # Build header with dynamic items
    do.call(
      shinydashboard::dashboardHeader,
      c(
        list(
          title = UI_CONFIG$app_title,
          titleWidth = UI_CONFIG$sidebar_width
        ),
        header_items
      )
    )
    
  }, error = function(e) {
    handle_ui_error(e, "creating dashboard header")
    NULL
  })
}

## ---- DASHBOARD SIDEBAR ------------------------------------------------------
#' Create dashboard sidebar with menu items
#' @return Dashboard sidebar UI element
create_dashboard_sidebar <- function() {
  tryCatch({
    shinydashboard::dashboardSidebar(
      width = UI_CONFIG$sidebar_width,
      
      # Sidebar menu
      shinydashboard::sidebarMenu(
        id = "sidebar_menu",
        
        # Data Table tab
        shinydashboard::menuItem(
          text = APP_TABS$data_table$label,
          tabName = APP_TABS$data_table$id,
          icon = icon(APP_TABS$data_table$icon)
        ),
        
        # Geographic Map tab
        shinydashboard::menuItem(
          text = APP_TABS$geographic_map$label,
          tabName = APP_TABS$geographic_map$id,
          icon = icon(APP_TABS$geographic_map$icon)
        ),
        
        # Temporal Analysis tab
        shinydashboard::menuItem(
          text = APP_TABS$temporal_analysis$label,
          tabName = APP_TABS$temporal_analysis$id,
          icon = icon(APP_TABS$temporal_analysis$icon)
        ),
        
        # Phylogenetic Analysis tab
        shinydashboard::menuItem(
          text = APP_TABS$phylogenetic$label,
          tabName = APP_TABS$phylogenetic$id,
          icon = icon(APP_TABS$phylogenetic$icon)
        ),
        # Auspice Viewer tab
        shinydashboard::menuItem(
          text = APP_TABS$auspice_viewer$label,
          tabName = APP_TABS$auspice_viewer$id,
          icon = icon(APP_TABS$auspice_viewer$icon)
        ),
        
        hr(),
        
        # Debug panel (admin only)
        shinydashboard::menuItem(
          text = APP_TABS$debug_panel$label,
          tabName = APP_TABS$debug_panel$id,
          icon = icon(APP_TABS$debug_panel$icon)
        )
      ),
      
      # Sidebar footer with filters toggle
      div(
        class = "sidebar-footer",
        style = "position: absolute; bottom: 0; width: 100%; padding: 10px;",
        actionButton(
          "toggle_filters",
          "Toggle Filters",
          icon = icon("filter"),
          class = "btn-default btn-block btn-sm"
        )
      )
    )
  }, error = function(e) {
    handle_ui_error(e, "creating dashboard sidebar")
    NULL
  })
}

## ---- TAB CONTENT BUILDERS ---------------------------------------------------
#' Create data table tab content
#' @return Tab content UI element
create_data_table_tab <- function() {
  shinydashboard::tabItem(
    tabName = "data_table",
    
    h2("Sequence Data Table"),
    p(HELP_TEXT$data_table_info),
    
    fluidRow(
      column(
        width = 12,
        create_card(
          title = "Data Table",
          status = "primary",
          content = div(
            DT::dataTableOutput("data_table"),
            style = "overflow-x: auto;"
          )
        )
      )
    ),
    
    fluidRow(
      column(
        width = 12,
        create_card(
          title = "Summary Statistics",
          status = "info",
          collapsed = TRUE,
          content = DT::dataTableOutput("data_summary_table")
        )
      )
    )
  )
}

#' Create geographic map tab content
#' @return Tab content UI element
create_geographic_map_tab <- function() {
  shinydashboard::tabItem(
    tabName = "geographic_map",
    
    h2("Geographic Distribution"),
    p(HELP_TEXT$map_info),
    
    fluidRow(
      column(
        width = 12,
        create_card(
          title = "Interactive Map",
          status = "success",
          content = leaflet::leafletOutput(
            "outbreak_map", 
            height = 600
          )
        )
      )
    ),
    
    fluidRow(
      column(
        width = 6,
        create_card(
          title = "Geographic Summary",
          status = "info",
          content = verbatimTextOutput("map_summary")
        )
      ),
      column(
        width = 6,
        create_card(
          title = "Map Controls",
          status = "warning",
          content = div(
            selectInput(
              "map_color_by",
              "Color markers by:",
              choices = c("Virus Type" = "virus_type", 
                         "Host" = "host",
                         "Year" = "year"),
              selected = "virus_type"
            ),
            checkboxInput(
              "map_cluster",
              "Enable marker clustering",
              value = TRUE
            )
          )
        )
      )
    )
  )
}

#' Create temporal analysis tab content
#' @return Tab content UI element
create_temporal_analysis_tab <- function() {
  shinydashboard::tabItem(
    tabName = "temporal_analysis",
    
    h2("Temporal Analysis"),
    p(HELP_TEXT$temporal_info),
    
    fluidRow(
      column(
        width = 6,
        create_card(
          title = "Year Distribution",
          status = "primary",
          content = plotly::plotlyOutput("year_plot", height = 400)
        )
      ),
      column(
        width = 6,
        create_card(
          title = "Continent Distribution",
          status = "success",
          content = plotly::plotlyOutput("continent_plot", height = 400)
        )
      )
    ),
    
    fluidRow(
      column(
        width = 12,
        create_card(
          title = "Temporal Trends",
          status = "info",
          content = plotly::plotlyOutput("temporal_trend_plot", height = 400)
        )
      )
    ),
    
    fluidRow(
      column(
        width = 12,
        create_card(
          title = "Temporal Summary",
          status = "warning",
          collapsed = TRUE,
          content = verbatimTextOutput("temporal_summary_simple")
        )
      )
    )
  )
}

#' Create phylogenetic analysis tab content
#' @return Tab content UI element
create_phylogenetic_tab <- function() {
  shinydashboard::tabItem(
    tabName = "phylogenetic",
    
    h2("Phylogenetic Analysis"),
    p(HELP_TEXT$phylo_info),
    
    # Use the full Augur module UI with filters
    fluidRow(
      column(
        width = 12,
        augur_ui("augur")  # ← This is the complete UI with all filters
      )
    )
  )
}

#' Create Auspice viewer tab content
#' @return Tab content UI element
create_auspice_viewer_tab <- function() {
  shinydashboard::tabItem(
    tabName = "auspice_viewer",
    create_auspice_viewer_ui()
  )
}

#' Create debug tab content
#' @return Tab content UI element
create_debug_tab <- function() {
  shinydashboard::tabItem(
    tabName = "debug_panel",
    
    h2("Debug Panel"),
    
    fluidRow(
      column(
        width = 4,
        create_card(
          title = "System Status",
          status = "info",
          content = verbatimTextOutput("debug_system_status")
        )
      ),
      column(
        width = 4,
        create_card(
          title = "Performance Metrics",
          status = "warning",
          content = verbatimTextOutput("debug_performance")
        )
      ),
      column(
        width = 4,
        create_card(
          title = "Data Quality",
          status = "success",
          content = verbatimTextOutput("debug_data_quality")
        )
      )
    ),
    
    fluidRow(
      column(
        width = 12,
        create_card(
          title = "Debug Actions",
          status = "danger",
          content = div(
            actionButton("debug_clear_cache", "Clear Cache", 
                        icon = icon("trash"), class = "btn-warning"),
            actionButton("debug_reload_data", "Reload Data", 
                        icon = icon("sync"), class = "btn-primary"),
            actionButton("debug_test_modules", "Test Modules", 
                        icon = icon("vial"), class = "btn-info")
          )
        )
      )
    )
  )
}

## ---- DASHBOARD BODY ---------------------------------------------------------
#' Create dashboard body with all tab items
#' @return Dashboard body UI element
create_dashboard_body <- function() {
  tryCatch({
    shinydashboard::dashboardBody(
      # Custom CSS
      tags$head(
        tags$style(HTML(generate_custom_css()))
      ),
      
      # Tab items
      shinydashboard::tabItems(
        create_data_table_tab(),
        create_geographic_map_tab(),
        create_temporal_analysis_tab(),
        create_phylogenetic_tab(),
        create_auspice_viewer_tab(),
        create_debug_tab()
      )
    )
  }, error = function(e) {
    handle_ui_error(e, "creating dashboard body")
    NULL
  })
}

## ---- CUSTOM CSS -------------------------------------------------------------
#' Generate custom CSS for the application
#' @return Character, CSS rules
generate_custom_css <- function() {
  paste0("
    /* Custom application styles */
    .sidebar-footer {
      background-color: ", UI_COLORS$background_dark, ";
      border-top: 1px solid ", UI_COLORS$border_dark, ";
    }
    
    .quality-badges .badge {
      margin-right: 5px;
      margin-bottom: 5px;
    }
    
    .filter-panel {
      padding: 15px;
      background-color: ", UI_COLORS$background_light, ";
      border-radius: 4px;
    }
    
    .loading-overlay {
      background-color: rgba(255, 255, 255, 0.9);
    }
    
    .help-panel {
      border-radius: 4px;
    }
    
    /* Responsive adjustments */
    @media (max-width: ", BREAKPOINTS$md, "px) {
      .sidebar-footer {
        position: relative;
      }
    }
    
    /* Table styling */
    .dataTables_wrapper {
      padding: 10px;
    }
    
    /* Map styling */
    .leaflet-container {
      border-radius: 4px;
    }
  ")
}

## ---- COMPLETE UI BUILDER ----------------------------------------------------
#' Build complete dashboard UI
#' @param auth_values Reactive values with authentication state (optional)
#' @return Complete UI object
build_dashboard_ui <- function(auth_values = NULL) {
  tryCatch({
    log_app_event("ui", "INFO", "Building dashboard UI")
    
    shinydashboard::dashboardPage(
      title = UI_CONFIG$app_title,
      skin = "blue",
      
      header = create_dashboard_header(auth_values),
      sidebar = create_dashboard_sidebar(),
      body = create_dashboard_body()
    )
    
  }, error = function(e) {
    handle_ui_error(e, "building dashboard UI")
    
    # Fallback minimal UI
    fluidPage(
      div(
        class = "alert alert-danger",
        h3("Error Loading Application"),
        p("There was an error building the user interface."),
        p("Please refresh the page or contact support.")
      )
    )
  })
}

log_app_event("ui", "INFO", "UI layout components loaded")