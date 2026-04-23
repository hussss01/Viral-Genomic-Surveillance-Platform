# MAIN APPLICATION FILE: app.R
# Outbreak Sequence Data Shiny Application
# Version 2.0 - Smart Module Loader (Supports Both Architectures)
# Automatically detects and loads either monolithic or refactored modules

## ---- APPLICATION METADATA ---------------------------------------------------
APP_INFO <- list(
  name = "Outbreak Sequence Database",
  version = "2.0.0",
  description = "Interactive visualization tool for FMDV outbreak sequence data",
  author = "Outbreak Research Team",
  startup_time = Sys.time()
)

# Debug and development environment flags
if (identical(Sys.getenv("FMD_DEBUG"), "1")) {
  options(error = recover)
  options(shiny.fullstacktrace = TRUE)
}
if (identical(Sys.getenv("FMD_REACTLOG"), "1") &&
    requireNamespace("reactlog", quietly = TRUE)) {
  reactlog::reactlog_enable()
}

## ---- DEPENDENCIES ------------------------------------------------------------
# Core Shiny framework
library(shiny)
library(shinydashboard)
library(shinyjs)

# Data visualization and processing
library(DT)           # Used by: table module
library(leaflet)      # Used by: map module
library(plotly)       # Used by: temporal module
library(ggplot2)      # Used by: temporal module

# Data manipulation
library(dplyr)        # Used by: data, temporal modules
library(readr)        # Used by: data module

# Geographic processing
library(countrycode)  # Used by: data module for country matching
library(RColorBrewer) # Used by: map module for color palettes
library(rnaturalearth)# Used by: data module for coordinates
library(sf)           # Used by: data module for spatial processing

## ---- CONFIGURATION -----------------------------------------------------------
# Set env vars before sourcing config.r — DEBUG_CONFIG reads DEBUG_MODE at parse time
Sys.setenv(APP_ENV    = Sys.getenv("APP_ENV",    "dev"))
Sys.setenv(DEBUG_MODE = Sys.getenv("DEBUG_MODE", "TRUE"))

# Load application configuration and feature flags
source("modules/config.r", local = FALSE)

# Application environment configuration
options(shiny.port = as.integer(Sys.getenv("SHINY_PORT", "3838")))
options(shiny.host = Sys.getenv("SHINY_HOST", "0.0.0.0"))
options(shiny.launch.browser = FALSE)
options(browser = function(...) NULL)

# Logging configuration
LOG_DIR  <- "logs"
LOG_FILE <- file.path(LOG_DIR, "app.log")
if (!dir.exists(LOG_DIR)) dir.create(LOG_DIR, recursive = TRUE, showWarnings = FALSE)
options(app_log_file = LOG_FILE)

options(shiny.fullstacktrace = TRUE)

## ---- STANDARD LOGGING SETUP -------------------------------------------------
##' Standard logging interface for all modules
#' @param module Character, module name (e.g., "auth", "data")
#' @param level Character, log level ("INFO", "WARN", "ERROR", "DEBUG")
#' @param message Character, log message
#' @param context Character, additional context information
log_app_event <- function(module, level, message, context = "") {
  timestamp <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  formatted_msg <- paste0("[", timestamp, "] [", level, "] [", toupper(module), "] ", message)
  if (context != "") formatted_msg <- paste0(formatted_msg, " (", context, ")")

  # Console / DEBUG panel output
  if (DEBUG_CONFIG$enabled && exists("debug_log")) {
    debug_log(message, level, toupper(module))
  } else {
    cat(formatted_msg, "\n")
  }

  # Persistent file logging with proper connection handling
  lf <- getOption("app_log_file", default = NULL)
  if (!is.null(lf)) {
    tryCatch({
      # Open, write, and close in one operation
      write(formatted_msg, file = lf, append = TRUE)
    }, error = function(e) {
      # Silently fail if logging fails
    })
  }
}


log_app_event("app", "INFO", "Core logging utilities initialized")

## ---- STANDARD ERROR HANDLING ------------------------------------------------
#' Consistent error handling for all modules
#' @param error Error object from tryCatch
#' @param module Character, module name where error occurred
#' @param operation Character, what operation was being performed
#' @param show_notification Logical, whether to show user notification
handle_app_error <- function(error, module, operation = "", show_notification = TRUE) {
  error_msg <- if (operation != "") {
    paste0("Error in ", operation, ": ", error$message)
  } else {
    paste0("Error: ", error$message)
  }
  
  log_app_event(module, "ERROR", error_msg)
  
  if (show_notification) {
    showNotification(
      paste("Error in", module, "module:", error$message),
      type = "error",
      duration = 8
    )
  }
}

## ---- MAKE FUNCTIONS GLOBALLY AVAILABLE --------------------------------------
# Make functions explicitly available globally for modules
assign("log_app_event", log_app_event, envir = .GlobalEnv)
assign("handle_app_error", handle_app_error, envir = .GlobalEnv)

log_app_event("app", "INFO", "Core error handling initialized")

## ---- STANDARD INPUT VALIDATION ----------------------------------------------
#' Validate authentication state for module access
#' @param auth_values Reactive values containing auth state
#' @return Logical, TRUE if user is authenticated
validate_auth_state <- function(auth_values) {
  isTRUE(auth_values$authenticated)
}

#' Validate data availability for module processing
#' @param data_values Reactive values containing data state
#' @return Logical, TRUE if data is loaded and available
validate_data_availability <- function(data_values) {
  isTRUE(data_values$data_loaded) && !is.null(data_values$processed_data)
}

#' Comprehensive input validation for modules
#' @param auth_values Reactive values containing auth state
#' @param data_values Reactive values containing data state
#' @return Named list with validation results
validate_module_inputs <- function(auth_values, data_values) {
  list(
    auth_valid = validate_auth_state(auth_values),
    data_valid = validate_data_availability(data_values),
    both_valid = validate_auth_state(auth_values) && validate_data_availability(data_values)
  )
}

## ---- ARCHITECTURE DETECTION -------------------------------------------------
#' Detect which module architecture is present
#' @return List with architecture info
detect_module_architecture <- function() {
  # Check for refactored structure
  has_refactored <- all(c(
    dir.exists("modules/auth"),
    dir.exists("modules/data"),
    dir.exists("modules/ui"),
    dir.exists("modules/table"),
    dir.exists("modules/map"),
    dir.exists("modules/temporal")
  ))
  
  # Check for old monolithic structure  
  has_monolithic <- all(c(
    file.exists("modules/auth_module.r"),
    file.exists("modules/data_module.r"),
    file.exists("modules/ui_module.r")
  ))
  
  architecture <- if (has_refactored) {
    "refactored"
  } else if (has_monolithic) {
    "monolithic"
  } else {
    "unknown"
  }
  
  list(
    type = architecture,
    has_refactored = has_refactored,
    has_monolithic = has_monolithic
  )
}

## ---- MODULE LOADING ---------------------------------------------------------
#' Load modules based on detected architecture
load_application_modules <- function() {
  arch <- detect_module_architecture()
  
  log_app_event("app", "INFO", paste("Detected architecture:", arch$type))
  
  if (arch$type == "refactored") {
    load_refactored_modules()
  } else if (arch$type == "monolithic") {
    load_monolithic_modules()
  } else {
    stop("Could not detect valid module architecture. Check modules directory.")
  }
}

#' Load refactored modular architecture (58 files)
load_refactored_modules <- function() {
  log_app_event("app", "INFO", "Loading refactored modular architecture (58 files)")
  
  tryCatch({
    ## ---- AUTHENTICATION MODULE (7 files) ----------------------------------
    log_app_event("app", "DEBUG", "Loading auth module")
    source("modules/auth/auth_constants.r", local = FALSE)
    source("modules/auth/auth_state.r", local = FALSE)
    source("modules/auth/auth_validation.r", local = FALSE)
    source("modules/auth/auth_permissions.r", local = FALSE)
    source("modules/auth/auth_session.r", local = FALSE)
    source("modules/auth/auth_ui.r", local = FALSE)
    source("modules/auth/auth_server.r", local = FALSE)
    log_app_event("app", "INFO", "Auth module loaded (7 files)")
    
    ## ---- DATA MODULE (8 files) --------------------------------------------
    log_app_event("app", "DEBUG", "Loading data module")
    source("modules/data/data_constants.r", local = FALSE)
    source("modules/data/data_cache.r", local = FALSE)
    source("modules/data/data_loading.r", local = FALSE)
    source("modules/data/data_processing.r", local = FALSE)
    source("modules/data/data_geographic.r", local = FALSE)
    source("modules/data/data_validation.r", local = FALSE)
    source("modules/data/data_summary.r", local = FALSE)
    source("modules/data/data_server.r", local = FALSE)
    log_app_event("app", "INFO", "Data module loaded (8 files)")
    
    ## ---- UI MODULE (5 files) ----------------------------------------------
    log_app_event("app", "DEBUG", "Loading UI module")
    source("modules/ui/ui_constants.r", local = FALSE)
    source("modules/ui/ui_components.r", local = FALSE)
    source("modules/ui/ui_filters.r", local = FALSE)
    source("modules/ui/ui_layout.r", local = FALSE)
    source("modules/ui/ui_server.r", local = FALSE)
    log_app_event("app", "INFO", "UI module loaded (5 files)")
    
    ## ---- TABLE MODULE (7 files) -------------------------------------------
    log_app_event("app", "DEBUG", "Loading table module")
    source("modules/table/table_constants.r", local = FALSE)
    source("modules/table/table_formatting.r", local = FALSE)
    source("modules/table/table_rendering.r", local = FALSE)
    source("modules/table/table_selection.r", local = FALSE)
    source("modules/table/table_summary.r", local = FALSE)
    source("modules/table/table_ui.r", local = FALSE)
    source("modules/table/table_server.r", local = FALSE)
    log_app_event("app", "INFO", "Table module loaded (7 files)")
    
    ## ---- MAP MODULE (7 files) ---------------------------------------------
    log_app_event("app", "DEBUG", "Loading map module")
    source("modules/map/map_constants.r", local = FALSE)
    source("modules/map/map_colors.r", local = FALSE)
    source("modules/map/map_data.r", local = FALSE)
    source("modules/map/map_clustering.r", local = FALSE)
    source("modules/map/map_rendering.r", local = FALSE)
    source("modules/map/map_ui.r", local = FALSE)
    source("modules/map/map_server.r", local = FALSE)
    log_app_event("app", "INFO", "Map module loaded (7 files)")
    
    ## ---- TEMPORAL MODULE (6 files) ----------------------------------------
    log_app_event("app", "DEBUG", "Loading temporal module")
    source("modules/temporal/temporal_constants.r", local = FALSE)
    source("modules/temporal/temporal_data.r", local = FALSE)
    source("modules/temporal/temporal_statistics.r", local = FALSE)
    source("modules/temporal/temporal_plots.r", local = FALSE)
    source("modules/temporal/temporal_ui.r", local = FALSE)
    source("modules/temporal/temporal_server.r", local = FALSE)
    log_app_event("app", "INFO", "Temporal module loaded (6 files)")
    
    ## ---- AUGUR MODULE (6 files) -------------------------------------------
    log_app_event("app", "DEBUG", "Loading augur module")
    source("modules/augur/augur_constants.r", local = FALSE)
    source("modules/augur/augur_utils.r", local = FALSE)
    source("modules/augur/augur_pipeline.r", local = FALSE)
    source("modules/augur/augur_auspice_server.r", local = FALSE)
    source("modules/augur/augur_ui.r", local = FALSE)
    source("modules/augur/augur_server.r", local = FALSE)
    log_app_event("app", "INFO", "Augur module loaded (6 files)")
    
    ## ---- AUSPICE MODULE (6 files) -----------------------------------------
    log_app_event("app", "DEBUG", "Loading auspice module")
    source("modules/auspice/auspice_constants.r", local = FALSE)
    source("modules/auspice/auspice_data.r", local = FALSE)
    source("modules/auspice/auspice_tree.r", local = FALSE)
    source("modules/auspice/auspice_iframe.r", local = FALSE)
    source("modules/auspice/auspice_ui.r", local = FALSE)
    source("modules/auspice/auspice_server.r", local = FALSE)
    log_app_event("app", "INFO", "Auspice module loaded (6 files)")
    
    ## ---- DEBUG MODULE (6 files) -------------------------------------------
    log_app_event("app", "DEBUG", "Loading debug module")
    source("modules/debug/debug_constants.r", local = FALSE)
    source("modules/debug/debug_metrics.r", local = FALSE)
    source("modules/debug/debug_validation.r", local = FALSE)
    source("modules/debug/debug_ui.r", local = FALSE)
    source("modules/debug/debug_server.r", local = FALSE)
    source("modules/debug/debug_actions.r", local = FALSE)
    log_app_event("app", "INFO", "Debug module loaded (6 files)")
    
    log_app_event("app", "INFO", "All refactored modules loaded successfully (58 files)")
    return("refactored")
    
  }, error = function(e) {
    handle_app_error(e, "app", "loading refactored modules", show_notification = FALSE)
    stop("Failed to load refactored modules. Error: ", e$message)
  })
}

#' Load monolithic architecture (9 files)
load_monolithic_modules <- function() {
  log_app_event("app", "INFO", "Loading monolithic architecture (9 files)")
  log_app_event("app", "WARN", "Using legacy monolithic modules - consider migrating to refactored architecture")
  
  tryCatch({
    # Core modules (no dependencies)
    source("modules/auth_module.r", local = FALSE)     # Authentication and permissions
    source("modules/data_module.r", local = FALSE)     # Data loading and processing
    
    # Feature modules (depend on auth + data)
    source("modules/table_module.r", local = FALSE)    # Data table display
    source("modules/map_module.r", local = FALSE)      # Geographic visualization
    source("modules/temporal_module.r", local = FALSE) # Temporal analysis
    source("modules/auspice_module.r", local = FALSE) # Phylogenetic integration
    source("modules/augur_module.r", local = FALSE)    # Phylogenetic analysis
    
    # UI and debugging modules
    source("modules/ui_module.r", local = FALSE)       # User interface components
    source("modules/debug_module.r", local = FALSE)    # Development debugging tools
    
    log_app_event("app", "INFO", "All monolithic modules loaded successfully (9 files)")
    return("monolithic")
    
  }, error = function(e) {
    handle_app_error(e, "app", "loading monolithic modules", show_notification = FALSE)
    stop("Failed to load required modules. Check module files and dependencies.")
  })
}

## ---- LOAD MODULES -----------------------------------------------------------
# Load modules based on detected architecture
module_architecture <- load_application_modules()

## ---- DEVELOPMENT CONFIGURATION ----------------------------------------------
# Configure development and debugging options
if (interactive()) {
  # Enhanced debugging for development
  options(shiny.fullstacktrace = TRUE)
  options(shiny.trace = DEBUG_CONFIG$enabled)
  options(warn = if (DEBUG_CONFIG$enabled) 1 else 0)
  
  # Enable reactive logging if available
  if (DEBUG_CONFIG$enabled && requireNamespace("reactlog", quietly = TRUE)) {
    reactlog::reactlog_enable()
    log_app_event("app", "INFO", "Reactive logging enabled")
  }
}

## ---- UI DEFINITION -----------------------------------------------------------
#' Create application user interface
#' Automatically uses correct function based on architecture
ui <- tryCatch({
  log_app_event("app", "INFO", "Initializing user interface")
  
  # Use appropriate UI function based on architecture
  if (module_architecture == "refactored") {
    build_dashboard_ui()  # From: ui_layout.r (refactored)
  } else {
    create_ui()           # From: ui_module.r (monolithic)
  }
  
}, error = function(e) {
  handle_app_error(e, "ui", "creating interface", show_notification = FALSE)
  
  # Fallback minimal UI
  fluidPage(
    h1("Application Error"),
    p("Failed to load user interface. Please check module configuration."),
    p(paste("Architecture:", module_architecture)),
    verbatimTextOutput("error_details")
  )
})

## ---- SERVER DEFINITION ------------------------------------------------------
#' Main server function with consistent module integration
#' @param input Shiny input object
#' @param output Shiny output object  
#' @param session Shiny session object
server <- function(input, output, session) {
  
  ## ---- SERVER STARTUP -------------------------------------------------------
  log_app_event("app", "INFO", "Starting server initialization", 
                paste("Session ID:", session$token))
  log_app_event("app", "INFO", paste("Module architecture:", module_architecture))
  
  if (DEBUG_CONFIG$enabled) {
    log_app_event("app", "DEBUG", paste("R Version:", R.version.string))
    log_app_event("app", "DEBUG", paste("Shiny Version:", packageVersion("shiny")))
  }
  
  ## ---- REACTIVE STATE INITIALIZATION ---------------------------------------
  # Standardized reactive value initialization
  log_app_event("app", "INFO", "Initializing reactive state")
  
  auth_values <- tryCatch({
    init_auth()  # Available in both architectures
  }, error = function(e) {
    handle_app_error(e, "auth", "initializing auth state")
    reactiveValues(authenticated = FALSE, user_role = NULL, username = NULL)
  })
  
  data_values <- tryCatch({
    init_data()  # Available in both architectures
  }, error = function(e) {
    handle_app_error(e, "data", "initializing data state")
    reactiveValues(processed_data = NULL, data_loaded = FALSE)
  })
  
  # Make authentication and debug flags available to UI
  output$authenticated <- reactive({
    isTRUE(auth_values$authenticated)
  })
  outputOptions(output, "authenticated", suspendWhenHidden = FALSE)

  output$debug_enabled <- reactive({
    isTRUE(DEBUG_CONFIG$enabled) &&
      isTRUE(auth_values$authenticated) &&
      tolower(auth_values$user_role %||% "") %in% c("admin", "developer")
  })
  outputOptions(output, "debug_enabled", suspendWhenHidden = FALSE)

  # Server-side helper for debug flag
  debug_is_enabled <- reactive({
    isTRUE(DEBUG_CONFIG$enabled) &&
      isTRUE(auth_values$authenticated) &&
      tolower(auth_values$user_role %||% "") %in% c("admin", "developer")
  })

  ## ---- MODULE SERVER INITIALIZATION ----------------------------------------
  log_app_event("app", "INFO", "Initializing module servers")
  
  # Authentication module
  auth_result <- tryCatch({
    auth_server(input, output, session, auth_values)
    log_app_event("auth", "INFO", "Authentication module initialized")
    "success"
  }, error = function(e) {
    handle_app_error(e, "auth", "initializing server")
    "failed"
  })
  
  # Data processing module
  data_result <- tryCatch({
    processed_data <- data_server(input, output, session, auth_values, data_values)
    log_app_event("data", "INFO", "Data processing module initialized")
    processed_data
  }, error = function(e) {
    handle_app_error(e, "data", "initializing server")
    reactive({ NULL })
  })
  
  # UI module (only for refactored architecture)
  ui_result <- if (module_architecture == "refactored") {
    tryCatch({
      ui_outputs <- ui_server(input, output, session, auth_values, data_values)
      log_app_event("ui", "INFO", "UI module initialized")
      ui_outputs
    }, error = function(e) {
      handle_app_error(e, "ui", "initializing server")
      list(filtered_data = reactive({ NULL }), filter_summary = reactive({ "No filters" }))
    })
  } else {
    NULL
  }
  
  # Table display module
  table_result <- tryCatch({
    table_summary <- table_server(input, output, session, auth_values, data_values)
    log_app_event("table", "INFO", "Table module initialized")
    table_summary
  }, error = function(e) {
    handle_app_error(e, "table", "initializing server")
    reactive({ NULL })
  })
  
  # Geographic mapping module
  map_result <- tryCatch({
    map_summary <- map_server(input, output, session, auth_values, data_values)
    log_app_event("map", "INFO", "Mapping module initialized")
    map_summary
  }, error = function(e) {
    handle_app_error(e, "map", "initializing server")
    reactive({ NULL })
  })
  
  # Temporal analysis module
  temporal_result <- tryCatch({
    temporal_summary <- temporal_server(input, output, session, auth_values, data_values)
    log_app_event("temporal", "INFO", "Temporal analysis module initialized")
    temporal_summary
  }, error = function(e) {
    handle_app_error(e, "temporal", "initializing server")
    reactive({ NULL })
  })
  
  # Phylogenetic analysis module
  auspice_result <- tryCatch({
    auspice_summary <- auspice_server(input, output, session, auth_values, data_values)
    log_app_event("auspice", "INFO", "Phylogenetic module initialized")
    auspice_summary
  }, error = function(e) {
    handle_app_error(e, "auspice", "initializing server")
    reactive({ NULL })
  })
  
  # Augur pipeline module
  augur_result <- tryCatch({
    augur_summary <- augur_server(
      id = "augur",
      auth_values = auth_values,
      data_values = data_values
    )
    log_app_event("augur", "INFO", "Augur module initialized")
    augur_summary
  }, error = function(e) {
    handle_app_error(e, "augur", "initializing server")
    reactive({ NULL })
  })
  
  # Debug module
  debug_result <- if (DEBUG_CONFIG$enabled) {
    tryCatch({
      debug_metrics <- debug_server(input, output, session, auth_values, data_values)
      log_app_event("debug", "INFO", "Debug module initialized")
      debug_metrics
    }, error = function(e) {
      handle_app_error(e, "debug", "initializing server")
      NULL
    })
  } else {
    NULL
  }
  
  ## ---- GLOBAL ERROR MONITORING ---------------------------------------------
  options(shiny.error = function() {
    tryCatch({
      s <- session$userData$auth_snapshot %||% list(
        authenticated = FALSE,
        username = "<unknown>",
        user_role = "<unknown>"
      )
      user_info <- if (isTRUE(s$authenticated)) {
        paste("User:", s$username, "Role:", s$user_role)
      } else {
        "User: unauthenticated"
      }
      
      log_app_event("app", "ERROR", "Uncaught application error", user_info)
      
      showNotification(
        "An unexpected error occurred. Please refresh the page or contact support.",
        type = "error",
        duration = 10
      )
    }, error = function(e) {
      cat("CRITICAL ERROR at", format(Sys.time()), "\n")
    })
  })
  
  ## ---- DATA SUMMARY OUTPUT -------------------------------------------------
  output$data_summary <- renderText({
    tryCatch({
      validation <- validate_module_inputs(auth_values, data_values)
      
      if (!validation$auth_valid) {
        return("Please log in to view data summary.")
      }
      
      if (!validation$data_valid) {
        return("No data available. Please check data loading configuration.")
      }
      
      data <- data_values$processed_data
      summary_df <- generate_data_summary_df(data)
      paste(sprintf("%s: %s", summary_df$Metric, summary_df$Value), collapse = "\n")
      
    }, error = function(e) {
      handle_app_error(e, "app", "generating data summary")
      "Error generating data summary. Please refresh the page."
    })
  })
  
  ## ---- SESSION MANAGEMENT --------------------------------------------------
  session$onSessionEnded(function() {
    s <- session$userData$auth_snapshot %||% list(
      authenticated = FALSE,
      username = "<unknown>",
      user_role = "<unknown>"
    )
    log_app_event(
      "app", "INFO",
      sprintf("Session cleanup (authed=%s, user=%s, role=%s)",
              isTRUE(s$authenticated), s$username, s$user_role)
    )
  })
  
  ## ---- APPLICATION HEALTH CHECK --------------------------------------------
  observe({
    if (DEBUG_CONFIG$enabled) {
      invalidateLater(30000, session)
      
      augur_snapshot <- NULL
      if (!is.null(augur_result)) {
        augur_snapshot <- tryCatch(augur_result(), error = function(e) NULL)
        if (is.list(augur_snapshot) && !is.null(augur_snapshot$last_export_dir)) {
          options(augur_last_export_dir = augur_snapshot$last_export_dir)
        }
      }

      modules_status <- list(
        auth = !is.null(auth_values) && validate_auth_state(auth_values),
        data = !is.null(data_values) && validate_data_availability(data_values),
        ui = if (module_architecture == "refactored") !is.null(ui_result) else TRUE,
        table = !is.null(table_result),
        map = !is.null(map_result),
        temporal = !is.null(temporal_result),
        auspice = !is.null(auspice_result),
        augur = !is.null(augur_snapshot) && isTRUE(augur_snapshot$ok)
      )
      
      failed_modules <- names(modules_status)[!unlist(modules_status)]
      if (length(failed_modules) > 0) {
        log_app_event("app", "WARN", 
                     paste("Failed modules:", paste(failed_modules, collapse = ", ")))
      }
    }
  })
  
  ## ---- SERVER COMPLETION ---------------------------------------------------
  log_app_event("app", "INFO", "Server initialization completed successfully")
  
  # Return module summaries
  list(
    architecture = module_architecture,
    auth = auth_values,
    data = data_values,
    ui_outputs = if (exists("ui_result")) ui_result else NULL,
    table_summary = if (exists("table_result")) table_result else NULL,
    map_summary = if (exists("map_result")) map_result else NULL,
    temporal_summary = if (exists("temporal_result")) temporal_result else NULL,
    auspice_summary = if (exists("auspice_result")) auspice_result else NULL,
    augur_summary = if (exists("augur_result")) augur_result else NULL,
    debug_metrics = debug_result
  )
}

## ---- APPLICATION STARTUP ----------------------------------------------------
log_app_event("app", "INFO", paste("Starting", APP_INFO$name, "version", APP_INFO$version))
log_app_event("app", "INFO", paste("Module architecture:", module_architecture))

# Global cleanup on app stop
onStop(function() {
  log_app_event("app", "INFO", paste("Application stopped after", 
                round(difftime(Sys.time(), APP_INFO$startup_time, units = "mins"), 1), 
                "minutes of operation"))
})

## ---- SHINY APP OBJECT -------------------------------------------------------
# Build Shiny app object
app <- shiny::shinyApp(ui = ui, server = server)

# Start server only when launched via VS Code debugger
if (identical(Sys.getenv("VSCODE_DEBUG_SHINY"), "1")) {
  host <- Sys.getenv("SHINY_HOST", "0.0.0.0")
  port <- as.integer(Sys.getenv("SHINY_PORT", "3838"))
  message(sprintf("[BOOT] Starting Shiny on %s:%d (Architecture: %s)", 
                  host, port, module_architecture))
  options(shiny.autoreload = FALSE)
  shiny::runApp(app, host = host, port = port, launch.browser = FALSE)
}

# Return app object when sourced
app