# DEBUG SERVER LOGIC
# Purpose: Main server function for debug module
# Contains:
# - Server initialization
# - Reactive outputs
# - Action handlers
# - Performance monitoring

#' Debug module server logic
#' @param input Shiny input object
#' @param output Shiny output object
#' @param session Shiny session object
#' @param auth_values Reactive values with auth state
#' @param data_values Reactive values with data state
#' @return reactiveValues with performance metrics
debug_server <- function(input, output, session, auth_values, data_values) {
  
  tryCatch({
    log_app_event("debug", "INFO", "Initializing debug server")
    
    # Initialize state
    perf_metrics <- init_performance_metrics()
    system_info_cache <- reactiveVal(NULL)
    last_system_update <- reactiveVal(Sys.time() - 3600)
    coord_test_cache <- reactiveVal(NULL)
    validation_cache <- reactiveVal(NULL)
    profiling_active <- reactiveVal(FALSE)
    
    # ---- PERFORMANCE MONITORING -------------------------------------------
    observe({
      invalidateLater(REFRESH_INTERVALS$performance)
      
      if (isTRUE(DEBUG_CONFIG$enabled) && 
          isTRUE(auth_values$authenticated) && 
          has_permission(auth_values, "debug_access")) {
        
        isolate({
          perf_metrics$memory_usage <- get_memory_usage()
          perf_metrics$last_update <- Sys.time()
          perf_metrics$update_count <- perf_metrics$update_count + 1
          
          # Update peak memory
          if (!is.na(perf_metrics$memory_usage) && 
              perf_metrics$memory_usage > perf_metrics$memory_peak) {
            perf_metrics$memory_peak <- perf_metrics$memory_usage
          }
          
          # Assess overall performance
          assessment <- assess_performance_status(
            reactiveValuesToList(perf_metrics)
          )
          perf_metrics$overall_status <- assessment$status
          perf_metrics$bottlenecks <- assessment$issues
        })
      }
    })
    
    # ---- SYSTEM INFORMATION -----------------------------------------------
    observe({
      invalidateLater(REFRESH_INTERVALS$system)
      
      current_time <- Sys.time()
      if (difftime(current_time, last_system_update(), units = "secs") > 30) {
        system_info_cache(get_system_info())
        last_system_update(current_time)
      }
    })
    
    # ---- QUICK STATS OUTPUTS ----------------------------------------------
    output$quick_memory <- renderText({
      if (!is.na(perf_metrics$memory_usage)) {
        paste0(perf_metrics$memory_usage, " MB")
      } else {
        "Unknown"
      }
    })
    
    output$quick_records <- renderText({
      if (!is.null(data_values$processed_data)) {
        format(nrow(data_values$processed_data), big.mark = ",")
      } else {
        "0"
      }
    })
    
    output$quick_session <- renderText({
      if (!is.null(auth_values$login_time)) {
        duration <- difftime(Sys.time(), auth_values$login_time, units = "mins")
        paste0(round(as.numeric(duration)), "m")
      } else {
        "N/A"
      }
    })
    
    output$quick_status <- renderText({
      tools::toTitleCase(perf_metrics$overall_status)
    })
    
    # ---- SYSTEM INFO OUTPUTS ----------------------------------------------
    output$debug_r_info <- renderText({
      format_system_info(system_info_cache(), "r_info")
    })
    
    output$debug_package_info <- renderText({
      format_system_info(system_info_cache(), "packages")
    })
    
    output$debug_session_info <- renderText({
      sys_info <- system_info_cache()
      if (is.null(sys_info) || !is.null(sys_info$error)) {
        return("Session information unavailable")
      }
      
      paste(
        "=== SESSION DETAILS ===",
        paste("Session ID:", session$token),
        paste("User:", auth_values$username %||% "Anonymous"),
        paste("Role:", auth_values$user_role %||% "None"),
        paste("Login Time:", auth_values$login_time %||% "Never"),
        "",
        format_system_info(sys_info, "resources"),
        "",
        "=== DEBUG CONFIG ===",
        paste("Debug Enabled:", DEBUG_CONFIG$enabled),
        paste("Debug Level:", DEBUG_CONFIG$level),
        paste("Verbose Logging:", DEBUG_CONFIG$verbose_logging),
        paste("Trace Reactives:", DEBUG_CONFIG$trace_reactives),
        sep = "\n"
      )
    })
    
    # ---- PERFORMANCE OUTPUTS ----------------------------------------------
    output$debug_performance_timing <- renderText({
      format_performance_metrics(reactiveValuesToList(perf_metrics))
    })
    
    output$debug_memory_usage <- renderText({
      format_memory_metrics(reactiveValuesToList(perf_metrics))
    })
    
    output$debug_performance_assessment <- renderText({
      metrics <- reactiveValuesToList(perf_metrics)
      
      paste(
        "=== PERFORMANCE ASSESSMENT ===",
        paste("Overall Status:", tools::toTitleCase(metrics$overall_status)),
        "",
        "=== IDENTIFIED BOTTLENECKS ===",
        if (length(metrics$bottlenecks) > 0) {
          paste(paste("-", metrics$bottlenecks), collapse = "\n")
        } else {
          "No performance issues detected"
        },
        "",
        "=== RECOMMENDATIONS ===",
        get_performance_recommendations(metrics$overall_status),
        sep = "\n"
      )
    })
    
    # ---- DATA QUALITY OUTPUTS ---------------------------------------------
    output$debug_data_overview <- renderText({
      get_data_overview(data_values$processed_data, data_values$load_time)
    })
    
    output$debug_data_quality <- renderText({
      get_data_quality_summary(data_values$processed_data)
    })
    
    output$debug_validation_results <- renderText({
      format_validation_results(validation_cache())
    })
    
    output$debug_coord_test <- renderText({
      format_coord_test_results(coord_test_cache())
    })
    
    # ---- LOG VIEWER -------------------------------------------------------
    output$debug_log_viewer <- renderText({
      paste(
        "=== RECENT LOG ENTRIES ===",
        "Log viewer functionality requires implementing a log storage system.",
        "Current implementation uses direct console output.",
        "",
        "Suggested implementation:",
        "- Store log entries in a reactive list",
        "- Limit to last 500 entries",
        "- Include timestamp, level, module, and message",
        "- Allow filtering by level and module",
        sep = "\n"
      )
    })
    
    # ---- ACTION HANDLERS --------------------------------------------------
    
    # Source action handlers
    source("modules/debug/debug_actions.r", local = TRUE)
    
    # Initialize action handlers
    init_debug_actions(input, output, session, perf_metrics, 
                      system_info_cache, coord_test_cache, 
                      validation_cache, data_values)
    
    log_app_event("debug", "INFO", "Debug server initialization completed")
    
    # Return performance metrics
    perf_metrics
    
  }, error = function(e) {
    error_info <- handle_debug_error(e, "debug server initialization")
    log_app_event("debug", "ERROR", 
                 paste("Debug server initialization failed:", 
                       error_info$technical_details))
    
    showNotification(
      "Debug module initialization failed. Some debugging features may not work.",
      type = "error",
      duration = 10
    )
    
    # Return minimal performance metrics
    init_performance_metrics()
  })
}

log_app_event("debug", "INFO", "Debug server logic loaded")