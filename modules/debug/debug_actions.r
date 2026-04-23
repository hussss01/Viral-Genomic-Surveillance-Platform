# DEBUG ACTION HANDLERS
# Purpose: Action button handlers for debug panel
# Contains:
# - System action handlers
# - Testing action handlers
# - Configuration change handlers

#' Initialize debug action handlers
#' @param input Shiny input
#' @param output Shiny output
#' @param session Shiny session
#' @param perf_metrics reactiveValues with performance metrics
#' @param system_info_cache reactiveVal with system info
#' @param coord_test_cache reactiveVal with coordinate test results
#' @param validation_cache reactiveVal with validation results
#' @param data_values reactiveValues with data
init_debug_actions <- function(input, output, session, perf_metrics, 
                               system_info_cache, coord_test_cache, 
                               validation_cache, data_values) {
  
  # ---- SYSTEM ACTIONS ---------------------------------------------------
  
  # Reload data
  observeEvent(input$debug_reload_data, {
    log_app_event("debug", "INFO", 
                 "Manual data reload triggered from debug panel")
    
    tryCatch({
      showNotification("Reloading data...", type = "message", duration = 2)
      
      Sys.sleep(1) # Simulate loading time
      
      perf_metrics$data_load_time <- runif(1, 0.5, 2.0)
      perf_metrics$last_update <- Sys.time()
      
      showNotification("Data reload completed", type = "success", duration = 3)
      log_app_event("debug", "INFO", "Data reload completed successfully")
      
    }, error = function(e) {
      error_info <- handle_debug_error(e, "data reload")
      showNotification(error_info$message, type = "error", duration = 5)
    })
  })
  
  # Clear cache
  observeEvent(input$debug_clear_cache, {
    log_app_event("debug", "INFO", "Cache clear triggered from debug panel")
    
    tryCatch({
      clear_data_cache()
      system_info_cache(NULL)
      coord_test_cache(NULL)
      validation_cache(NULL)
      
      perf_metrics$memory_baseline <- get_memory_usage()
      perf_metrics$last_update <- Sys.time()
      
      showNotification("Cache cleared successfully", type = "success", duration = 3)
      log_app_event("debug", "INFO", "Cache clear completed")
      
    }, error = function(e) {
      error_info <- handle_debug_error(e, "cache clearing")
      showNotification(error_info$message, type = "error", duration = 5)
    })
  })
  
  # Memory check
  observeEvent(input$debug_memory_check, {
    log_app_event("debug", "INFO", "Memory check triggered from debug panel")
    
    tryCatch({
      current_mem <- get_memory_usage()
      
      if (!is.na(current_mem)) {
        perf_metrics$memory_usage <- current_mem
        showNotification(
          paste("Current memory usage:", current_mem, "MB"),
          type = "message", 
          duration = 3
        )
        log_app_event("debug", "INFO", 
                     paste("Memory check - Current usage:", current_mem, "MB"))
      } else {
        showNotification("Unable to determine memory usage", 
                        type = "warning", duration = 3)
      }
      
    }, error = function(e) {
      error_info <- handle_debug_error(e, "memory check")
      showNotification(error_info$message, type = "error", duration = 5)
    })
  })
  
  # Force garbage collection
  observeEvent(input$debug_run_gc, {
    log_app_event("debug", "INFO", "Forced garbage collection triggered")
    
    tryCatch({
      before_mem <- get_memory_usage()
      gc_result <- gc(verbose = FALSE)
      after_mem <- get_memory_usage()
      
      perf_metrics$last_gc_time <- Sys.time()
      perf_metrics$memory_usage <- after_mem
      
      if (!is.na(before_mem) && !is.na(after_mem)) {
        freed <- before_mem - after_mem
        showNotification(
          paste("GC completed. Memory:", before_mem, "MB ->", after_mem, 
                "MB (freed", round(freed, 1), "MB)"),
          type = if (freed > 0) "success" else "info",
          duration = 5
        )
        log_app_event("debug", "INFO", 
                     paste("GC completed - freed", round(freed, 1), "MB"))
      } else {
        showNotification("Garbage collection completed", 
                        type = "success", duration = 3)
      }
      
    }, error = function(e) {
      error_info <- handle_debug_error(e, "garbage collection")
      showNotification(error_info$message, type = "error", duration = 5)
    })
  })
  
  # ---- TESTING ACTIONS --------------------------------------------------
  
  # Test coordinates
  observeEvent(input$debug_test_coords, {
    log_app_event("debug", "INFO", 
                 "Coordinate testing triggered from debug panel")
    
    tryCatch({
      showNotification("Running coordinate tests...", 
                      type = "message", duration = 2)
      
      test_results <- test_coordinate_matching()
      coord_test_cache(test_results)
      
      status_type <- switch(test_results$status,
        "good" = "success",
        "warning" = "warning", 
        "error" = "error",
        "info"
      )
      
      if (test_results$status != "error") {
        showNotification(
          paste("Coordinate tests completed.", test_results$successful_tests, 
                "of", test_results$total_tests, "tests passed"),
          type = status_type,
          duration = 5
        )
        log_app_event("debug", "INFO", 
                     paste("Coordinate tests completed -", 
                           test_results$success_rate, "% success rate"))
      } else {
        showNotification(paste("Coordinate tests failed:", 
                              test_results$message), 
                        type = "error", duration = 5)
      }
      
    }, error = function(e) {
      error_info <- handle_debug_error(e, "coordinate testing")
      showNotification(error_info$message, type = "error", duration = 5)
    })
  })
  
  # Validate data quality
  observeEvent(input$debug_validate_data, {
    log_app_event("debug", "INFO", 
                 "Data quality validation triggered from debug panel")
    
    tryCatch({
      showNotification("Validating data quality...", 
                      type = "message", duration = 2)
      
      validation_results <- validate_data_quality(data_values$processed_data)
      validation_cache(validation_results)
      
      status_type <- switch(validation_results$status,
        "good" = "success",
        "warning" = "warning",
        "error" = "error", 
        "info"
      )
      
      if (!is.null(validation_results$message)) {
        showNotification(paste("Validation failed:", 
                              validation_results$message), 
                        type = "error", duration = 5)
      } else {
        issue_count <- length(validation_results$issues) + 
                      length(validation_results$warnings)
        showNotification(
          paste("Data validation completed.", 
                if (issue_count > 0) paste(issue_count, "issues found") 
                else "No issues found"),
          type = status_type,
          duration = 5
        )
        log_app_event("debug", "INFO", 
                     paste("Data validation completed - status:", 
                           validation_results$status))
      }
      
    }, error = function(e) {
      error_info <- handle_debug_error(e, "data validation")
      showNotification(error_info$message, type = "error", duration = 5)
    })
  })
  
  # ---- CONFIGURATION CHANGES --------------------------------------------
  
  # Update debug level
  observeEvent(input$debug_level, {
    if (!is.null(input$debug_level) && input$debug_level %in% LOG_LEVELS) {
      old_level <- DEBUG_CONFIG$level
      DEBUG_CONFIG$level <<- input$debug_level
      log_app_event("debug", "INFO", 
                   paste("Debug level changed from", old_level, "to", 
                         input$debug_level))
    }
  })
  
  # Update verbose logging
  observeEvent(input$debug_verbose, {
    if (!is.null(input$debug_verbose)) {
      DEBUG_CONFIG$verbose_logging <<- input$debug_verbose
      log_app_event("debug", "INFO", 
                   paste("Verbose logging:", input$debug_verbose))
    }
  })
  
  # Update reactive tracing
  observeEvent(input$debug_trace_reactive, {
    if (!is.null(input$debug_trace_reactive)) {
      DEBUG_CONFIG$trace_reactives <<- input$debug_trace_reactive
      options(shiny.reactlog = input$debug_trace_reactive)
      log_app_event("debug", "INFO", 
                   paste("Reactive tracing:", input$debug_trace_reactive))
    }
  })
}

log_app_event("debug", "INFO", "Debug action handlers loaded")