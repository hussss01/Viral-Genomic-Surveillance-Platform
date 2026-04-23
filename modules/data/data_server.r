# DATA MODULE SERVER
# Purpose: Main server orchestration for data loading and processing
# Contains:
# - Complete data pipeline function
# - Server module function
# - Authentication-triggered loading
# - Cache management
# - Error handling and notifications

## ---- MAIN DATA PIPELINE -----------------------------------------------------
#' Load and process complete dataset with error handling and caching
#' @param force Logical, bypass all caches and reload everything
#' @return List with processing results and metadata
load_and_process_dataset <- function(force = FALSE) {
  log_app_event("data", "INFO", "Starting data pipeline", 
                if (force) "forced reload" else "normal load")
  pipeline_start <- Sys.time()
  
  ## Step 1: Load raw data
  log_app_event("data", "DEBUG", "Pipeline Step 1: Loading raw data")
  raw_data <- load_fmd_data(force = force)
  
  if (is.null(raw_data)) {
    log_app_event("data", "ERROR", "Data pipeline failed: could not load raw data")
    return(list(
      success = FALSE,
      raw = NULL,
      processed = NULL,
      load_time = NA_real_,
      coord_time = NA_real_,
      from_cache = FALSE,
      last_update = Sys.time(),
      error = "Failed to load raw data"
    ))
  }
  
  ## Step 2: Check for cached processed data
  raw_signature <- attr(raw_data, "cache_signature") %||% "no_signature"
  
  if (!force) {
    cached_processed <- get_cached_processed_data(raw_signature)
    if (!is.null(cached_processed)) {
      log_app_event("data", "INFO", "Using cached processed data")
      return(list(
        success = TRUE,
        raw = raw_data,
        processed = cached_processed$data,
        load_time = cached_processed$load_time,
        coord_time = cached_processed$coord_time,
        from_cache = TRUE,
        last_update = cached_processed$last_update
      ))
    }
  }
  
  ## Step 3: Process raw data
  log_app_event("data", "DEBUG", "Pipeline Step 2: Processing raw data")
  processed_data <- process_data(raw_data, force_coords = force)
  
  if (is.null(processed_data)) {
    log_app_event("data", "ERROR", "Data pipeline failed: processing error")
    return(list(
      success = FALSE,
      raw = raw_data,
      processed = NULL,
      load_time = NA_real_,
      coord_time = NA_real_,
      from_cache = FALSE,
      last_update = Sys.time(),
      error = "Data processing failed"
    ))
  }
  
  ## Step 4: Validate processed data
  log_app_event("data", "DEBUG", "Pipeline Step 3: Validating data")
  validation_issues <- validate_data(processed_data)
  
  if (!is.null(validation_issues$critical)) {
    log_app_event("data", "ERROR", 
                  paste("Data validation failed:", validation_issues$critical))
    return(list(
      success = FALSE,
      raw = raw_data,
      processed = processed_data,
      load_time = NA_real_,
      coord_time = NA_real_,
      from_cache = FALSE,
      last_update = Sys.time(),
      error = validation_issues$critical,
      validation_issues = validation_issues
    ))
  }
  
  # Log validation warnings
  if (!is.null(validation_issues$warning)) {
    for (warning_msg in validation_issues$warning) {
      log_app_event("data", "WARN", warning_msg)
    }
  }
  
  ## Step 5: Extract timing information and finalize
  processing_time <- attr(processed_data, "processing_time") %||% NA_real_
  coord_time <- attr(processed_data, "coord_match_time") %||% NA_real_
  pipeline_time <- as.numeric(difftime(Sys.time(), pipeline_start, units = "secs"))
  
  result <- list(
    success = TRUE,
    raw = raw_data,
    processed = processed_data,
    load_time = processing_time,
    coord_time = coord_time,
    pipeline_time = pipeline_time,
    from_cache = FALSE,
    last_update = Sys.time(),
    validation_issues = validation_issues
  )
  
  ## Step 6: Cache processed data
  set_cached_processed_data(
    processed_data, 
    raw_signature, 
    processing_time, 
    coord_time
  )
  
  log_app_event("data", "INFO", 
                paste("Data pipeline completed successfully in", 
                      round(pipeline_time, 2), "seconds"))
  return(result)
}

## ---- SERVER FUNCTION -------------------------------------------------------
#' Data module server function
#' @param input Shiny input object
#' @param output Shiny output object
#' @param session Shiny session object
#' @param auth_values Reactive values with authentication state
#' @param data_values Reactive values with data state
#' @return Reactive expression returning processed data
data_server <- function(input, output, session, auth_values, data_values) {
  log_app_event("data", "INFO", "Data module server initialized")
  
  ## ---- AUTHENTICATION-TRIGGERED DATA LOADING -------------------------------
  # Load data automatically when user authenticates
  observe({
    # Only trigger load when:
    # 1. User becomes authenticated
    # 2. Data not already loaded
    # 3. No load currently in progress
    should_load <- isTRUE(auth_values$authenticated) && 
                   !isTRUE(data_values$data_loaded) && 
                   !isTRUE(data_values$load_in_progress)
    
    if (!should_load) {
      return()
    }
    
    log_app_event("data", "INFO", 
                  paste("Triggering data load for authenticated user:", 
                        auth_values$username %||% "unknown"))
    
    # Set loading flag
    data_values$load_in_progress <- TRUE
    
    # Execute data pipeline
    dataset_result <- load_and_process_dataset()
    
    if (dataset_result$success) {
      ## Success path
      log_app_event("data", "INFO", "Data load successful")
      
      # Update data state
      data_values$raw_data <- dataset_result$raw
      data_values$processed_data <- dataset_result$processed
      data_values$load_time <- dataset_result$load_time %||% NA_real_
      data_values$coord_match_time <- dataset_result$coord_time %||% NA_real_
      data_values$cache_used <- isTRUE(dataset_result$from_cache)
      data_values$data_loaded <- TRUE
      data_values$last_update <- dataset_result$last_update
      data_values$validation_issues <- dataset_result$validation_issues
      
      # Calculate coordinate match rate
      if (!is.null(dataset_result$processed)) {
        total_records <- nrow(dataset_result$processed)
        matched_records <- sum(
          !is.na(dataset_result$processed$lat) & 
          !is.na(dataset_result$processed$lon)
        )
        data_values$coordinate_match_rate <- matched_records / total_records
        
        # Store unmatched locations
        unmatched <- get_unmatched_locations(dataset_result$processed)
        data_values$unmatched_locations <- unmatched
      }
      
      # Show success notification
      cache_msg <- if (dataset_result$from_cache) " (from cache)" else ""
      showNotification(
        paste("Data loaded successfully:", 
              nrow(dataset_result$processed), "records", cache_msg),
        type = "message",
        duration = 3
      )
      
      log_app_event("data", "INFO", 
                    paste("Data load completed successfully for user:", 
                          auth_values$username %||% "unknown"))
      
    } else {
      ## Failure path
      log_app_event("data", "ERROR", 
                    paste("Data load failed:", dataset_result$error %||% "unknown error"))
      
      showNotification(
        paste("Failed to load data:", 
              dataset_result$error %||% "Please check data configuration"),
        type = "error",
        duration = 10
      )
      
      # Set error state
      data_values$data_loaded <- FALSE
      data_values$validation_issues <- dataset_result$validation_issues
    }
    
    # Clear loading flag
    data_values$load_in_progress <- FALSE
  })
  
  ## ---- MANUAL RELOAD HANDLER -----------------------------------------------
  # Allow manual data reload (if input exists)
  observeEvent(input$reload_data, {
    if (!isTRUE(auth_values$authenticated)) {
      showNotification(
        "Please log in to reload data",
        type = "warning",
        duration = 3
      )
      return()
    }
    
    log_app_event("data", "INFO", 
                  paste("Manual data reload triggered by user:", 
                        auth_values$username %||% "unknown"))
    
    # Clear cache and reload
    clear_data_cache(verbose = TRUE)
    data_values$data_loaded <- FALSE
    data_values$load_in_progress <- FALSE
    
    showNotification(
      "Reloading data...",
      type = "message",
      duration = 2
    )
  })
  
  ## ---- PROCESSED DATA REACTIVE ----------------------------------------------
  # Return reactive expression for other modules to use
  get_processed_data <- reactive({
    # Validate inputs
    validation <- validate_module_inputs(auth_values, data_values)
    
    if (!validation$both_valid) {
      log_app_event("data", "DEBUG", 
                    "Processed data reactive: validation failed")
      return(NULL)
    }
    
    log_app_event("data", "DEBUG", 
                  paste("Processed data reactive: returning", 
                        nrow(data_values$processed_data) %||% 0, "records"))
    
    return(data_values$processed_data)
  })
  
  ## ---- SESSION CLEANUP ------------------------------------------------------
  # Clean up when session ends
  session$onSessionEnded(function() {
    # Get non-reactive snapshot of username
    username_snapshot <- isolate(auth_values$username) %||% "unknown"
    
    log_app_event("data", "INFO", 
                  paste("Data module session ended for user:", username_snapshot))
    
    # Optional: clear cache on session end (uncomment if desired)
    # clear_data_cache(verbose = FALSE)
  })
    
  log_app_event("data", "INFO", "Data module server setup completed")
  
  # Return reactive for processed data
  return(get_processed_data)
}

## ---- MODULE EXPORTS --------------------------------------------------------
# Functions exported for use by other modules:
# - init_data()
# - load_and_process_dataset() 
# - validate_data()
# - generate_data_summary_df()
# - clear_data_cache()
# - data_server()

log_app_event("data", "INFO", "Data module server functions loaded")