# AUGUR SERVER LOGIC
# Purpose: Main server logic and reactive orchestration
# Contains:
# - augur_server() main function
# - Reactive state management
# - Observer setup
# - Output rendering
# - Event handlers (buttons, updates)


#' Augur module server function
#' @param id Module namespace ID
#' @param auth_values Reactive values with auth state
#' @param data_values Reactive values with data state
#' @return Reactive expression with module state
augur_server <- function(id, auth_values, data_values) {
  moduleServer(id, function(input, output, session) {
    
    # Initialize directories
    ensure_dir(AUGUR_CONSTANTS$paths$workflow_dir)
    ensure_dir(AUGUR_CONSTANTS$paths$runs_dir)
    ensure_dir(AUGUR_CONSTANTS$paths$logs_dir)
    
    # Module state
    state <- reactiveValues(
      augur_ok = FALSE,
      log = character(0),
      last_export_dir = NULL,
      error = NULL
    )
    
    # Check Augur installation
    observe({
      chk <- augur_check()
      state$augur_ok <- isTRUE(chk$installed)
      
      if (!state$augur_ok) {
        state$error <- paste("Augur not found.", chk$message)
        log_app_event("augur", "ERROR", state$error)
      } else {
        log_app_event("augur", "INFO", paste("Augur available:", chk$message))
      }
    })
    
    # Reactive filtered data frame
    selected_df <- reactive({
      req(data_values$processed_data)
      df <- data_values$processed_data
      
      # Ensure strain column exists
      df <- ensure_strain_column(df)
      
      # Apply country filter
      df <- apply_country_filter(df, input$augur_country)
      
      # Apply date filter
      df <- apply_date_filter(df, input$augur_date)
      
      # Apply max sequences limit
      df <- apply_max_sequences(df, input$augur_max_n)
      
      df
    })
    
    # Populate country choices from data
    observe({
      req(data_values$processed_data)
      countries <- sort(unique(stats::na.omit(data_values$processed_data$country)))
      
      updateSelectInput(
        session, 
        "augur_country",
        choices = c("All", countries),
        selected = "All"
      )
    })
    
    # Initialize date range from data
    observe({
      req(data_values$processed_data)
      date_range <- get_date_range(data_values$processed_data)
      
      if (is.null(date_range)) return()
      
      cur <- isolate(input$augur_date)
      
      if (is.null(cur) || any(is.na(cur))) {
        # First time - set selection and bounds
        updateDateRangeInput(
          session, "augur_date",
          start = date_range$min, 
          end = date_range$max,
          min = date_range$min, 
          max = date_range$max
        )
      } else {
        # Keep user's selection, just update bounds
        updateDateRangeInput(
          session, "augur_date", 
          min = date_range$min, 
          max = date_range$max
        )
      }
    })
    
    # Render selection table
    output$augur_selection_table <- DT::renderDT({
      req(selected_df())
      
      display_cols <- intersect(
        names(selected_df()),
        c("strain", "virus", "serotype", "date", "country", "pubmed_id", "region")
      )
      
      DT::datatable(
        selected_df()[, display_cols, drop = FALSE],
        selection = "none",
        options = list(
          pageLength = 10,
          dom = "tip"
        )
      )
    })
    
    # Render status message
    output$augur_status <- renderText({
      if (!state$augur_ok) {
        return("⚠️ Augur not available - please install Augur CLI")
      }
      
      n_selected <- tryCatch(nrow(selected_df()), error = function(e) 0)
      
      paste0("✓ Ready. ", n_selected, " sequences selected for analysis.")
    })
    
    # Render log
    output$augur_log <- renderText({
      paste(state$log, collapse = "\n")
    })
    
    # Run pipeline button handler
    observeEvent(input$augur_run, {
      req(state$augur_ok)
      df <- selected_df()
      
      # Validate minimum sequences
      shiny::validate(
        shiny::need(
          nrow(df) >= AUGUR_CONSTANTS$pipeline$min_sequences,
          paste("Need at least", AUGUR_CONSTANTS$pipeline$min_sequences, "sequences")
        )
      )
      
      # Disable button during run
      shinyjs::disable("augur_run")
      on.exit(shinyjs::enable("augur_run"), add = TRUE)
      
      # Clear previous log
      state$log <- character(0)
      
      # Create run directory
      run_id <- paste0("run_", timestamp_id())
      run_dir <- file.path(AUGUR_CONSTANTS$paths$runs_dir, run_id)
      ensure_dir(run_dir)
      
      # Log callback function
      append_log <- function(...) {
        state$log <- c(state$log, paste0(...))
      }
      
      append_log("Starting Augur pipeline...")
      append_log("Run ID: ", run_id)
      append_log("Sequences: ", nrow(df))
      append_log("")
      
      # Execute pipeline
      result <- run_augur_pipeline(df, run_dir, append_log)
      
      if (result$success) {
        # Store export directory
        state$last_export_dir <- result$export_dir
        options(augur_last_export_dir = result$export_dir)
        
        # Start Auspice server
        append_log("Starting Auspice server...")
        start_auspice_server(
          result$export_dir, 
          AUGUR_CONSTANTS$auspice$dataset_stem
        )
        
        # Auto-open if requested
        if (isTRUE(input$augur_autoload)) {
          auspice_url <- get_auspice_url()
          if (!is.null(auspice_url)) {
            browseURL(auspice_url)
          }
        }
        
        showNotification(
          "Pipeline completed successfully! Results available in Auspice.",
          type = "message",
          duration = 5
        )
        
      } else {
        # Pipeline failed
        append_log("")
        append_log("❌ Pipeline failed: ", result$error)
        
        showNotification(
          paste("Pipeline failed:", result$error),
          type = "error",
          duration = 10
        )
      }
    })
    
    # Reset button handler
    observeEvent(input$augur_reset, {
      state$log <- character(0)
      state$last_export_dir <- NULL
      
      showNotification("Pipeline reset", type = "message", duration = 2)
    })
    
    # Cleanup on session end
    session$onSessionEnded(function() {
      stop_auspice_server()
    })
    
    # Return module state
    return(reactive({
      list(
        ok = state$augur_ok,
        n_selected = tryCatch(nrow(selected_df()), error = function(e) 0L),
        last_export_dir = state$last_export_dir
      )
    }))
  })
}

# Helper functions for server logic

ensure_strain_column <- function(df) {
  if (!"strain" %in% names(df)) {
    if ("Accession" %in% names(df)) {
      df <- dplyr::rename(df, strain = Accession)
    } else if ("accession" %in% names(df)) {
      df <- dplyr::rename(df, strain = accession)
    } else {
      log_app_event("augur", "ERROR", "No strain/accession column found")
      return(data.frame())
    }
  }
  df
}

apply_country_filter <- function(df, country_input) {
  if (is.null(country_input) || 
      length(country_input) == 0 || 
      "All" %in% country_input) {
    return(df)
  }
  
  df %>% dplyr::filter(.data$country %in% country_input)
}

apply_date_filter <- function(df, date_input) {
  if (is.null(date_input) || 
      length(date_input) != 2 || 
      any(is.na(date_input))) {
    return(df)
  }
  
  dcol <- df$date
  if (!inherits(dcol, "Date")) {
    dcol <- suppressWarnings(lubridate::ymd(dcol, quiet = TRUE))
  }
  
  if (all(is.na(dcol))) return(df)
  
  df %>% dplyr::filter(
    !is.na(dcol) &
    dcol >= date_input[1] &
    dcol <= date_input[2]
  )
}

apply_max_sequences <- function(df, max_n) {
  if (is.null(max_n) || !is.numeric(max_n) || max_n <= 0) {
    return(df)
  }
  
  if (nrow(df) > max_n) {
    set.seed(1)
    df <- df[sample.int(nrow(df), max_n), , drop = FALSE]
  }
  
  df
}

get_date_range <- function(data) {
  d <- data$date
  
  # Coerce to Date if needed
  if (inherits(d, "POSIXct") || inherits(d, "POSIXt")) {
    d <- as.Date(d)
  }
  if (!inherits(d, "Date")) {
    d <- suppressWarnings(lubridate::ymd(d, quiet = TRUE))
  }
  
  if (all(is.na(d))) return(NULL)
  
  rng <- range(d, na.rm = TRUE)
  
  list(min = rng[1], max = rng[2])
}

log_app_event("augur", "INFO", "Augur server logic loaded")