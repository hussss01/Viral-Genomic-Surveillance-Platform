# AUSPICE SERVER LOGIC
# Purpose: Main server logic and reactive orchestration
# Contains:
# - auspice_server() main function
# - Reactive state management
# - Data filtering logic
# - Observer setup
# - Output rendering
# - Download handlers

# Get WSL IP for iframe access
get_wsl_ip <- function() {
  ip <- system("hostname -I | awk '{print $1}'", intern = TRUE)
  if (length(ip) > 0 && nchar(ip) > 0) {
    return(ip)
  }
  return("localhost")
}

#' Auspice module server function
#' @param input Shiny input object
#' @param output Shiny output object
#' @param session Shiny session object
#' @param auth_values Reactive values with auth state
#' @param data_values Reactive values with data state
#' @return Reactive expression with module summary
auspice_server <- function(input, output, session, auth_values, data_values) {
  
  tryCatch({
    log_app_event("auspice", "INFO", "Initializing Auspice server")
    
    # Initialize directories
    init_success <- init_auspice_directories()
    if (!init_success) {
      log_app_event("auspice", "ERROR", "Failed to initialize Auspice directories")
    }

    # Start Auspice server at app startup
    tryCatch({
      # Create a default empty auspice directory for server initialization
      default_auspice_dir <- "workflow/auspice_default"
      if (!dir.exists(default_auspice_dir)) {
        dir.create(default_auspice_dir, recursive = TRUE)
      }
      
      # Start server pointing to default directory
      if (exists("start_auspice_server")) {
        start_auspice_server(default_auspice_dir, "tree", 4000)
        log_app_event("auspice", "INFO", "Auspice server started at app initialization")
      }
    }, error = function(e) {
      log_app_event("auspice", "WARN", paste("Failed to pre-start Auspice server:", e$message))
    })
    
    # Module state
    auspice_state <- reactiveValues(
      metadata = NULL,
      tree_data = NULL,
      last_update = NULL,
      processing = FALSE,
      error_message = NULL,
      filtered_data = NULL,
      export_ready = FALSE,
      loaded_run = NULL 
    )
    
    # Busy and result tracking
    auspice_busy <- reactiveVal(FALSE)
    last_run_ok  <- reactiveVal(NULL)
    
    # Convert raw data to Auspice format when data changes
    observe({
      if (!isTRUE(auth_values$authenticated) || is.null(data_values$processed_data)) {
        auspice_state$metadata <- NULL
        auspice_state$tree_data <- NULL
        auspice_state$filtered_data <- NULL
        return()
      }
      
      isolate({
        auspice_state$processing <- TRUE
        auspice_state$error_message <- NULL
        
        tryCatch({
          log_app_event("auspice", "INFO", "Processing data for Auspice visualization")
          
          seq_df <- isolate(data_values$processed_data)
          if (is.function(seq_df)) {
            seq_df <- seq_df()
          }

          # Validate data frame
          if (!is.data.frame(seq_df)) {
            got <- paste0(class(seq_df), collapse = "/")
            log_app_event("auspice", "ERROR",
                          paste("Expected processed_data as data.frame, got:", got))
            showNotification("Auspice: internal error — processed data is not a table.",
                            type = "error", duration = 8)
            return(invisible(NULL))
          }
          
          seq_df <- as.data.frame(seq_df, stringsAsFactors = FALSE)

          # Convert to Auspice format
          metadata <- convert_to_auspice_metadata(seq_df, include_quality_flags = TRUE)
          
          if (is.null(metadata) || !nrow(metadata)) {
            log_app_event("auspice", "ERROR", "Data conversion failed")
            showNotification("Auspice metadata conversion failed. See logs.", 
                           type = "error", duration = 8)
            return(NULL)
          }

          auspice_state$metadata <- metadata
          auspice_state$last_update <- Sys.time()
          auspice_state$export_ready <- TRUE
          
          log_app_event("auspice", "INFO", 
                       paste("Successfully processed", nrow(metadata), 
                             "sequences for Auspice"))
          
        }, error = function(e) {
          error_info <- handle_auspice_error(e, "data processing")
          auspice_state$error_message <- error_info$message
          log_app_event("auspice", "ERROR", 
                       paste("Data processing failed:", error_info$technical_details))
        }, finally = {
          auspice_state$processing <- FALSE
        })
      })
    })
    
    # Update year filter range based on data
    observe({
      md <- auspice_state$metadata
      if (is.null(md) || !"year" %in% names(md)) return()

      yrs <- suppressWarnings(as.integer(md$year))
      yrs <- yrs[is.finite(yrs)]
      rng <- if (!length(yrs)) {
        c(1900L, as.integer(format(Sys.Date(), "%Y")))
      } else {
        range(yrs, na.rm = TRUE)
      }

      cur <- isolate(input$auspice_year_filter)
      if (is.null(cur) || length(cur) != 2 || cur[2] < rng[1] || cur[1] > rng[2]) {
        cur <- rng
      } else {
        cur <- c(max(rng[1], cur[1]), min(rng[2], cur[2]))
      }

      updateSliderInput(session, "auspice_year_filter", 
                       min = rng[1], max = rng[2], value = cur)
    })

    # Apply filters to Auspice data
    filtered_auspice_data <- reactive({
      md <- auspice_state$metadata
      if (is.null(md) || !nrow(md)) return(NULL)

      # Get filter values
      yr   <- input$auspice_year_filter
      ctry <- input$auspice_country_filter
      host <- input$auspice_host_filter

      # Year filter (range)
      yr_num <- suppressWarnings(as.integer(md$year))
      keep_year <- rep(TRUE, nrow(md))
      if (!is.null(yr) && length(yr) == 2 && all(is.finite(as.numeric(yr)))) {
        rng <- as.numeric(yr)
        keep_year <- !is.na(yr_num) & yr_num >= rng[1] & yr_num <= rng[2]
      }

      # Country filter (multi-select)
      keep_country <- rep(TRUE, nrow(md))
      if (!is.null(ctry) && length(ctry) && !identical(ctry, "All") && 
          "country" %in% names(md)) {
        keep_country <- md$country %in% ctry
      }

      # Host filter (multi-select)
      keep_host <- rep(TRUE, nrow(md))
      if (!is.null(host) && length(host) && !identical(host, "All") && 
          "host" %in% names(md)) {
        keep_host <- md$host %in% host
      }

      # Combine filters
      keep <- keep_year & keep_country & keep_host
      out <- md[keep, , drop = FALSE]

      # Remove invalid strains
      if ("strain" %in% names(out)) {
        out <- out[!is.na(out$strain) & nzchar(out$strain), , drop = FALSE]
      }

      log_app_event(
        "auspice", "INFO",
        paste(
          "Filter results — start:", nrow(md),
          "| year kept:", sum(keep_year, na.rm = TRUE),
          "| country kept:", sum(keep_country, na.rm = TRUE),
          "| host kept:", sum(keep_host, na.rm = TRUE),
          "| final:", nrow(out)
        )
      )

      if (!nrow(out)) return(NULL)
      out
    })

    # Create selection key for debouncing
    selection_key <- reactive({
      md <- auspice_state$metadata
      fd <- filtered_auspice_data()
      list(
        n    = if (is.null(fd)) 0L else nrow(fd),
        yr   = input$auspice_year_filter %||% integer(),
        ctry = input$auspice_country_filter %||% character(),
        host = input$auspice_host_filter %||% character()
      )
    }) %>% debounce(300)

    # Generate tree when selection changes
    run_auspice <- eventReactive(selection_key(), ignoreInit = TRUE, {
      fd <- req(filtered_auspice_data())

      # Don't overlap runs
      if (isTRUE(auspice_busy())) {
        log_app_event("auspice", "INFO", 
                     "Skipping run: previous Auspice build still in progress")
        return(last_run_ok() %||% NULL)
      }

      auspice_busy(TRUE)
      on.exit(auspice_busy(FALSE), add = TRUE)
      auspice_state$processing <- TRUE
      on.exit({ auspice_state$processing <- FALSE }, add = TRUE)

      tryCatch({
        log_app_event("auspice", "INFO", "Generating phylogenetic tree")
        tree_data <- generate_auspice_tree(fd, "sample")
        
        if (is.null(tree_data)) {
          auspice_state$error_message <- "Failed to generate phylogenetic tree"
          log_app_event("auspice", "ERROR", "Tree generation failed")
          last_run_ok(NULL)
          return(NULL)
        }

        auspice_state$tree_data     <- tree_data
        auspice_state$filtered_data <- fd
        auspice_state$error_message <- NULL
        last_run_ok(list(ok = TRUE, n = nrow(fd)))

        log_app_event("auspice", "INFO", "Phylogenetic tree generated successfully")
        last_run_ok()

      }, error = function(e) {
        info <- handle_auspice_error(e, "tree generation (eventReactive)")
        auspice_state$error_message <- info$message
        last_run_ok(NULL)
        NULL
      })
    }, ignoreNULL = TRUE)
    
    # Main Auspice visualization
    output$auspice_phylogeny <- renderUI({
      # Guard: not authenticated
      if (!isTRUE(auth_values$authenticated)) {
        log_app_event("auspice", "INFO", "Empty state: user not authenticated")
        return(tags$div(
          class = "alert alert-warning text-center",
          style = "margin: 50px;",
          tags$h4(icon("lock"), "Authentication Required"),
          tags$p("Please log in to access phylogenetic analysis features.")
        ))
      }

      # Guard: processing
      if (isTRUE(auspice_state$processing)) {
        log_app_event("auspice", "DEBUG", "UI render while processing Auspice data")
        return(tags$div(
          class = "text-center",
          style = "padding: 100px;",
          tags$div(class = "spinner-border text-primary", role = "status"),
          tags$h4("Processing phylogenetic data...", style = "margin-top: 20px;")
        ))
      }

      # Guard: error
      if (!is.null(auspice_state$error_message)) {
        log_app_event("auspice", "ERROR", 
                     paste("UI error state:", auspice_state$error_message))
        return(tags$div(
          class = "alert alert-danger",
          style = "margin: 50px;",
          tags$h4(icon("triangle-exclamation"), "Phylogenetic Analysis Error"),
          tags$p(auspice_state$error_message),
          tags$p("Please check your data and try again.")
        ))
      }

      # Ensure tree generation has run
      res <- run_auspice()
      fd <- filtered_auspice_data()

      # Guard: no data
      if (is.null(fd) || !nrow(fd)) {
        yr   <- isolate(input$auspice_year_filter)
        ctry <- isolate(input$auspice_country_filter)
        host <- isolate(input$auspice_host_filter)
        
        log_app_event(
          "auspice", "INFO",
          paste(
            "Empty state: no data available for Auspice UI",
            sprintf("year=%s", if (length(yr)==2) paste(yr, collapse="..") else "<unset>"),
            sprintf("country=%s", if (length(ctry)) paste(ctry, collapse=",") else "All"),
            sprintf("host=%s", if (length(host)) paste(host, collapse=",") else "All")
          )
        )
        
        return(tags$div(
          class = "alert alert-info text-center",
          style = "margin: 50px;",
          tags$h4(icon("circle-info"), "No Data Available"),
          tags$p("No sequences available for phylogenetic analysis with the current filters."),
          tags$p("Try adjusting your filter criteria or loading additional data.")
        ))
      }

      # Normal render
      log_app_event("auspice", "INFO", 
                   paste("Rendering Auspice viewer with", nrow(fd), "sequences"))
      dataset_name <- AUSPICE_CONSTANTS$defaults$dataset_name
      create_auspice_iframe(dataset_name, "600px")
    })
    
    # Download handlers
    output$download_tree_nexus <- downloadHandler(
      filename = function() {
        paste0("phylogenetic_tree_", format(Sys.Date(), "%Y%m%d"), ".nexus")
      },
      content = function(file) {
        if (!isTRUE(auth_values$authenticated)) {
          showNotification("Authentication required for downloads", type = "error")
          return(NULL)
        }
        
        if (is.null(auspice_state$tree_data) || is.null(auspice_state$filtered_data)) {
          showNotification("No tree data available for export", type = "error")
          return(NULL)
        }
        
        tryCatch({
          success <- export_nexus_tree(
            auspice_state$tree_data,
            auspice_state$filtered_data,
            file
          )
          
          if (success) {
            log_app_event("auspice", "INFO", "Nexus tree export completed")
            showNotification("Tree exported successfully", type = "success")
          } else {
            showNotification("Tree export failed", type = "error")
          }
          
        }, error = function(e) {
          error_info <- handle_auspice_error(e, "Nexus export")
          showNotification(error_info$message, type = "error")
        })
      }
    )
    
    output$download_phylo_metadata <- downloadHandler(
      filename = function() {
        paste0("phylogenetic_metadata_", format(Sys.Date(), "%Y%m%d"), ".csv")
      },
      content = function(file) {
        if (!isTRUE(auth_values$authenticated)) {
          showNotification("Authentication required for downloads", type = "error")
          return(NULL)
        }
        
        if (is.null(auspice_state$filtered_data)) {
          showNotification("No metadata available for export", type = "error")
          return(NULL)
        }
        
        tryCatch({
          success <- export_phylo_metadata(
            auspice_state$filtered_data,
            file,
            "csv"
          )
          
          if (success) {
            log_app_event("auspice", "INFO", "Metadata export completed")
            showNotification("Metadata exported successfully", type = "success")
          } else {
            showNotification("Metadata export failed", type = "error")
          }
          
        }, error = function(e) {
          error_info <- handle_auspice_error(e, "metadata export")
          showNotification(error_info$message, type = "error")
        })
      }
    )
    
    scan_augur_results <- function() {
      results_dir <- "workflow/augur_results"
      
      if (!dir.exists(results_dir)) {
        dir.create(results_dir, recursive = TRUE)
        return(data.frame(run_id = character(0), run_date = character(0), 
                          n_sequences = integer(0), has_json = logical(0)))
      }
      
      runs <- list.dirs(results_dir, recursive = FALSE, full.names = TRUE)
      runs <- runs[grep("run_\\d{8}-\\d{6}$", basename(runs))]
      
      if (length(runs) == 0) {
        return(data.frame(run_id = character(0), run_date = character(0), 
                          n_sequences = integer(0), has_json = logical(0)))
      }
      
      do.call(rbind, lapply(runs, function(r) {
        run_id <- basename(r)
        auspice_json <- file.path(r, "auspice", "tree.json")
        meta <- file.path(r, "metadata.tsv")
        
        n_seq <- 0
        if (file.exists(meta)) {
          n_seq <- tryCatch(nrow(read.delim(meta)), error = function(e) 0)
        }
        
        date_str <- gsub("run_(\\d{8})-(\\d{6})", "\\1 \\2", run_id)
        date_formatted <- format(as.POSIXct(date_str, format = "%Y%m%d %H%M%S"), "%Y-%m-%d %H:%M")
        
        data.frame(run_id = run_id, run_date = date_formatted, 
                  n_sequences = n_seq, has_json = file.exists(auspice_json),
                  stringsAsFactors = FALSE)
      }))
    }

    # Results table output
    output$results_table <- DT::renderDT({
      input$refresh_results
      
      results <- scan_augur_results()
      
      if (nrow(results) == 0) {
        return(data.frame(Message = "No results found. Run Augur pipeline first."))
      }
      
      results <- results[order(results$run_id, decreasing = TRUE), ]
      
      display <- data.frame(
        Run = results$run_id,
        Date = results$run_date,
        Sequences = results$n_sequences,
        Status = ifelse(results$has_json, "✓ Ready", "✗ Incomplete"),
        stringsAsFactors = FALSE
      )
      
      DT::datatable(
        display, 
        selection = "single", 
        rownames = FALSE,
        options = list(
          pageLength = 10, 
          dom = "t", 
          scrollY = "350px"
        )
      )
    })

    # Viewer status output
    output$viewer_status <- renderText({
      selected <- input$results_table_rows_selected
      if (is.null(selected) || length(selected) == 0) {
        return("No run selected")
      }
      
      results <- scan_augur_results()
      if (nrow(results) == 0) return("No results")
      
      # Sort the same way as the display table
      results <- results[order(results$run_id, decreasing = TRUE), ]
      
      # Now the index matches
      run <- results[selected, ]
      paste0("Selected: ", run$run_id, " (", run$n_sequences, " sequences)")
    })

    # Dataset info output
    output$dataset_info <- renderText({
      selected <- input$results_table_rows_selected
      if (is.null(selected) || length(selected) == 0) {
        return("No dataset selected. Select a run from the table and click 'Load Selected'.")
      }
      
      results <- scan_augur_results()
      if (nrow(results) == 0) return("No results available")
      
      run <- results[selected, ]
      
      info_lines <- c(
        paste("Run ID:", run$run_id),
        paste("Date:", run$run_date),
        paste("Sequences:", run$n_sequences),
        "",
        "Files:",
        paste("  Auspice JSON:", ifelse(run$has_json, "✓ Present", "✗ Missing")),
        "",
        paste("Location: workflow/augur_results/", run$run_id, sep = "")
      )
      
      paste(info_lines, collapse = "\n")
    })

    # Load result button handler
    observeEvent(input$load_result, {
      selected <- input$results_table_rows_selected
      
      if (is.null(selected) || length(selected) == 0) {
        showNotification("Please select a run first", type = "warning")
        return()
      }
      
      # Get the displayed table to match selected row correctly
      results <- scan_augur_results()
      if (nrow(results) == 0) return()
      
      # Sort the same way as the display table
      results <- results[order(results$run_id, decreasing = TRUE), ]
      
      # Now the index matches what user clicked
      run <- results[selected, ]
      
      log_app_event("auspice_viewer", "DEBUG", 
                  paste("Selected row", selected, "which is run", run$run_id))
      
      if (!run$has_json) {
        showNotification("Selected run is incomplete - missing Auspice JSON", type = "error")
        return()
      }
      
      auspice_dir <- file.path("workflow/augur_results", run$run_id, "auspice")
      
      tryCatch({
        # Show loading notification
        showNotification("Starting Auspice server...", type = "message", duration = NULL, id = "auspice_loading")
        
        # Start Auspice server pointing to this directory
        if (exists("start_auspice_server")) {
          start_auspice_server(auspice_dir, "tree", 4000)
        }
        
        # Wait for server to be ready with health check
        if (exists("wait_for_auspice")) {
          server_ready <- wait_for_auspice(port = 4000, max_wait = 10)
          
          if (!server_ready) {
            removeNotification("auspice_loading")
            showNotification(
              "Auspice server failed to start. Please try again.",
              type = "error",
              duration = 5
            )
            return()
          }
        } else {
          # Fallback if function doesn't exist
          Sys.sleep(2)
        }
        
        # Set loaded run and trigger iframe reload
        auspice_state$loaded_run <- run$run_id
        
        # Remove loading notification and show success
        removeNotification("auspice_loading")
        showNotification(
          paste("✓ Successfully loaded:", run$run_id), 
          type = "message", 
          duration = 3
        )
        log_app_event("auspice_viewer", "INFO", paste("Loaded dataset:", run$run_id))
        
      }, error = function(e) {
        removeNotification("auspice_loading")
        showNotification(paste("Failed to load:", e$message), type = "error", duration = 5)
        log_app_event("auspice_viewer", "ERROR", paste("Load failed:", e$message))
      })
    })

    # Auspice viewer iframe output
    output$auspice_viewer_iframe <- renderUI({
      # Require that a dataset has been loaded
      req(auspice_state$loaded_run)
      
      # Add timestamp to force reload when dataset changes
      timestamp <- as.numeric(Sys.time())
      wsl_ip <- get_wsl_ip()
      iframe_url <- paste0("http://", wsl_ip, ":4000/?d=tree&t=", timestamp)
      
      tags$iframe(
        src = iframe_url,
        width = "100%",
        height = "800px",
        frameborder = "0",
        style = "border: 1px solid #ddd;"
      )
    })
    log_app_event("auspice", "INFO", "Auspice server initialization completed")
    
    # Return summary for other modules
    get_auspice_summary <- reactive({
      if (is.null(auspice_state$filtered_data)) return(NULL)
      
      data <- auspice_state$filtered_data
      
      list(
        total_sequences = nrow(data),
        countries = unique(stats::na.omit(data$country)),
        hosts = unique(data$host[data$host != "Unknown"]),
        date_range = range(as.Date(data$date), na.rm = TRUE),
        virus_types = unique(stats::na.omit(data$virus_type)),
        quality_distribution = if ("data_quality" %in% names(data)) {
          table(data$data_quality)
        } else {
          NULL
        },
        geographic_coverage = sum(data$has_coordinates %||% FALSE, na.rm = TRUE),
        temporal_span = as.numeric(difftime(
          max(as.Date(data$date), na.rm = TRUE),
          min(as.Date(data$date), na.rm = TRUE),
          units = "days"
        )) / 365.25,
        last_update = auspice_state$last_update,
        processing = auspice_state$processing,
        export_ready = auspice_state$export_ready
      )
    })
    
    return(get_auspice_summary)
    
  }, error = function(e) {
    error_info <- handle_auspice_error(e, "Auspice server initialization")
    log_app_event("auspice", "ERROR", 
                 paste("Auspice server initialization failed:", 
                       error_info$technical_details))
    
    showNotification(
      "Phylogenetic analysis module failed to initialize. Some features may not work.",
      type = "error",
      duration = 10
    )
    
    reactive({
      list(
        total_sequences = 0,
        countries = character(0),
        hosts = character(0),
        date_range = c(NA, NA),
        virus_types = character(0),
        error = error_info$message,
        last_update = Sys.time(),
        processing = FALSE,
        export_ready = FALSE
      )
    })
  })
}

log_app_event("auspice", "INFO", "Auspice server logic loaded")