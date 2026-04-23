# AUSPICE IFRAME MANAGEMENT
# Purpose: iframe creation and URL management
# Contains:
# - iframe HTML generation
# - URL construction
# - Loading states
# - Error handling

#' Create Auspice iframe component
#' @param dataset_name Character, dataset identifier
#' @param height Character, CSS height value
#' @param prefer_latest_augur Logical, use latest Augur results
#' @return shiny.tag HTML iframe element
create_auspice_iframe <- function(dataset_name = NULL, 
                                  height = "600px", 
                                  prefer_latest_augur = TRUE) {
  tryCatch({
    # Check for Augur export directory
    augur_dir <- if (prefer_latest_augur) {
      getOption("augur_last_export_dir", NULL)
    } else {
      NULL
    }

    # Construct iframe URL
    if (!is.null(augur_dir)) {
      # Use local Auspice server with Augur results
      iframe_url <- paste0(AUSPICE_CONSTANTS$auspice_config$local_url, 
                          "/?d=local:tree")
      log_app_event("auspice", "INFO", 
                   paste("Using local Auspice with Augur data:", iframe_url))
    } else {
      # Fallback to hosted Auspice
      if (is.null(dataset_name)) {
        dataset_name <- AUSPICE_CONSTANTS$defaults$dataset_name
      }
      iframe_url <- generate_auspice_url(dataset = dataset_name)
      log_app_event("auspice", "INFO", paste("Using hosted Auspice:", iframe_url))
    }
    
    # Build iframe HTML
    tags$div(
      class = "auspice-container",
      style = paste0("height: ", height, "; width: 100%; position: relative;"),

      # Loading overlay
      tags$div(
        id = "auspice-loading",
        class = "auspice-loading-overlay",
        style = "position: absolute; top: 0; left: 0; right: 0; bottom: 0; 
                 background: rgba(255,255,255,0.9); display: flex; 
                 align-items: center; justify-content: center; z-index: 1000;",
        tags$div(
          class = "text-center",
          tags$div(class = "spinner-border text-primary", role = "status"),
          tags$p("Loading phylogenetic visualization...", 
                style = "margin-top: 10px;")
        )
      ),

      # Iframe
      tags$iframe(
        id = "auspice-iframe",
        src = iframe_url,
        width = "100%",
        height = height,
        frameborder = "0",
        style = "border: 1px solid #ddd; border-radius: 4px;",
        onload = "setTimeout(function() { 
          var loader = document.getElementById('auspice-loading'); 
          if (loader) loader.style.display = 'none'; 
        }, 100);"
      ),
      
      # Timeout handler
      tags$script(HTML("
        setTimeout(function() {
          var loader = document.getElementById('auspice-loading');
          if (loader && loader.style.display !== 'none') {
            loader.innerHTML = '<div class=\"alert alert-warning\">Auspice is taking longer than expected to load.</div>';
          }
        }, 15000);
      "))
    )

  }, error = function(e) {
    error_info <- handle_auspice_error(e, "iframe creation")
    tags$div(
      class = "alert alert-danger",
      tags$h4("Phylogenetic Visualization Error"),
      tags$p("Unable to load the phylogenetic tree viewer."),
      tags$p(tags$strong("Technical details:"), error_info$technical_details)
    )
  })
}

#' Generate Auspice URL with parameters
#' @param dataset Character, dataset name
#' @param color_by Character, coloring attribute
#' @param filters List, filter values
#' @return Character, complete Auspice URL
generate_auspice_url <- function(dataset = NULL, color_by = NULL, filters = NULL) {
  tryCatch({
    if (is.null(dataset)) {
      dataset <- AUSPICE_CONSTANTS$defaults$dataset_name
    }

    # Build parameter list
    params <- list()

    if (!is.null(color_by) && 
        color_by %in% AUSPICE_CONSTANTS$defaults$color_by_options) {
      params$c <- color_by
    }

    if (!is.null(filters) && is.list(filters)) {
      for (filter_name in names(filters)) {
        filter_values <- filters[[filter_name]]
        if (!is.null(filter_values) && length(filter_values) > 0) {
          vals <- filter_values[filter_values != "All"]
          if (length(vals) > 0) {
            params[[paste0("f_", filter_name)]] <- paste(vals, collapse = ",")
          }
        }
      }
    }

    # Determine if using local or hosted
    use_local <- isTRUE(AUSPICE_CONSTANTS$auspice_config$use_local)
    
    # Auto-switch to local if Augur export exists
    if (!use_local && !is.null(getOption("augur_last_export_dir", NULL))) {
      use_local <- TRUE
    }

    # Build URL
    if (use_local) {
      base_url <- AUSPICE_CONSTANTS$auspice_config$local_url
      params$d <- paste0("local:", dataset)
    } else {
      base_url <- AUSPICE_CONSTANTS$auspice_config$hosted_url
      base_url <- paste0(base_url, "/", dataset)
    }

    # Add query string
    if (length(params) > 0) {
      qs <- paste(
        utils::URLencode(names(params)), 
        utils::URLencode(as.character(params)), 
        sep = "=", 
        collapse = "&"
      )
      url <- paste0(base_url, "?", qs)
    } else {
      url <- base_url
    }

    log_app_event("auspice", "DEBUG", paste("Generated Auspice URL:", url))
    url

  }, error = function(e) {
    error_info <- handle_auspice_error(e, "URL generation")
    AUSPICE_CONSTANTS$auspice_config$hosted_url
  })
}

#' Check Auspice availability
#' @return List with availability information
check_auspice_availability <- function() {
  tryCatch({
    if (AUSPICE_CONSTANTS$auspice_config$use_local) {
      local_url <- AUSPICE_CONSTANTS$auspice_config$local_url
      local_available <- FALSE # Placeholder - implement actual check
      
      if (local_available) {
        return(list(
          available = TRUE,
          type = "local",
          url = local_url,
          message = "Local Auspice instance available"
        ))
      }
    }
    
    hosted_url <- AUSPICE_CONSTANTS$auspice_config$hosted_url
    
    list(
      available = TRUE,
      type = "hosted",
      url = hosted_url,
      message = "Using hosted Auspice service"
    )
    
  }, error = function(e) {
    list(
      available = FALSE,
      type = "none",
      url = NULL,
      message = paste("Auspice unavailable:", e$message)
    )
  })
}

log_app_event("auspice", "INFO", "Auspice iframe utilities loaded")