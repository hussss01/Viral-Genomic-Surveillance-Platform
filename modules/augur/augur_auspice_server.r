# Purpose: Manage Auspice background server process
# Contains:
# - Starting/stopping Auspice server
# - Process management
# - Health checks
# - Port management

# AUGUR AUSPICE SERVER MANAGEMENT

#' Safely check if a processx process is alive
#' @param px processx process object or NULL
#' @return Logical - TRUE if alive, FALSE otherwise
is_process_alive <- function(px) {
  if (is.null(px)) return(FALSE)
  
  tryCatch({
    # Check if object has the is_alive method and call it
    if (inherits(px, "process") && !is.null(px$is_alive)) {
      return(px$is_alive())
    }
    return(FALSE)
  }, error = function(e) {
    return(FALSE)
  })
}

#' Start Auspice background server
#' @param export_dir Directory containing Auspice JSON files
#' @param dataset_name Dataset name (default: "tree")
#' @param port Port number for Auspice server (note: Auspice 2.x ignores this, always uses 4000)
#' @return processx process object or NULL
start_auspice_server <- function(export_dir,
                                 dataset_name = "tree",
                                 port = AUGUR_CONSTANTS$auspice$local_port) {
  # Check if auspice CLI is available
  bin <- Sys.which("auspice")
  if (!nzchar(bin)) {
    log_app_event("auspice", "ERROR", "'auspice' CLI not found on PATH")
    log_app_event("auspice", "ERROR", "Please install: npm install -g @nextstrain/auspice")
    return(invisible(NULL))
  }
  
  log_app_event("auspice", "INFO", paste("Found auspice at:", bin))
  
  # Validate export directory
  if (!dir.exists(export_dir)) {
    log_app_event("auspice", "ERROR", paste("Export dir does not exist:", export_dir))
    return(invisible(NULL))
  }
  
  # Check for dataset files
  json_file <- file.path(export_dir, paste0(dataset_name, ".json"))
  if (!file.exists(json_file)) {
    log_app_event("auspice", "WARN", paste("Dataset JSON not found:", json_file))
  }
  
  # Stop any existing server
  stop_auspice_server()
  
  # Create log file for Auspice output
  auspice_log <- file.path("logs", "auspice_server.log")
  if (!dir.exists("logs")) dir.create("logs", recursive = TRUE)
  
  # Start new Auspice server
  tryCatch({
    log_app_event("auspice", "INFO", "Starting Auspice server...")
    
    px <- processx::process$new(
      command = bin,
      args = c("view", 
              "--datasetDir", export_dir,
              "--verbose"),
      stdout = auspice_log,
      stderr = auspice_log,
      env = c(
        PATH = Sys.getenv("PATH"),
        HOST = "0.0.0.0"  # Bind to all interfaces instead of just 127.0.0.1
      ),
      supervise = TRUE,
      cleanup = TRUE
    )
    
    # Wait a moment for process to start
    Sys.sleep(0.5)
    
    # Check if process is actually running
    if (!px$is_alive()) {
      exit_status <- px$get_exit_status()
      log_app_event("auspice", "ERROR", 
                   paste("Auspice process died immediately. Exit code:", exit_status))
      
      # Try to read error output
      if (file.exists(auspice_log)) {
        error_lines <- tail(readLines(auspice_log, warn = FALSE), 10)
        log_app_event("auspice", "ERROR", 
                     paste("Auspice error:", paste(error_lines, collapse = " | ")))
      }
      
      return(invisible(NULL))
    }
    
    # Store process handle globally
    options(
      augur_auspice_process = px,
      augur_last_export_dir = export_dir,
      augur_auspice_log = auspice_log
    )
    
    log_app_event("auspice", "INFO",
                 sprintf("Auspice started at http://localhost:4000 (datasetDir=%s)", export_dir))
    log_app_event("auspice", "INFO", paste("Auspice logs:", auspice_log))
    
    invisible(px)
    
  }, error = function(e) {
    log_app_event("auspice", "ERROR", paste("Failed to start Auspice:", e$message))
    invisible(NULL)
  })
}

#' Stop Auspice background server
stop_auspice_server <- function() {
  px <- getOption("augur_auspice_process", NULL)
  
  if (is_process_alive(px)) {
    try({
      px$kill()
      log_app_event("auspice", "INFO", "Auspice server stopped")
    }, silent = TRUE)
    
    options(
      augur_auspice_process = NULL,
      augur_last_export_dir = NULL
    )
  }
}

#' Check if Auspice server is running
#' @return Logical
is_auspice_running <- function() {
  px <- getOption("augur_auspice_process", NULL)
  is_process_alive(px)
}

#' Get Auspice server URL
#' @return Character, URL or NULL if not running
get_auspice_url <- function() {
  if (is_auspice_running()) {
    sprintf("%s/%s",
            AUGUR_CONSTANTS$auspice$local_url,
            AUGUR_CONSTANTS$auspice$dataset_stem)
  } else {
    NULL
  }
}

#' Check if Auspice server is responding
#' @param port Integer, port number
#' @param timeout Integer, seconds to wait for response
#' @return Logical, TRUE if server is responding
check_auspice_health <- function(port = 4000, timeout = 2) {
  # Try multiple endpoints - Auspice might respond to different URLs
  urls <- c(
    paste0("http://localhost:", port, "/"),                    # Root page
    paste0("http://localhost:", port, "/charon/getAvailable"), # API endpoint
    paste0("http://localhost:", port, "/favicon.ico")          # Static file
  )
  
  for (url in urls) {
    result <- tryCatch({
      # Use curl if available, otherwise url()
      if (requireNamespace("curl", quietly = TRUE)) {
        handle <- curl::new_handle()
        curl::handle_setopt(handle, timeout = timeout, connecttimeout = timeout)
        response <- curl::curl_fetch_memory(url, handle = handle)
        return(response$status_code < 500)  # Accept any non-server-error response
      } else {
        # Fallback to base R
        con <- url(url, open = "r", timeout = timeout)
        on.exit(try(close(con), silent = TRUE))
        readLines(con, n = 1, warn = FALSE)
        return(TRUE)
      }
    }, error = function(e) {
      FALSE
    })
    
    if (result) {
      log_app_event("auspice", "DEBUG", paste("Health check passed:", url))
      return(TRUE)
    }
  }
  
  return(FALSE)
}

#' Wait for Auspice server to be ready
#' @param port Integer, port number
#' @param max_wait Integer, maximum seconds to wait
#' @return Logical, TRUE if server is ready
wait_for_auspice <- function(port = 4000, max_wait = 10) {
  log_app_event("auspice", "INFO", "Waiting for Auspice server to be ready...")
  
  start_time <- Sys.time()
  attempts <- 0
  
  # Give server initial time to start
  Sys.sleep(1)
  
  while (difftime(Sys.time(), start_time, units = "secs") < max_wait) {
    attempts <- attempts + 1
    
    if (check_auspice_health(port, timeout = 1)) {
      elapsed <- round(difftime(Sys.time(), start_time, units = "secs"), 1)
      log_app_event("auspice", "INFO", 
                   paste("Auspice server ready after", elapsed, "seconds (", attempts, "attempts)"))
      return(TRUE)
    }
    
    Sys.sleep(0.5)
  }
  
  log_app_event("auspice", "ERROR", 
               paste("Auspice server not ready after", max_wait, "seconds (", attempts, "attempts)"))
  
  # Log process status for debugging
  px <- getOption("augur_auspice_process", NULL)
  if (!is.null(px)) {
    tryCatch({
      log_app_event("auspice", "DEBUG", paste("Process alive:", px$is_alive()))
      log_app_event("auspice", "DEBUG", paste("Process status:", px$get_status()))
      
      # Read log file
      log_file <- getOption("augur_auspice_log", NULL)
      if (!is.null(log_file) && file.exists(log_file)) {
        log_lines <- tail(readLines(log_file, warn = FALSE), 10)
        log_app_event("auspice", "DEBUG", paste("Log:", paste(log_lines, collapse = " | ")))
      }
    }, error = function(e) {
      log_app_event("auspice", "DEBUG", "Could not read process status")
    })
  }
  
  return(FALSE)
}

log_app_event("augur", "INFO", "Augur Auspice server utilities loaded")