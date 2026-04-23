# CONFIGURATION MODULE: config.R
# Application configuration, constants, and settings

## ---- APP METADATA ------------------------------------------------------------
APP_CONFIG <- list(
  name        = "Outbreak Sequence Database",
  version     = "1.0.0",
  description = "Interactive visualization tool for FMDV outbreak sequence data",
  author      = "Outbreak Research Team",
  contact     = "research@outbreak-database.org",
  last_update = "2024-08-20"
)

modules = list(
  auth = "Authentication and access control",
  data = "Data loading and processing", 
  table = "Data table display and interaction",
  map = "Geographic mapping and visualization",
  temporal = "Temporal analysis and statistics",
  auspice = "Phylogenetic tree visualization",
  augur = "Phylogenetic analysis pipeline",  # NEW
  debug = "Development debugging tools"
)

## ---- DB CONFIG ---------------------------------------------------------------
DB_CONFIG <- list(
  # SQLite for development
  sqlite_path = "data/outbreak_sequences.db",
  
  # PostgreSQL for production
  pg_host     = Sys.getenv("DB_HOST", "localhost"),
  pg_port     = Sys.getenv("DB_PORT", "5432"),
  pg_database = Sys.getenv("DB_NAME", "outbreak_db"),
  pg_username = Sys.getenv("DB_USER", "postgres"),
  pg_password = Sys.getenv("DB_PASS", ""),
  
  # Connection pool settings
  pool_min = 1,
  pool_max = 10,
  pool_idle_timeout = 60
)

## ---- DATA PATHS --------------------------------------------------------------
DATA_CONFIG <- list(
  # Directories
  data_dir   = "data_in/",
  data_in_dir = "data_in/",
  upload_dir = "uploads/",
  export_dir = "exports/",
  backup_dir = "backups/",
  
  # Files
  fmd_data_file   = "data_in/data_in.csv",
  coordinates_db  = "data/coordinates.csv",
  country_codes   = "data/country_codes.csv",
  
  # Limits (MB)
  max_upload_size = 50,
  max_export_size = 100,
  
  # Formats
  supported_formats = c(".csv", ".xlsx", ".tsv", ".txt")
)

## ---- PIPELINE CONFIG (AUGUR / AUSPICE) --------------------------------------
# [ADD] Central config for the Augur pipeline & Auspice
AUGUR_CONFIG <- list(
  # FASTA source used when the data frame doesn't carry a Sequence column
  fasta_source = Sys.getenv("FMD_FASTA_SOURCE", unset = "data_in/seq_in.fasta"),

  # Workflow directories (keep in sync with AUGUR_CONSTANTS in augur_module.r)
  workflow_dir = "workflow",
  runs_dir     = "workflow/runs",
  logs_dir     = "logs",

  # Auspice serving
  auspice_port  = as.integer(Sys.getenv("AUSPICE_PORT", "4000")),
  dataset_stem  = "tree"
)

# [ADD] Expose FASTA path globally; augur_module reads this via getOption("fmd.fasta_source")
options(fmd.fasta_source = AUGUR_CONFIG$fasta_source)

## ---- UI CONFIG ---------------------------------------------------------------
UI_CONFIG <- list(
  theme              = "blue",
  sidebar_collapsed  = FALSE,
  
  # Table
  default_page_length = 15,
  max_page_length     = 100,
  
  # Map
  default_zoom  = 3,
  min_zoom      = 1,
  max_zoom      = 18,
  default_center = list(lat = -15, lng = -60),
  
  # Plots
  plot_height  = 400,
  plot_width   = "100%",
  default_colors = c(
    "#1f77b4","#ff7f0e","#2ca02c","#d62728","#9467bd",
    "#8c564b","#e377c2","#7f7f7f","#bcbd22","#17becf"
  )
)

## ---- AUTH CONFIG -------------------------------------------------------------
AUTH_CONFIG <- list(
  # Session
  session_timeout_minutes = 30,
  max_login_attempts      = 5,
  lockout_duration_minutes = 15,
  
  # Password reqs
  min_password_length   = 8,
  require_special_chars = FALSE,
  require_numbers       = FALSE,
  require_uppercase     = FALSE,
  
  # Security headers
  enable_csrf_protection = TRUE,
  enable_secure_cookies  = TRUE,
  
  # Logging
  log_login_attempts = TRUE,
  log_data_access    = TRUE
)

## ---- API CONFIG --------------------------------------------------------------
API_CONFIG <- list(
  # Rate limits
  requests_per_minute = 60,
  requests_per_hour   = 1000,
  
  # Endpoints
  base_url  = "/api/v1",
  endpoints = list(
    sequences = "/sequences",
    countries = "/countries",
    statistics = "/stats",
    download  = "/download"
  ),
  
  # Formats
  default_format   = "json",
  supported_formats = c("json", "csv", "xml")
)

## ---- VALIDATION CONFIG -------------------------------------------------------
VALIDATION_CONFIG <- list(
  required_fields = c("ID", "Accession", "date", "iso3c", "geo_loc_name"),
  
  field_rules = list(
    ID = list(
      pattern    = "^[A-Z]-[0-9]{4,}$",
      max_length = 20
    ),
    Accession = list(
      pattern    = "^[A-Z]{1,2}[0-9]{6,}$",
      max_length = 15
    ),
    date = list(
      format   = "%m/%d/%Y",
      min_date = "1980-01-01",
      max_date = Sys.Date()
    ),
    iso3c = list(
      pattern = "^[A-Z]{3}$",
      length  = 3
    ),
    host = list(
      allowed_values  = c("cattle","swine","sheep","goat","buffalo","camel","deer","unknown"),
      case_sensitive  = FALSE
    ),
    virus_type = list(
      allowed_values = c("A","O","C","SAT1","SAT2","SAT3","Asia1"),
      case_sensitive = TRUE
    )
  ),
  
  quality_thresholds = list(
    min_complete_metadata   = 0.8,  # 80%
    max_missing_coordinates = 0.2,  # 20%
    max_duplicate_rate      = 0.05  # 5%
  )
)

## ---- LOGGING CONFIG ----------------------------------------------------------
LOG_CONFIG <- list(
  level      = "INFO", # DEBUG, INFO, WARN, ERROR
  app_log    = "logs/app.log",
  access_log = "logs/access.log",
  error_log  = "logs/error.log",
  
  max_file_size = "10MB",
  max_files     = 5,
  
  format           = "[%{timestamp}] %{level} %{message}",
  timestamp_format = "%Y-%m-%d %H:%M:%S"
)

## ---- PERFORMANCE CONFIG ------------------------------------------------------
PERFORMANCE_CONFIG <- list(
  # Caching
  enable_caching        = TRUE,
  cache_timeout_minutes = 60,
  max_cache_size_mb     = 100,
  
  # Pagination
  default_page_size = 50,
  max_page_size     = 1000,
  
  # Chunking
  chunk_size = 1000,
  
  # Memory
  max_memory_mb = 512,
  gc_threshold  = 0.8
)

## ---- EMAIL CONFIG ------------------------------------------------------------
EMAIL_CONFIG <- list(
  smtp_server   = Sys.getenv("SMTP_SERVER", ""),
  smtp_port     = as.numeric(Sys.getenv("SMTP_PORT", "587")),
  smtp_username = Sys.getenv("SMTP_USER", ""),
  smtp_password = Sys.getenv("SMTP_PASS", ""),
  
  admin_email   = "admin@outbreak-database.org",
  support_email = "support@outbreak-database.org",
  
  send_login_notifications  = FALSE,
  send_error_notifications  = TRUE,
  send_backup_notifications = TRUE
)

## ---- DEBUG CONFIG ------------------------------------------------------------
DEBUG_CONFIG <- list(
  enabled              = Sys.getenv("DEBUG_MODE",  "FALSE") == "TRUE",
  level                = Sys.getenv("DEBUG_LEVEL", "INFO"), # DEBUG, INFO, WARN, ERROR
  
  show_debug_panel       = TRUE,
  show_reactive_log      = TRUE,
  show_data_inspection   = TRUE,
  show_performance_metrics = TRUE,
  
  trace_shiny     = TRUE,
  trace_reactives = TRUE,
  verbose_logging = TRUE,
  
  max_debug_rows    = 100,
  debug_sample_size = 10,
  
  use_sample_data = FALSE,
  test_data_size  = 50
)

## ---- DEBUG INIT --------------------------------------------------------------
init_debug_mode <- function() {
  if (isTRUE(DEBUG_CONFIG$enabled)) {
    cat("=== DEBUG MODE ENABLED ===\n")
    cat("Debug level:", DEBUG_CONFIG$level, "\n")
    cat("Timestamp:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"), "\n")
    cat("============================\n")
    
    if (isTRUE(DEBUG_CONFIG$trace_shiny)) {
      options(shiny.trace = TRUE)
      options(shiny.fullstacktrace = TRUE)
      options(shiny.error = browser)
    }
    if (isTRUE(DEBUG_CONFIG$trace_reactives)) {
      options(shiny.reactlog = TRUE)
    }
    
    options(warn = 1) # immediate warnings
    if (isTRUE(DEBUG_CONFIG$verbose_logging)) {
      options(shiny.trace.enabled = TRUE)
    }
    cat("Debug options configured\n")
  } else {
    # production defaults
    options(shiny.trace = FALSE)
    options(shiny.reactlog = FALSE)
    options(warn = 0)
  }
}

## ---- DEBUG HELPERS -----------------------------------------------------------
debug_log <- function(message, level = "INFO", module = "GENERAL") {
  if (!isTRUE(DEBUG_CONFIG$enabled)) return(invisible())
  
  levels <- c(DEBUG = 1, INFO = 2, WARN = 3, ERROR = 4)
  current_level  <- levels[[DEBUG_CONFIG$level]]
  message_level  <- levels[[level]]
  if (is.null(current_level) || is.null(message_level)) return(invisible())
  
  if (message_level >= current_level) {
    timestamp    <- format(Sys.time(), "%H:%M:%S.%OS3")
    formatted_msg <- paste0("[", timestamp, "] [", level, "] [", module, "] ", message)
    cat(formatted_msg, "\n")
    # (Note: the "also write to file if not enabled" branch in original would never run)
  }
  invisible()
}

debug_timer <- function(name) {
  if (!isTRUE(DEBUG_CONFIG$enabled)) return(function() invisible(NA_real_))
  start_time <- Sys.time()
  debug_log(paste("TIMER START:", name), "DEBUG", "PERF")
  function() {
    end_time <- Sys.time()
    duration <- round(as.numeric(end_time - start_time), 3)
    debug_log(paste("TIMER END:", name, "-", duration, "seconds"), "DEBUG", "PERF")
    duration
  }
}

debug_memory <- function(label = "") {
  if (!isTRUE(DEBUG_CONFIG$enabled)) return(invisible())
  if (requireNamespace("pryr", quietly = TRUE)) {
    mem_usage <- round(as.numeric(pryr::mem_used()) / 1024^2, 1)
    debug_log(paste("MEMORY", label, ":", mem_usage, "MB"), "DEBUG", "MEMORY")
  }
  invisible()
}

debug_inspect_data <- function(data, name = "data") {
  if (!isTRUE(DEBUG_CONFIG$enabled) || is.null(data)) return(invisible())
  debug_log(paste("=== INSPECTING", toupper(name), "==="), "DEBUG", "DATA")
  debug_log(paste("Class:", paste(class(data), collapse = ", ")), "DEBUG", "DATA")
  
  if (is.data.frame(data)) {
    debug_log(paste("Dimensions:", nrow(data), "x", ncol(data)), "DEBUG", "DATA")
    debug_log(paste("Columns:", paste(names(data), collapse = ", ")), "DEBUG", "DATA")
    missing_counts <- sapply(data, function(x) sum(is.na(x)))
    missing_cols <- missing_counts[missing_counts > 0]
    if (length(missing_cols) > 0) {
      debug_log(paste("Missing values:", paste(names(missing_cols), "=", missing_cols, collapse = ", ")), "DEBUG", "DATA")
    }
    if (nrow(data) > 0) {
      ss <- min(DEBUG_CONFIG$debug_sample_size, nrow(data))
      debug_log(paste("Sample rows (first", ss, "):"), "DEBUG", "DATA")
      sample_data <- utils::head(data, ss)
      for (i in seq_len(nrow(sample_data))) {
        debug_log(paste("Row", i, ":", paste(names(sample_data), "=", sample_data[i, ], collapse = " | ")), "DEBUG", "DATA")
      }
    }
  } else if (is.list(data)) {
    debug_log(paste("List length:", length(data)), "DEBUG", "DATA")
    debug_log(paste("List names:", paste(names(data), collapse = ", ")), "DEBUG", "DATA")
  } else {
    debug_log(paste("Length:", length(data)), "DEBUG", "DATA")
    debug_log(paste("Sample values:", paste(utils::head(data, 5), collapse = ", ")), "DEBUG", "DATA")
  }
  debug_log("=== END INSPECTION ===", "DEBUG", "DATA")
  invisible()
}

debug_reactive <- function(reactive_expr, name = "reactive") {
  if (!isTRUE(DEBUG_CONFIG$enabled)) return(reactive_expr)
  reactive({
    debug_log(paste("REACTIVE", name, "triggered"), "DEBUG", "REACTIVE")
    timer  <- debug_timer(paste("REACTIVE", name))
    result <- reactive_expr()
    timer()
    debug_inspect_data(result, paste("REACTIVE", name, "result"))
    result
  })
}

## ---- FEATURE FLAGS -----------------------------------------------------------
FEATURE_FLAGS <- list(
  enable_user_registration   = FALSE,
  enable_data_upload         = FALSE,
  enable_api_access          = FALSE,
  enable_advanced_analytics  = TRUE,
  enable_collaboration_tools = FALSE,
  enable_real_time_updates   = FALSE,
  enable_machine_learning    = FALSE,
  enable_phylogenetic_analysis = TRUE,
  enable_auspice_integration   = TRUE,
  enable_debug_panel           = DEBUG_CONFIG$enabled
)

## ---- AUSPICE CONFIG ----------------------------------------------------------
# Note: There is also an AUSPICE_CONFIG in the Auspice module; keep these in sync.
AUSPICE_CONFIG <- list(
  auspice_url   = "https://auspice.us",
  local_auspice = FALSE,
  local_port    = AUGUR_CONFIG$auspice_port,
  
  tree_data_dir = "data/trees/",
  metadata_dir  = "data/metadata/",
  
  default_dataset  = "fmdv_sa",
  color_by_options = c("country", "host", "year", "virus_type", "region"),
  
  iframe_height = "600px",
  iframe_width  = "100%",
  
  # Data processing
  max_sequences_for_tree = 500,
  auto_subsample         = TRUE,
  subsample_method       = "random"
)

## ---- HELPERS -----------------------------------------------------------------
#' Get configuration value from a named config list
#' @param config_name character, e.g. "APP_CONFIG"
#' @param key optional element name
#' @param default default value if not found
get_config <- function(config_name, key = NULL, default = NULL) {
  cfg <- get0(config_name, envir = .GlobalEnv, inherits = TRUE, ifnotfound = NULL)
  if (is.null(cfg)) return(default)
  if (is.null(key)) return(cfg)
  if (is.null(names(cfg)) || !(key %in% names(cfg))) return(default)
  cfg[[key]]
}

#' Check if a feature flag is enabled
is_feature_enabled <- function(feature_name) {
  get_config("FEATURE_FLAGS", feature_name, FALSE)
}

#' Ensure essential directories exist
init_directories <- function() {
  dirs <- c(
    DATA_CONFIG$data_dir,
    DATA_CONFIG$data_in_dir,
    DATA_CONFIG$upload_dir,
    DATA_CONFIG$export_dir,
    DATA_CONFIG$backup_dir,
    AUGUR_CONFIG$workflow_dir,
    AUGUR_CONFIG$runs_dir,
    "logs/"
  )
  for (d in dirs) {
    if (!dir.exists(d)) {
      dir.create(d, recursive = TRUE, showWarnings = FALSE)
      cat("Created directory:", d, "\n")
    }
  }
  invisible(TRUE)
}

#' Validate configuration at startup
validate_config <- function() {
  errors <- character()
  warnings <- character()
  
  if (!dir.exists(DATA_CONFIG$data_dir)) {
    warnings <- c(warnings, paste("Data directory does not exist:", DATA_CONFIG$data_dir))
  }
  if (DATA_CONFIG$max_upload_size <= 0) {
    errors <- c(errors, "Invalid max_upload_size")
  }
  if (AUTH_CONFIG$session_timeout_minutes <= 0) {
    errors <- c(errors, "Invalid session timeout")
  }
  
  if (length(errors) > 0) stop("Configuration errors:\n", paste(errors, collapse = "\n"))
  if (length(warnings) > 0) warning("Configuration warnings:\n", paste(warnings, collapse = "\n"))
  cat("Configuration validation completed successfully\n")
  invisible(TRUE)
}

## ---- INIT ON LOAD ------------------------------------------------------------
init_directories()
validate_config()
init_debug_mode()

# (Optional) null-coalescing helper, if not already defined elsewhere
if (!exists("%||%", mode = "function")) {
  `%||%` <- function(x, y) if (is.null(x) || (is.atomic(x) && length(x) == 1 && is.na(x))) y else x
}
