
# AUSPICE CONSTANTS
# Purpose: Module-specific constants and configuration
# Contains:
# - Server URLs and ports
# - Data processing limits
# - Default parameters
# - Color schemes

AUSPICE_CONSTANTS <- list(
  # Module metadata
  module_name = "AUSPICE",
  module_version = "1.0.0",
  
  # Auspice server configuration
  auspice_config = list(
    hosted_url = "https://auspice.us",
    local_url = "http://localhost:4000",
    use_local = FALSE,
    local_port = 4000,
    iframe_timeout = 30000, # 30 seconds
    max_retries = 3
  ),
  
  # Data processing limits
  data_limits = list(
    max_sequences_for_tree = 500,
    min_sequences_for_tree = 3,
    max_tree_depth = 1000,
    subsample_threshold = 100,
    auto_subsample = TRUE
  ),
  
  # File paths and directories
  paths = list(
    tree_data_dir = "data/trees/",
    metadata_dir = "data/metadata/",
    nexus_dir = "data/nexus/",
    temp_dir = "temp/auspice/"
  ),
  
  # Default datasets and options
  defaults = list(
    dataset_name = "fmdv_outbreak",
    color_by_options = c("country", "host", "year", "virus_type", "region", "continent"),
    default_color_by = "country",
    layout_options = c("rectangular", "radial", "unrooted"),
    default_layout = "rectangular"
  ),
  
  # Tree construction parameters
  tree_params = list(
    substitution_model = "GTR+G",
    bootstrap_replicates = 100,
    outgroup_method = "midpoint",
    branch_support_threshold = 70,
    date_format = "%Y-%m-%d"
  ),
  
  # Export formats
  export_formats = list(
    tree_formats = c("nexus", "newick", "phyloxml"),
    metadata_formats = c("csv", "tsv", "json"),
    image_formats = c("png", "svg", "pdf")
  ),
  
  # Performance settings
  performance = list(
    render_timeout = 15000, # 15 seconds
    update_debounce = 500,  # 500ms
    cache_duration = 3600,  # 1 hour
    max_cache_size = 100    # MB
  )
  
)

# ---- HELPER OPERATORS ---------------------------------------------------------
if (!exists("%||%", mode = "function")) {
  `%||%` <- function(x, y) {
    if (is.null(x) || (is.atomic(x) && length(x) == 1 && is.na(x))) y else x
  }
}

if (!exists("%+%", mode = "function")) {
  `%+%` <- function(x, y) paste0(x, y)
}

# ---- ERROR HANDLING ------------------------------------------------------------
#' Handle Auspice module errors
#' @param error Error object
#' @param context Character, operation context
#' @return List with error details
handle_auspice_error <- function(error, context = "auspice operation") {
  error_msg <- paste("Auspice module error in", context, ":", error$message)
  log_app_event("auspice", "ERROR", error_msg)
  
  list(
    type = "error",
    message = paste("Phylogenetic analysis error:", context),
    technical_details = error$message,
    timestamp = Sys.time(),
    context = context
  )
}

# ---- INPUT VALIDATION ----------------------------------------------------------
#' Validate Auspice inputs
#' @param ... Named inputs to validate
#' @return Logical, TRUE if valid
validate_auspice_inputs <- function(...) {
  inputs <- list(...)
  
  tryCatch({
    for (input_name in names(inputs)) {
      input_value <- inputs[[input_name]]
      
      # Check for NULL values
      if (is.null(input_value)) {
        log_app_event("auspice", "WARN", paste("Auspice input", input_name, "is NULL"))
        return(FALSE)
      }
      
      # Skip validation for vector inputs (like year_filter)
      if (length(input_value) > 1) {
        next
      }
      
      # Validate specific input types (only for scalar inputs)
      if (grepl("color_by", input_name)) {
        valid_options <- c("continent", "region", "host", "year", "virus_type", "country")
        if (!input_value %in% valid_options) {
          log_app_event("auspice", "WARN", paste("Invalid color_by option:", input_value))
          return(FALSE)
        }
      }
      
      if (grepl("_count$", input_name)) {
        if (!is.numeric(input_value) || input_value < 0) {
          log_app_event("auspice", "WARN", paste("Invalid count parameter:", input_value))
          return(FALSE)
        }
      }
      
      # Single year validation
      if (grepl("year", input_name) && !grepl("filter", input_name)) {
        if (is.numeric(input_value)) {
          current_year <- as.numeric(format(Sys.Date(), "%Y"))
          if (input_value < 1900 || input_value > current_year + 10) {
            log_app_event("auspice", "WARN", paste("Invalid year:", input_value))
            return(FALSE)
          }
        }
      }
    }
    
    TRUE
  }, error = function(e) {
    handle_auspice_error(e, "input validation")
    FALSE
  })
}

# ---- DIRECTORY INITIALIZATION -------------------------------------------------
#' Initialize Auspice directories
#' @return Logical, TRUE if successful
init_auspice_directories <- function() {
  tryCatch({
    dirs_to_create <- unlist(AUSPICE_CONSTANTS$paths)
    
    for (dir_path in dirs_to_create) {
      if (!dir.exists(dir_path)) {
        dir.create(dir_path, recursive = TRUE, showWarnings = FALSE)
        log_app_event("auspice", "INFO", paste("Created directory:", dir_path))
      }
    }
    
    log_app_event("auspice", "INFO", "Auspice directories initialized successfully")
    TRUE
    
  }, error = function(e) {
    error_info <- handle_auspice_error(e, "directory initialization")
    log_app_event("auspice", "ERROR", paste("Failed to initialize directories:", 
                                            error_info$technical_details))
    FALSE
  })
}

log_app_event("auspice", "INFO", "Auspice constants loaded")