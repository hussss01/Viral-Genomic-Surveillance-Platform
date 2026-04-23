# TABLE CONSTANTS
# Purpose: Module-specific constants and configuration
# Contains:
# - Display settings
# - Column priorities and widths
# - Formatting rules
# - State management

# ---- MODULE METADATA -----------------------------------------------------------
TABLE_MODULE <- list(
  name = "TABLE",
  version = "1.0.0"
)

# ---- TABLE DISPLAY CONFIGURATION -----------------------------------------------
TABLE_CONFIG <- list(
  default_page_length = 15,
  max_page_length = 100,
  min_page_length = 10,
  max_display_columns = 20,
  max_cell_length = 100  # Truncate long cell content
)

# ---- COLUMN DISPLAY PRIORITIES -------------------------------------------------
# Order of importance for column display
COLUMN_PRIORITY <- c(
  "accession", "date", "country", "virus", "serotype", "pubmed_id"
)

# ---- COLUMN WIDTH SPECIFICATIONS ------------------------------------------------
# Column widths in pixels
COLUMN_WIDTHS <- list(
  id = "100px",
  accession = "120px", 
  date = "90px",
  iso3c = "70px",
  pubmed_id = "100px",
  virus_type = "80px",
  continent = "100px",
  region = "100px"
)

# ---- COLUMN FORMATTING RULES ---------------------------------------------------
COLUMN_FORMATS <- list(
  center_align = c("id", "accession", "date", "iso3c", "virus_type", "pubmed_id"),
  truncate_content = c("isolate", "note"),
  link_columns = c("pubmed_id"),
  date_columns = c("date")
)

# ---- COLUMN NAME MAPPING -------------------------------------------------------
# Mapping of internal names to user-friendly display names
DISPLAY_NAME_MAP <- c(
  id = "ID",
  accession = "Accession", 
  pubmed_id = "PubMed ID",
  mol_type = "Molecule Type",
  date = "Collection Date",
  iso3c = "Country Code",
  region = "Region",
  continent = "Continent", 
  geo_loc_name = "Geographic Location",
  host = "Host Species",
  isolate = "Isolate/Strain",
  note = "Notes",
  virus_type = "Virus Type",
  year = "Year",
  month = "Month",
  lat = "Latitude",
  lon = "Longitude",
  matched_country = "Matched Country",
  match_method = "Coordinate Source"
)

# ---- COLUMN SYNONYM MAPPING ----------------------------------------------------
# Map various column name variants to canonical names
COLUMN_SYNONYMS <- list(
  accession = c("accession", "acc", "accession_number", "genbank_accession"),
  virus = c("virus", "virus_name", "virus_type"),
  serotype = c("serotype", "type", "viral_type"),
  date = c("date", "collection_date", "sample_date"),
  country = c("country", "country_code", "iso3", "iso3c"),
  pubmed_id = c("pubmed_id", "pmid", "publication_id")
)

# ---- HELPER FUNCTIONS ----------------------------------------------------------
#' Handle errors specific to table module
#' @param error Error object from tryCatch
#' @param operation Character, what operation was being performed
#' @param return_value Any, what to return on error
#' @return return_value parameter
handle_table_error <- function(error, operation, return_value = NULL) {
  if (exists("handle_app_error", envir = .GlobalEnv)) {
    handle_app_error(error, "table", operation)
  } else {
    log_app_event("table", "ERROR", 
                 paste("Error in", operation, ":", error$message))
  }
  return(return_value)
}

#' Safe escape index for DT
#' @param df Data frame
#' @param escape_cols Column specification for escaping
#' @return Escape specification for DT
safe_escape_idx <- function(df, escape_cols) {
  if (isTRUE(escape_cols) || identical(escape_cols, TRUE)) return(TRUE)
  if (identical(escape_cols, FALSE) || length(escape_cols) == 0) return(FALSE)
  keep <- intersect(names(df), escape_cols)
  if (length(keep) == 0) return(FALSE)
  match(keep, names(df))
}

# ---- TABLE STATE ENVIRONMENT ---------------------------------------------------
# Module-level state for performance and selection tracking
table_state_env <- new.env(parent = emptyenv())
table_state_env$render_count <- 0
table_state_env$last_render_time <- NA
table_state_env$selection_history <- list()
table_state_env$column_visibility <- list()

#' Initialize table performance metrics
init_table_metrics <- function() {
  table_state_env$render_count <- 0
  table_state_env$last_render_time <- Sys.time()
  table_state_env$selection_history <- list()
  table_state_env$column_visibility <- list()
  log_app_event("table", "DEBUG", "Table performance metrics initialized")
}

#' Record table rendering performance
#' @param render_time Numeric, time taken to render table
#' @param row_count Integer, number of rows rendered
record_table_performance <- function(render_time, row_count) {
  table_state_env$render_count <- table_state_env$render_count + 1
  table_state_env$last_render_time <- render_time
  
  log_app_event("table", "DEBUG", 
               paste("Table render", table_state_env$render_count, "completed:"), 
               paste(row_count, "rows in", round(render_time, 3), "seconds"))
}

#' Get render count
#' @return Integer, number of renders
get_render_count <- function() {
  table_state_env$render_count
}

#' Get selection history
#' @return List of selection records
get_selection_history <- function() {
  table_state_env$selection_history
}

log_app_event("table", "INFO", "Table constants loaded")