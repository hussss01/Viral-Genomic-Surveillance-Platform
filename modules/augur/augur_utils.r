# Purpose: File I/O and data manipulation utilities
# Contains:
# - FASTA reading/writing/subsetting
# - Metadata file creation
# - Directory management
# - ID normalization


# AUGUR UTILITIES
# File I/O, directory management, and helper functions

# Null-or-NA coalescing operator (alias for consistency)
`%coalesce%` <- function(x, y) {
  if (is.null(x)) return(y)
  if (is.atomic(x) && length(x) == 1 && is.na(x)) return(y)
  x
}

#' Ensure directory exists
#' @param path Character, directory path
#' @return Normalized path
ensure_dir <- function(path) {
  if (!dir.exists(path)) {
    dir.create(path, recursive = TRUE, showWarnings = FALSE)
  }
  normalizePath(path, mustWork = FALSE)
}

#' Generate timestamp-based ID
#' @return Character, timestamp in format YYYYMMDD-HHMMSS
timestamp_id <- function() {
  format(Sys.time(), "%Y%m%d-%H%M%S")
}

#' Check if Augur is installed
#' @return List with installed status and version message
augur_check <- function() {
  tryCatch({
    res <- processx::run("augur", "--version", error_on_status = FALSE)
    msg <- trimws((res$stdout %coalesce% res$stderr) %coalesce% "")
    
    list(
      installed = (res$status == 0),
      message = msg
    )
  }, error = function(e) {
    list(
      installed = FALSE,
      message = paste("Error checking Augur:", e$message)
    )
  })
}

#' Write FASTA file from data frame
#' @param df Data frame with sequences
#' @param fasta_path Output file path
#' @param seq_col Column name for sequences
#' @param id_col Column name for sequence IDs
#' @return Path to written file
write_fasta_from_df <- function(df, fasta_path, 
                                seq_col = "Sequence", 
                                id_col = "strain") {
  # Validate columns exist
  if (!all(c(seq_col, id_col) %in% names(df))) {
    stop(sprintf("Expected columns '%s' and '%s' not present", seq_col, id_col))
  }
  
  # Create FASTA lines (header + sequence pairs)
  lines <- unlist(lapply(seq_len(nrow(df)), function(i) {
    c(paste0(">", df[[id_col]][i]), df[[seq_col]][i])
  }))
  
  writeLines(lines, fasta_path)
  log_app_event("augur", "DEBUG", paste("Wrote", nrow(df), "sequences to", basename(fasta_path)))
  
  fasta_path
}

#' Write metadata TSV file
#' @param df Data frame with metadata
#' @param meta_path Output file path
#' @return Path to written file
write_metadata_tsv <- function(df, meta_path) {
  # Validate strain column
  if (!"strain" %in% names(df)) {
    stop("write_metadata_tsv: missing 'strain' column")
  }
  df$strain <- as.character(df$strain)
  
  # Format dates as ISO standard
  d <- df[["date"]]
  if (!inherits(d, "Date")) {
    d <- suppressWarnings(lubridate::ymd(d, quiet = TRUE))
  }
  df$date <- ifelse(is.na(d), "", format(d, "%Y-%m-%d"))
  
  # Select relevant columns
  wanted <- c("strain", "date", "country", "region", "serotype", 
              "host", "virus", "pubmed_id")
  wanted <- intersect(wanted, names(df))
  meta <- df[, wanted, drop = FALSE]
  
  write.table(meta, meta_path, sep = "\t", row.names = FALSE, 
              quote = FALSE, na = "")
  
  log_app_event("augur", "DEBUG", paste("Wrote metadata for", nrow(meta), 
                                        "sequences to", basename(meta_path)))
  
  meta_path
}

#' Subset FASTA by sequence IDs
#' @param fasta_in Input FASTA file path
#' @param ids Character vector of IDs to keep
#' @param out_fasta Output FASTA file path
#' @param header_mode How to parse FASTA headers
#' @return Path to output file
subset_fasta_by_ids <- function(fasta_in, ids, out_fasta,
                                header_mode = c("first_token", "pipe_first", "raw_after_gt")) {
  header_mode <- match.arg(header_mode)
  
  if (!file.exists(fasta_in)) {
    stop(paste("Input FASTA not found:", fasta_in))
  }
  
  # Clean and validate IDs
  ids <- unique(ids[!is.na(ids) & nzchar(ids)])
  if (length(ids) == 0L) {
    stop("No IDs provided for FASTA subset")
  }
  
  # Function to normalize header based on mode
  normalize_id <- function(h) {
    h <- sub("^>\\s*", "", h)  # Remove leading '>'
    
    tok <- switch(header_mode,
      first_token = sub("\\s.*$", "", h),      # Split on whitespace
      pipe_first  = sub("\\|.*$", "", h),      # Split on pipe
      raw_after_gt = h                          # Use entire header
    )
    
    # Additional cleanup: remove trailing pipes
    sub("\\|.*$", "", tok)
  }
  
  # Open files
  cin  <- file(fasta_in, "r")
  on.exit(close(cin), add = TRUE)
  cout <- file(out_fasta, "w")
  on.exit(close(cout), add = TRUE)
  
  keep <- FALSE
  wrote_headers <- 0L
  
  # Process line by line
  repeat {
    ln <- readLines(cin, n = 1L, warn = FALSE)
    if (!length(ln)) break
    line <- ln[[1]]
    
    if (startsWith(line, ">")) {
      # Header line - check if ID matches
      acc <- normalize_id(line)
      keep <- isTRUE(acc %in% ids)
      
      if (keep) {
        writeLines(line, cout)
        wrote_headers <- wrote_headers + 1L
      }
    } else if (isTRUE(keep)) {
      # Sequence line - write if we're keeping this sequence
      writeLines(line, cout)
    }
  }
  
  if (wrote_headers == 0L) {
    stop("No matching sequences were written; check accession tokens vs FASTA headers")
  }
  
  log_app_event("augur", "DEBUG", paste("Subset", wrote_headers, "sequences from", 
                                        basename(fasta_in)))
  
  normalizePath(out_fasta, mustWork = FALSE)
}

#' Get FASTA source path
#' @return Character, path to FASTA file
get_fasta_source <- function() {
  path <- getOption("fmd.fasta_source", 
                   default = AUGUR_CONSTANTS$fasta$default_source)
  
  if (!file.exists(path)) {
    log_app_event("augur", "ERROR", paste("FASTA source not found:", path))
    return(NULL)
  }
  
  path
}

log_app_event("augur", "INFO", "Augur utilities loaded")