# AUGUR PIPELINE EXECUTION
# Purpose: Execute Augur CLI commands and manage pipeline
# Contains:
# - Pipeline workflow orchestration
# - Augur command execution (align, tree, refine, export)
# - Progress tracking
# - Error handling for pipeline steps

#' Execute complete Augur pipeline
#' @param df Data frame with selected sequences
#' @param run_dir Directory for this pipeline run
#' @param log_callback Function to append log messages
#' @return List with success status and export directory
run_augur_pipeline <- function(df, run_dir, log_callback = function(...) {}) {
  
  # Setup directories
  auspice_dir <- file.path(run_dir, "auspice")
  ensure_dir(auspice_dir)
  
  # Define file paths
  fasta_file <- file.path(run_dir, "sequences.fasta")
  meta_file <- file.path(run_dir, "metadata.tsv")
  aligned <- file.path(run_dir, "aligned.fasta")
  tree_raw <- file.path(run_dir, "tree_raw.nwk")
  tree_nwk <- file.path(run_dir, "tree.nwk")
  bl_json <- file.path(run_dir, "branch_lengths.json")
  auspice_json <- file.path(auspice_dir, "tree.json")
  
  # Step 1: Prepare FASTA file
  log_callback("Preparing FASTA file...")
  fasta_result <- prepare_fasta_file(df, fasta_file, log_callback)
  if (!fasta_result$success) {
    return(list(success = FALSE, error = fasta_result$error))
  }
  
  # Step 2: Write metadata
  log_callback("Writing metadata...")
  tryCatch({
    write_metadata_tsv(df, meta_file)
    log_callback("✓ Metadata written")
  }, error = function(e) {
    return(list(success = FALSE, error = paste("Metadata write failed:", e$message)))
  })
  
  # Step 3: Align sequences
  log_callback("Aligning sequences...")
  align_result <- augur_align(fasta_file, aligned, log_callback)
  if (!align_result$success) {
    return(list(success = FALSE, error = align_result$error))
  }
  
  # Step 4: Build tree
  log_callback("Building phylogenetic tree...")
  tree_result <- augur_tree(aligned, tree_raw, log_callback)
  if (!tree_result$success) {
    return(list(success = FALSE, error = tree_result$error))
  }
  
  # Step 5: Refine tree
  log_callback("Refining tree...")
  refine_result <- augur_refine(tree_raw, aligned, meta_file, 
                                 tree_nwk, bl_json, log_callback)
  if (!refine_result$success) {
    return(list(success = FALSE, error = refine_result$error))
  }
  
  # Step 6: Export for Auspice
  log_callback("Exporting for Auspice...")
  export_result <- augur_export(tree_nwk, meta_file, bl_json, 
                                auspice_json, log_callback)
  if (!export_result$success) {
    return(list(success = FALSE, error = export_result$error))
  }
  
  log_callback("✓ Pipeline completed successfully!")
  
  list(
    success = TRUE,
    export_dir = auspice_dir,
    files = list(
      tree = tree_nwk,
      auspice_json = auspice_json,
      metadata = meta_file
    )
  )
}

#' Prepare FASTA file from data frame or by subsetting
#' @param df Data frame with sequences
#' @param fasta_file Output path
#' @param log_callback Logging function
#' @return List with success status
prepare_fasta_file <- function(df, fasta_file, log_callback) {
  
  # Check if data frame has sequences
  if ("Sequence" %in% names(df) && all(nzchar(df$Sequence))) {
    tryCatch({
      write_fasta_from_df(df, fasta_file, seq_col = "Sequence", id_col = "strain")
      log_callback("✓ FASTA written from data frame")
      return(list(success = TRUE))
    }, error = function(e) {
      return(list(success = FALSE, error = paste("FASTA write failed:", e$message)))
    })
  }
  
  # Fallback: subset from source FASTA
  fasta_source <- get_fasta_source()
  if (is.null(fasta_source)) {
    return(list(success = FALSE, error = "FASTA source not found"))
  }
  
  if (!"strain" %in% names(df)) {
    return(list(success = FALSE, error = "Missing 'strain' column for FASTA subsetting"))
  }
  
  # Try different header parsing modes
  for (mode in AUGUR_CONSTANTS$fasta$header_modes) {
    result <- tryCatch({
      subset_fasta_by_ids(fasta_source, df$strain, fasta_file, header_mode = mode)
      log_callback(paste0("✓ FASTA subset using '", mode, "' mode"))
      list(success = TRUE)
    }, error = function(e) {
      list(success = FALSE, error = e$message)
    })
    
    if (result$success) return(result)
  }
  
  list(success = FALSE, error = "All FASTA subsetting modes failed")
}

#' Run augur align
#' @param input_fasta Input sequences
#' @param output_fasta Output aligned sequences
#' @param log_callback Logging function
#' @return List with success status
augur_align <- function(input_fasta, output_fasta, log_callback) {
  res <- processx::run(
    "augur",
    c("align", "--sequences", input_fasta, 
      "--output", output_fasta, "--fill-gaps"),
    error_on_status = FALSE,
    timeout = AUGUR_CONSTANTS$pipeline$align_timeout
  )
  
  if (res$status != 0) {
    error_msg <- paste("Alignment failed:", res$stderr)
    log_callback(error_msg)
    return(list(success = FALSE, error = error_msg))
  }
  
  log_callback("✓ Alignment complete")
  list(success = TRUE)
}

#' Run augur tree
#' @param alignment Aligned sequences
#' @param output_tree Output tree file
#' @param log_callback Logging function
#' @return List with success status
augur_tree <- function(alignment, output_tree, log_callback) {
  
  # Detect available tree builder
  method <- if (nzchar(Sys.which("fasttree"))) {
    "fasttree"
  } else if (nzchar(Sys.which("iqtree"))) {
    "iqtree"
  } else {
    ""
  }
  
  if (!nzchar(method)) {
    error_msg <- paste(
      "Tree building failed: neither FastTree nor IQ-TREE available.",
      "Install one of:",
      "  - FastTree: apt-get install fasttree",
      "  - IQ-TREE: conda install -c bioconda iqtree",
      sep = "\n"
    )
    log_callback(error_msg)
    return(list(success = FALSE, error = error_msg))
  }
  
  log_callback(paste("Building tree with", method))
  
  res <- processx::run(
    "augur",
    c("tree", "--alignment", alignment, 
      "--output", output_tree, "--method", method),
    error_on_status = FALSE,
    timeout = AUGUR_CONSTANTS$pipeline$tree_timeout
  )
  
  if (res$status != 0) {
    error_msg <- paste("Tree building failed:", res$stderr)
    log_callback(error_msg)
    return(list(success = FALSE, error = error_msg))
  }
  
  log_callback(paste0("✓ Tree built with ", method))
  list(success = TRUE, method = method)
}

#' Run augur refine
#' @param tree_raw Raw tree
#' @param alignment Alignment file
#' @param metadata Metadata file
#' @param output_tree Output refined tree
#' @param output_node_data Output node data
#' @param log_callback Logging function
#' @return List with success status
augur_refine <- function(tree_raw, alignment, metadata, 
                         output_tree, output_node_data, log_callback) {
  res <- processx::run(
    "augur",
    c("refine", 
      "--tree", tree_raw, 
      "--alignment", alignment, 
      "--metadata", metadata,
      "--output-tree", output_tree, 
      "--output-node-data", output_node_data, 
      "--divergence-units", "mutations"),
    error_on_status = FALSE,
    timeout = AUGUR_CONSTANTS$pipeline$refine_timeout
  )
  
  if (res$status != 0) {
    error_msg <- paste("Tree refinement failed:", res$stderr)
    log_callback(error_msg)
    return(list(success = FALSE, error = error_msg))
  }
  
  log_callback("✓ Tree refinement complete")
  list(success = TRUE)
}

#' Run augur export
#' @param tree Tree file
#' @param metadata Metadata file
#' @param node_data Node data file
#' @param output_json Output Auspice JSON
#' @param log_callback Logging function
#' @return List with success status
augur_export <- function(tree, metadata, node_data, output_json, log_callback) {
  res <- processx::run(
    "augur",
    c("export", "v2",
      "--tree", tree,
      "--metadata", metadata,
      "--node-data", node_data,
      "--output", output_json,
      "--color-by-metadata", "country", "serotype", "virus", "date"),
    error_on_status = FALSE,
    timeout = AUGUR_CONSTANTS$pipeline$export_timeout
  )
  if (res$status != 0) {
    error_msg <- paste("Export failed:", res$stderr)
    log_callback(error_msg)
    return(list(success = FALSE, error = error_msg))
  }
  log_callback("✓ Export complete")
  list(success = TRUE)
}

log_app_event("augur", "INFO", "Augur pipeline utilities loaded")