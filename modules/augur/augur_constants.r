# Purpose: Module-specific constants and configuration
# Contains:
# - Default paths
# - Augur command templates
# - Pipeline step configurations

AUGUR_CONSTANTS <- list(
  module_name = "AUGUR",
  module_version = "1.0.0",
  
  paths = list(
    workflow_dir = "workflow",
    runs_dir = "workflow/augur_results",
    logs_dir = "logs"
  ),
  
  auspice = list(
    local_url = "http://localhost:4000",
    local_port = 4000,
    dataset_stem = "tree"
  ),
  
  pipeline = list(
    min_sequences = 3,
    default_max_sequences = 100,
    align_timeout = 600,
    tree_timeout = 1800,
    refine_timeout = 1200,
    export_timeout = 600
  ),
  
  fasta = list(
    default_source = "data_in/seq_in.fasta",
    header_modes = c("pipe_first", "first_token", "raw_after_gt")
  )
)

log_app_event("augur", "INFO", "Augur constants loaded")