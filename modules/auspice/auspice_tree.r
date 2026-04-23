# AUSPICE TREE GENERATION
# Purpose: Phylogenetic tree generation and manipulation
# Contains:
# - Tree structure creation
# - Distance calculations
# - Subsampling logic
# - Tree statistics

#' Generate phylogenetic tree for Auspice
#' @param metadata Data frame with Auspice metadata
#' @param tree_method Method for tree construction
#' @return Auspice JSON structure
generate_auspice_tree <- function(metadata, tree_method = "sample") {
  tryCatch({
    if (is.null(metadata) || nrow(metadata) == 0) {
      log_app_event("auspice", "WARN", "No metadata available for tree generation")
      return(NULL)
    }
    
    n_sequences <- nrow(metadata)
    log_app_event("auspice", "INFO", 
                  paste("Generating phylogenetic tree for", n_sequences, "sequences"))
    
    # Check minimum sequences
    if (n_sequences < AUSPICE_CONSTANTS$data_limits$min_sequences_for_tree) {
      log_app_event("auspice", "WARN", 
                    paste("Insufficient sequences for tree construction (minimum:", 
                          AUSPICE_CONSTANTS$data_limits$min_sequences_for_tree, ")"))
      return(NULL)
    }
    
    # Check maximum and subsample if needed
    if (n_sequences > AUSPICE_CONSTANTS$data_limits$max_sequences_for_tree) {
      if (AUSPICE_CONSTANTS$data_limits$auto_subsample) {
        log_app_event("auspice", "INFO", 
                      paste("Subsampling from", n_sequences, "to", 
                            AUSPICE_CONSTANTS$data_limits$max_sequences_for_tree, "sequences"))
        metadata <- subsample_sequences(metadata, 
                                        AUSPICE_CONSTANTS$data_limits$max_sequences_for_tree)
        n_sequences <- nrow(metadata)
      } else {
        log_app_event("auspice", "ERROR", "Too many sequences for tree construction")
        return(NULL)
      }
    }
    
    # Generate tree structure
    tree_structure <- generate_sample_tree_structure(metadata)
    
    if (is.null(tree_structure)) {
      log_app_event("auspice", "ERROR", "Tree structure generation failed")
      return(NULL)
    }
    
    # Build Auspice JSON
    auspice_json <- list(
      version = "v2",
      meta = create_auspice_meta(metadata),
      tree = tree_structure,
      annotations = create_auspice_annotations(metadata)
    )
    
    # Add geographic resolutions if coordinates available
    if (any(!is.na(metadata$latitude) & !is.na(metadata$longitude))) {
      auspice_json$geo_resolutions <- create_geo_resolutions(metadata)
    }
    
    # Validate
    validation_result <- validate_auspice_json(auspice_json)
    if (!validation_result$valid) {
      log_app_event("auspice", "ERROR", 
                    paste("Auspice JSON validation failed:", validation_result$message))
      return(NULL)
    }
    
    log_app_event("auspice", "INFO", "Phylogenetic tree generated successfully")
    
    # Add metadata attributes
    attr(auspice_json, "generation_time") <- Sys.time()
    attr(auspice_json, "method") <- tree_method
    attr(auspice_json, "sequence_count") <- n_sequences
    
    auspice_json
    
  }, error = function(e) {
    error_info <- handle_auspice_error(e, "tree generation")
    log_app_event("auspice", "ERROR", 
                  paste("Tree generation failed:", error_info$technical_details))
    NULL
  })
}

#' Generate sample tree structure
#' @param metadata Data frame with metadata
#' @return Tree structure list
generate_sample_tree_structure <- function(metadata) {
  n_samples <- nrow(metadata)
  
  # Create terminal nodes for each sequence
  terminal_nodes <- lapply(seq_len(n_samples), function(i) {
    create_terminal_node(metadata[i, ], i)
  })
  
  # Build hierarchical structure
  if (n_samples <= 3) {
    # Simple star tree for few sequences
    root_node <- list(
      name = "ROOT",
      branch_length = 0,
      children = terminal_nodes
    )
  } else {
    # Hierarchical tree
    root_node <- create_hierarchical_tree(terminal_nodes, metadata)
  }
  
  root_node
}

#' Safe getter for row elements
#' @param row Single row data frame
#' @param nm Column name
#' @return Value or NA
.safeget <- function(row, nm) {
  val <- row[[nm]]
  if (is.null(val) || (is.atomic(val) && length(val) == 0)) return(NA)
  val
}

#' Create terminal node for tree
#' @param metadata_row Single row of metadata
#' @param index Row index
#' @return Terminal node list
create_terminal_node <- function(metadata_row, index) {
  dec <- .safeget(metadata_row, "decimal_date")
  branch_length <- generate_branch_length(dec)
  
  list(
    name = metadata_row$strain,
    branch_length = branch_length,
    node_attrs = create_node_attributes(metadata_row)
  )
}

#' Create node attributes
#' @param metadata_row Single row of metadata
#' @return Node attributes list
create_node_attributes <- function(metadata_row) {
  attrs <- list()

  # Helper to add attribute if valid
  add_attr <- function(key, nm, unknown = "Unknown") {
    v <- .safeget(metadata_row, nm)
    if (!is.na(v) && (!is.character(v) || v != unknown)) {
      attrs[[key]] <<- list(value = v)
    }
  }

  add_attr("country",   "country")
  add_attr("region",    "region")
  add_attr("continent", "continent")
  add_attr("year",      "year")
  
  if (!is.na(.safeget(metadata_row, "decimal_date"))) {
    attrs$num_date <- list(value = .safeget(metadata_row, "decimal_date"))
  }
  
  add_attr("host",       "host")
  add_attr("virus_type", "virus_type")

  dq <- .safeget(metadata_row, "data_quality")
  if (!is.na(dq)) attrs$data_quality <- list(value = dq)

  lat <- .safeget(metadata_row, "latitude")
  lon <- .safeget(metadata_row, "longitude")
  if (!is.na(lat) && !is.na(lon)) {
    attrs$coordinates <- list(value = list(lat = lat, lng = lon))
  }
  
  attrs
}

#' Generate branch length based on date
#' @param decimal_date Decimal year value
#' @return Numeric branch length
generate_branch_length <- function(decimal_date) {
  if (is.null(decimal_date) || length(decimal_date) == 0 || 
      !is.numeric(decimal_date) || is.na(decimal_date)) {
    return(runif(1, 0.001, 0.01))
  }
  
  current_year <- as.numeric(format(Sys.Date(), "%Y"))
  years_ago <- current_year - decimal_date
  evolutionary_rate <- 1e-3
  base_length <- years_ago * evolutionary_rate
  variation <- runif(1, 0.5, 1.5)
  
  max(base_length * variation, 0.0001)
}

#' Create hierarchical tree structure
#' @param terminal_nodes List of terminal nodes
#' @param metadata Data frame with metadata
#' @return Root node with hierarchical structure
create_hierarchical_tree <- function(terminal_nodes, metadata) {
  # Group by region
  groups <- split(seq_along(terminal_nodes), metadata$region)
  
  # Fallback to host if region doesn't provide grouping
  if (length(groups) <= 1) {
    groups <- split(seq_along(terminal_nodes), metadata$host)
  }
  
  if (length(groups) > 1) {
    # Create intermediate nodes for groups
    group_nodes <- lapply(names(groups), function(group_name) {
      group_indices <- groups[[group_name]]
      group_terminals <- terminal_nodes[group_indices]
      
      if (length(group_terminals) == 1) {
        group_terminals[[1]]
      } else {
        list(
          name = paste0("NODE_", group_name),
          branch_length = runif(1, 0.005, 0.02),
          children = group_terminals
        )
      }
    })
    
    list(
      name = "ROOT",
      branch_length = 0,
      children = group_nodes
    )
  } else {
    # Flat structure
    list(
      name = "ROOT", 
      branch_length = 0,
      children = terminal_nodes
    )
  }
}

#' Create Auspice meta information
#' @param metadata Data frame with metadata
#' @return Meta information list
create_auspice_meta <- function(metadata) {
  available_colorings <- determine_available_colorings(metadata)
  
  list(
    title = "FMDV Outbreak Phylogenetic Analysis",
    updated = format(Sys.time(), "%Y-%m-%d"),
    build_url = "https://github.com/outbreak-analysis/fmdv-phylogenetics",
    maintainer = list(
      name = "Outbreak Research Team",
      url = "https://outbreak-database.org"
    ),
    data_provenance = list(
      list(name = "GenBank", url = "https://www.ncbi.nlm.nih.gov/genbank/"),
      list(name = "Outbreak Sequence Database", url = "https://outbreak-database.org")
    ),
    colorings = available_colorings,
    filters = names(available_colorings),
    display_defaults = list(
      map_triplicate = TRUE,
      color_by = AUSPICE_CONSTANTS$defaults$default_color_by,
      geo_resolution = "country",
      distance_measure = "num_date",
      layout = AUSPICE_CONSTANTS$defaults$default_layout
    ),
    panels = c("tree", "map", "entropy")
  )
}

#' Determine available colorings from data
#' @param metadata Data frame with metadata
#' @return List of coloring configurations
determine_available_colorings <- function(metadata) {
  colorings <- list()
  standard_vars <- c("country", "region", "continent", "host", "virus_type", "year")
  
  for (var in standard_vars) {
    if (var %in% names(metadata)) {
      unique_values <- unique(stats::na.omit(metadata[[var]]))
      if (length(unique_values) > 1 && length(unique_values) <= 50) {
        colorings[[var]] <- list(
          key = var,
          title = tools::toTitleCase(gsub("_", " ", var)),
          type = if (var == "year") "continuous" else "categorical"
        )
      }
    }
  }
  
  if ("data_quality" %in% names(metadata)) {
    colorings$data_quality <- list(
      key = "data_quality",
      title = "Data Quality",
      type = "categorical"
    )
  }
  
  colorings
}

#' Create geographic resolutions for map
#' @param metadata Data frame with metadata
#' @return Geographic resolutions list
create_geo_resolutions <- function(metadata) {
  geo_resolutions <- list()
  
  countries_with_coords <- metadata[!is.na(metadata$latitude) & 
                                    !is.na(metadata$longitude), ]
  
  if (nrow(countries_with_coords) > 0) {
    country_coords <- aggregate(
      cbind(latitude, longitude) ~ country,
      data = countries_with_coords,
      FUN = mean,
      na.rm = TRUE
    )
    
    country_demes <- lapply(seq_len(nrow(country_coords)), function(i) {
      list(
        name = country_coords$country[i],
        latitude = round(country_coords$latitude[i], 4),
        longitude = round(country_coords$longitude[i], 4)
      )
    })
    
    geo_resolutions$country <- list(
      key = "country",
      demes = country_demes
    )
  }
  
  geo_resolutions
}

#' Create annotations for tree
#' @param metadata Data frame with metadata
#' @return Annotations list
create_auspice_annotations <- function(metadata) {
  annotations <- list()
  
  # Temporal range
  if (!all(is.na(metadata$year))) {
    year_range <- range(metadata$year, na.rm = TRUE)
    annotations$temporal_range <- list(
      start = year_range[1],
      end = year_range[2],
      span = year_range[2] - year_range[1]
    )
  }
  
  # Geographic diversity
  unique_countries <- length(unique(stats::na.omit(metadata$country)))
  annotations$geographic_diversity <- list(
    countries = unique_countries,
    continents = length(unique(stats::na.omit(metadata$continent)))
  )
  
  # Host diversity
  unique_hosts <- length(unique(metadata$host[metadata$host != "Unknown"]))
  annotations$host_diversity <- list(
    total_hosts = unique_hosts,
    most_common = names(sort(table(metadata$host), decreasing = TRUE))[1]
  )
  
  # Data quality summary
  if ("data_quality" %in% names(metadata)) {
    quality_summary <- table(metadata$data_quality)
    annotations$data_quality_summary <- as.list(quality_summary)
  }
  
  annotations
}

#' Validate Auspice JSON structure
#' @param auspice_json Auspice JSON object
#' @return List with validation result
validate_auspice_json <- function(auspice_json) {
  tryCatch({
    required_fields <- c("version", "meta", "tree")
    missing_fields <- setdiff(required_fields, names(auspice_json))
    
    if (length(missing_fields) > 0) {
      return(list(
        valid = FALSE,
        message = paste("Missing required fields:", paste(missing_fields, collapse = ", "))
      ))
    }
    
    if (!auspice_json$version %in% c("v1", "v2")) {
      return(list(
        valid = FALSE,
        message = "Invalid Auspice version. Must be 'v1' or 'v2'"
      ))
    }
    
    if (is.null(auspice_json$tree$name)) {
      return(list(
        valid = FALSE,
        message = "Tree must have a root node with a name"
      ))
    }
    
    tree_names <- extract_tree_names(auspice_json$tree)
    if (any(duplicated(tree_names))) {
      return(list(
        valid = FALSE,
        message = "Duplicate node names detected in tree"
      ))
    }
    
    list(valid = TRUE, message = "Validation successful")
    
  }, error = function(e) {
    list(
      valid = FALSE,
      message = paste("Validation error:", e$message)
    )
  })
}

#' Extract all node names from tree
#' @param node Tree node
#' @return Character vector of all node names
extract_tree_names <- function(node) {
  names <- character(0)
  
  if (!is.null(node$name)) {
    names <- c(names, node$name)
  }
  
  if (!is.null(node$children)) {
    for (child in node$children) {
      names <- c(names, extract_tree_names(child))
    }
  }
  
  names
}

#' Calculate phylogenetic diversity metrics
#' @param metadata Data frame with metadata
#' @return List of diversity metrics
calculate_phylo_diversity <- function(metadata) {
  tryCatch({
    if (is.null(metadata) || nrow(metadata) == 0) {
      return(list(
        temporal_diversity = NA,
        geographic_diversity = NA,
        host_diversity = NA,
        overall_diversity = NA
      ))
    }
    
    # Temporal diversity (coefficient of variation)
    temporal_diversity <- if ("year" %in% names(metadata) && !all(is.na(metadata$year))) {
      years <- stats::na.omit(metadata$year)
      if (length(unique(years)) > 1) {
        sd(years) / mean(years)
      } else {
        0
      }
    } else {
      NA
    }
    
    # Geographic diversity (proportion of unique countries)
    geographic_diversity <- if ("country" %in% names(metadata)) {
      countries <- stats::na.omit(metadata$country)
      if (length(countries) > 0) {
        length(unique(countries)) / length(countries)
      } else {
        NA
      }
    } else {
      NA
    }
    
    # Host diversity (Shannon entropy)
    host_diversity <- if ("host" %in% names(metadata)) {
      hosts <- metadata$host[metadata$host != "Unknown"]
      if (length(hosts) > 0) {
        host_counts <- table(hosts)
        host_props <- host_counts / sum(host_counts)
        -sum(host_props * log(host_props))
      } else {
        NA
      }
    } else {
      NA
    }
    
    # Overall diversity (mean of metrics)
    diversity_metrics <- c(temporal_diversity, geographic_diversity, host_diversity)
    overall_diversity <- if (any(!is.na(diversity_metrics))) {
      mean(diversity_metrics, na.rm = TRUE)
    } else {
      NA
    }
    
    list(
      temporal_diversity = temporal_diversity,
      geographic_diversity = geographic_diversity,
      host_diversity = host_diversity,
      overall_diversity = overall_diversity
    )
    
  }, error = function(e) {
    log_app_event("auspice", "WARN", paste("Diversity calculation failed:", e$message))
    list(
      temporal_diversity = NA,
      geographic_diversity = NA,
      host_diversity = NA,
      overall_diversity = NA
    )
  })
}

#' Export tree in Nexus format
#' @param tree_data Tree structure
#' @param metadata Data frame with metadata
#' @param filename Output file path
#' @return Logical, TRUE if successful
export_nexus_tree <- function(tree_data, metadata, filename) {
  tryCatch({
    if (is.null(tree_data) || is.null(metadata)) {
      log_app_event("auspice", "WARN", 
                    "No tree data or metadata available for Nexus export")
      return(FALSE)
    }
    
    log_app_event("auspice", "INFO", 
                  paste("Exporting tree to Nexus format:", filename))
    
    strain_names <- metadata$strain
    n_taxa <- length(strain_names)
    
    nexus_content <- c(
      "#NEXUS",
      "",
      "BEGIN TAXA;",
      paste0("    DIMENSIONS NTAX=", n_taxa, ";"),
      "    TAXLABELS",
      paste0("        ", strain_names),
      "    ;",
      "END;",
      "",
      "BEGIN TREES;",
      "    TREE phylogeny = [&R] " %+% convert_to_newick(tree_data) %+% ";",
      "END;",
      "",
      paste0("[Generated by Outbreak Sequence Database on ", Sys.time(), "]")
    )
    
    writeLines(nexus_content, filename)
    
    log_app_event("auspice", "INFO", "Nexus export completed successfully")
    TRUE
    
  }, error = function(e) {
    error_info <- handle_auspice_error(e, "Nexus export")
    log_app_event("auspice", "ERROR", 
                  paste("Nexus export failed:", error_info$technical_details))
    FALSE
  })
}

#' Convert tree to Newick format
#' @param node Tree node
#' @return Character, Newick string
convert_to_newick <- function(node) {
  if (is.null(node$children) || length(node$children) == 0) {
    # Terminal node
    paste0(node$name, ":", node$branch_length %||% 0)
  } else {
    # Internal node
    child_strings <- sapply(node$children, convert_to_newick)
    children_part <- paste0("(", paste(child_strings, collapse = ","), ")")
    
    if (!is.null(node$name) && node$name != "ROOT") {
      paste0(children_part, node$name, ":", node$branch_length %||% 0)
    } else {
      paste0(children_part, ":", node$branch_length %||% 0)
    }
  }
}

log_app_event("auspice", "INFO", "Auspice tree utilities loaded")