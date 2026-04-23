# MAP COLOR PALETTES
# Purpose: Color palette creation and management
# Contains:
# - Palette caching
# - Continuous palette generation
# - Categorical palette generation
# - Color assignment logic

#' Create color palette for map visualization
#' @param data Data frame with data to color
#' @param color_var Character, variable name to color by
#' @return Color palette function
create_map_color_palette <- function(data, color_var = "continent") {
  if (is.null(data) || !nrow(data) || !color_var %in% names(data)) {
    log_app_event("map", "WARN", 
                 paste("Cannot create color palette: missing data or variable", 
                       color_var))
    return(NULL)
  }
  
  # Check cache first
  cache_key <- paste(color_var, nrow(data), sep = "_")
  cached_palette <- map_state_env$cached_palettes[[cache_key]]
  
  if (!is.null(cached_palette)) {
    log_app_event("map", "DEBUG", 
                 paste("Using cached color palette for", color_var))
    return(cached_palette)
  }
  
  tryCatch({
    log_app_event("map", "DEBUG", 
                 paste("Creating color palette for variable:", color_var))
    
    # Handle continuous vs categorical variables
    if (is.numeric(data[[color_var]])) {
      palette <- create_continuous_palette(data, color_var)
    } else {
      palette <- create_categorical_palette(data, color_var)
    }
    
    # Cache the palette
    map_state_env$cached_palettes[[cache_key]] <- palette
    
    log_app_event("map", "INFO", 
                 paste("Color palette created and cached for", color_var))
    return(palette)
    
  }, error = function(e) {
    handle_map_error(e, "creating color palette")
    return(NULL)
  })
}

#' Create continuous color palette for numeric variables
#' @param data Data frame with data
#' @param color_var Character, numeric variable name
#' @return Leaflet color palette function
create_continuous_palette <- function(data, color_var) {
  values <- data[[color_var]]
  values <- values[!is.na(values)]
  
  if (length(values) == 0) {
    log_app_event("map", "WARN", 
                 paste("No valid values for continuous palette:", color_var))
    return(NULL)
  }
  
  # Choose palette based on data range
  palette_name <- if (color_var == "year") {
    COLOR_PALETTES$continuous$viridis
  } else {
    COLOR_PALETTES$continuous$plasma
  }
  
  leaflet::colorNumeric(
    palette = palette_name,
    domain = range(values),
    na.color = "#808080"
  )
}

#' Create categorical color palette for factor/character variables
#' @param data Data frame with data
#' @param color_var Character, categorical variable name
#' @return Leaflet color palette function
create_categorical_palette <- function(data, color_var) {
  unique_values <- unique(data[[color_var]])
  unique_values <- unique_values[!is.na(unique_values)]
  
  if (length(unique_values) == 0) {
    log_app_event("map", "WARN", 
                 paste("No valid values for categorical palette:", color_var))
    return(NULL)
  }
  
  # Choose color strategy based on number of categories
  n_categories <- length(unique_values)
  
  colors <- if (n_categories <= 3) {
    COLOR_PALETTES$categorical$small[1:n_categories]
  } else if (n_categories <= 8) {
    RColorBrewer::brewer.pal(min(8, n_categories), 
                             COLOR_PALETTES$categorical$medium)
  } else {
    grDevices::rainbow(n_categories)
  }
  
  log_app_event("map", "INFO", 
               paste("Created categorical palette with", n_categories, "categories"))
  
  leaflet::colorFactor(
    palette = colors,
    domain = unique_values,
    na.color = "#808080"
  )
}

#' Clear palette cache
clear_palette_cache <- function() {
  map_state_env$cached_palettes <- list()
  log_app_event("map", "DEBUG", "Palette cache cleared")
}

#' Get cached palette count
#' @return Integer, number of cached palettes
get_cached_palette_count <- function() {
  length(map_state_env$cached_palettes)
}

log_app_event("map", "INFO", "Map color utilities loaded")