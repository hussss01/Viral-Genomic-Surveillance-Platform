# MAP CLUSTERING
# Purpose: Marker clustering logic and configuration
# Contains:
# - Clustering decision logic
# - Cluster options
# - Performance optimization

#' Determine if markers should be clustered
#' @param data Data frame with marker data
#' @param user_preference Logical, user's clustering preference
#' @return Logical, whether to use clustering
should_use_clustering <- function(data, user_preference = NULL) {
  if (is.null(data) || !nrow(data)) {
    return(FALSE)
  }
  
  n_markers <- nrow(data)
  
  # Force clustering for very large datasets
  if (n_markers > CLUSTERING_CONFIG$max_individual_markers) {
    log_app_event("map", "INFO", 
                 paste("Auto-enabling clustering for", n_markers, "markers"))
    return(TRUE)
  }
  
  # Use user preference if provided
  if (!is.null(user_preference)) {
    log_app_event("map", "DEBUG", 
                 paste("Using user clustering preference:", user_preference))
    return(user_preference)
  }
  
  # Auto-enable clustering for medium datasets
  auto_cluster <- n_markers > CLUSTERING_CONFIG$auto_cluster_threshold
  
  if (auto_cluster) {
    log_app_event("map", "INFO", 
                 paste("Auto-enabling clustering for", n_markers, "markers"))
  }
  
  return(auto_cluster)
}

#' Get clustering options for leaflet
#' @return List with cluster options
get_cluster_options <- function() {
  CLUSTERING_CONFIG$cluster_options
}

#' Add clustered markers to map
#' @param map_obj Leaflet map object
#' @param data Data frame with marker data
#' @return Updated map object with clustered markers
add_clustered_markers <- function(map_obj, data) {
  log_app_event("map", "DEBUG", 
               paste("Adding", nrow(data), "clustered markers"))
  
  # Create popups for all markers
  popups <- vapply(seq_len(nrow(data)), function(i) {
    create_marker_popup(data[i, ])
  }, FUN.VALUE = character(1))
  
  map_obj %>%
    leaflet::addMarkers(
      lng = ~lon,
      lat = ~lat,
      popup = popups,
      clusterOptions = leaflet::markerClusterOptions(
        spiderfyOnMaxZoom = CLUSTERING_CONFIG$cluster_options$spiderfyOnMaxZoom,
        showCoverageOnHover = CLUSTERING_CONFIG$cluster_options$showCoverageOnHover,
        zoomToBoundsOnClick = CLUSTERING_CONFIG$cluster_options$zoomToBoundsOnClick,
        maxClusterRadius = CLUSTERING_CONFIG$cluster_options$maxClusterRadius
      ),
      group = "Clustered Markers"
    )
}

log_app_event("map", "INFO", "Map clustering utilities loaded")