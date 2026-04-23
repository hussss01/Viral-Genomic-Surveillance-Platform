# DEBUG METRICS
# Purpose: Performance monitoring and system diagnostics
# Contains:
# - Performance metric tracking
# - Memory usage monitoring
# - System information collection
# - Performance assessment

#' Initialize performance metrics reactive values
#' @return reactiveValues object with performance metrics
init_performance_metrics <- function() {
  reactiveValues(
    # Timing metrics (seconds)
    data_load_time = 0,
    coord_match_time = 0,
    table_render_time = 0,
    map_render_time = 0,
    ui_render_time = 0,
    
    # Memory metrics (MB)
    memory_usage = 0,
    memory_peak = 0,
    memory_baseline = 0,
    
    # System metrics
    cpu_usage = 0,
    session_count = 1,
    last_gc_time = Sys.time(),
    
    # Reactive metrics
    reactive_fire_count = 0,
    reactive_error_count = 0,
    
    # Update tracking
    last_update = Sys.time(),
    update_count = 0,
    
    # Performance status
    overall_status = "good",
    bottlenecks = character(0)
  )
}

#' Get current memory usage
#' @return Numeric, memory usage in MB or NA
get_memory_usage <- function() {
  tryCatch({
    if (requireNamespace("pryr", quietly = TRUE)) {
      round(as.numeric(pryr::mem_used()) / 1024^2, 1)
    } else {
      # Fallback using gc()
      gc_info <- gc(verbose = FALSE)
      round(sum(gc_info[, "(Mb)"]), 1)
    }
  }, error = function(e) {
    log_app_event("debug", "WARN", 
                 paste("Memory usage calculation failed:", e$message))
    NA_real_
  })
}

#' Assess performance status based on metrics
#' @param metrics List or reactiveValues with performance metrics
#' @return List with status and issues
assess_performance_status <- function(metrics) {
  tryCatch({
    issues <- character(0)
    status <- "excellent"
    
    # Check memory usage
    if (!is.na(metrics$memory_usage)) {
      if (metrics$memory_usage > MEMORY_THRESHOLDS$critical) {
        issues <- c(issues, "Critical memory usage")
        status <- "poor"
      } else if (metrics$memory_usage > MEMORY_THRESHOLDS$high) {
        issues <- c(issues, "High memory usage")
        if (status == "excellent") status <- "acceptable"
      }
    }
    
    # Check render times (convert to milliseconds)
    render_times <- c(
      metrics$data_load_time,
      metrics$table_render_time,
      metrics$map_render_time,
      metrics$ui_render_time
    )
    
    max_render_time <- max(render_times * 1000, na.rm = TRUE)
    
    if (is.finite(max_render_time)) {
      if (max_render_time > PERFORMANCE_THRESHOLDS$poor) {
        issues <- c(issues, "Slow render times")
        status <- "poor"
      } else if (max_render_time > PERFORMANCE_THRESHOLDS$acceptable) {
        issues <- c(issues, "Moderate render times")
        if (status %in% c("excellent", "good")) status <- "acceptable"
      }
    }
    
    # Check error count
    if (metrics$reactive_error_count > 5) {
      issues <- c(issues, "Multiple reactive errors")
      status <- "poor"
    }
    
    list(status = status, issues = issues)
    
  }, error = function(e) {
    log_app_event("debug", "ERROR", 
                 paste("Performance assessment failed:", e$message))
    list(status = "unknown", issues = "Assessment failed")
  })
}

#' Get memory status description
#' @param memory_mb Numeric, memory usage in MB
#' @return Character, status description
get_memory_status <- function(memory_mb) {
  if (is.na(memory_mb)) {
    return("Unknown")
  } else if (memory_mb < MEMORY_THRESHOLDS$low) {
    return("Low")
  } else if (memory_mb < MEMORY_THRESHOLDS$medium) {
    return("Normal")
  } else if (memory_mb < MEMORY_THRESHOLDS$high) {
    return("High")
  } else {
    return("Critical")
  }
}

#' Get comprehensive system information
#' @return List with system details
get_system_info <- function() {
  tryCatch({
    # R environment
    r_info <- list(
      version = R.version.string,
      platform = R.version$platform,
      arch = R.version$arch,
      os = R.version$os,
      major = R.version$major,
      minor = R.version$minor
    )
    
    # Package versions
    package_info <- sapply(CRITICAL_PACKAGES, function(pkg) {
      if (requireNamespace(pkg, quietly = TRUE)) {
        as.character(packageVersion(pkg))
      } else {
        "Not installed"
      }
    }, simplify = FALSE)
    
    # Session info
    session_info <- list(
      loaded_packages = length(names(sessionInfo()$otherPkgs)),
      attached_packages = length(search()),
      locale = Sys.getlocale(),
      timezone = Sys.timezone(),
      working_directory = getwd()
    )
    
    # System resources
    system_resources <- list(
      memory_limit = if (exists("memory.limit")) memory.limit() else "Unknown",
      temp_dir = tempdir(),
      r_home = R.home()
    )
    
    list(
      r_info = r_info,
      packages = package_info,
      session = session_info,
      resources = system_resources,
      timestamp = Sys.time()
    )
    
  }, error = function(e) {
    handle_debug_error(e, "system info collection")
    list(error = "Failed to collect system information")
  })
}

#' Format system info for display
#' @param sys_info List from get_system_info()
#' @param section Character, which section to format
#' @return Character, formatted text
format_system_info <- function(sys_info, section = "r_info") {
  if (is.null(sys_info) || !is.null(sys_info$error)) {
    return("System information unavailable")
  }
  
  switch(section,
    "r_info" = {
      r_info <- sys_info$r_info
      paste(
        "=== R ENVIRONMENT ===",
        paste("Version:", r_info$version),
        paste("Platform:", r_info$platform), 
        paste("Architecture:", r_info$arch),
        paste("OS:", r_info$os),
        paste("Major.Minor:", paste(r_info$major, r_info$minor, sep = ".")),
        "",
        "=== LOCALE ===",
        paste("Locale:", sys_info$session$locale),
        paste("Timezone:", sys_info$session$timezone),
        paste("Working Dir:", sys_info$session$working_directory),
        sep = "\n"
      )
    },
    "packages" = {
      packages <- sys_info$packages
      output_lines <- c("=== CRITICAL PACKAGES ===")
      for (pkg_name in names(packages)) {
        output_lines <- c(output_lines, 
                         paste0(pkg_name, ": ", packages[[pkg_name]]))
      }
      output_lines <- c(
        output_lines,
        "",
        "=== SESSION PACKAGES ===",
        paste("Loaded packages:", sys_info$session$loaded_packages),
        paste("Attached packages:", sys_info$session$attached_packages)
      )
      paste(output_lines, collapse = "\n")
    },
    "resources" = {
      paste(
        "=== SYSTEM RESOURCES ===", 
        paste("Memory Limit:", sys_info$resources$memory_limit),
        paste("Temp Directory:", sys_info$resources$temp_dir),
        paste("R Home:", sys_info$resources$r_home),
        sep = "\n"
      )
    },
    "System information unavailable"
  )
}

#' Format performance metrics for display
#' @param metrics List with performance metrics
#' @return Character, formatted text
format_performance_metrics <- function(metrics) {
  paste(
    "=== TIMING METRICS (seconds) ===",
    paste("Data Load:", round(metrics$data_load_time, 3)),
    paste("Coordinate Matching:", round(metrics$coord_match_time, 3)),
    paste("Table Render:", round(metrics$table_render_time, 3)),
    paste("Map Render:", round(metrics$map_render_time, 3)),
    paste("UI Render:", round(metrics$ui_render_time, 3)),
    "",
    "=== REACTIVE METRICS ===",
    paste("Reactive Fires:", metrics$reactive_fire_count),
    paste("Reactive Errors:", metrics$reactive_error_count),
    paste("Update Count:", metrics$update_count),
    paste("Last Update:", format(metrics$last_update, "%H:%M:%S")),
    sep = "\n"
  )
}

#' Format memory metrics for display
#' @param metrics List with memory metrics
#' @return Character, formatted text
format_memory_metrics <- function(metrics) {
  memory_status <- get_memory_status(metrics$memory_usage)
  
  paste(
    "=== MEMORY USAGE ===",
    paste("Current:", if (!is.na(metrics$memory_usage)) 
          paste(metrics$memory_usage, "MB") else "Unknown"),
    paste("Peak:", if (!is.na(metrics$memory_peak)) 
          paste(metrics$memory_peak, "MB") else "Unknown"),
    paste("Baseline:", if (!is.na(metrics$memory_baseline)) 
          paste(metrics$memory_baseline, "MB") else "Not set"),
    paste("Status:", memory_status),
    "",
    "=== GARBAGE COLLECTION ===",
    paste("Last GC:", format(metrics$last_gc_time, "%H:%M:%S")),
    paste("Time Since GC:", round(as.numeric(difftime(Sys.time(), 
          metrics$last_gc_time, units = "mins")), 1), "minutes"),
    "",
    "=== THRESHOLDS ===",
    paste("Low:", MEMORY_THRESHOLDS$low, "MB"),
    paste("Medium:", MEMORY_THRESHOLDS$medium, "MB"),
    paste("High:", MEMORY_THRESHOLDS$high, "MB"),
    paste("Critical:", MEMORY_THRESHOLDS$critical, "MB"),
    sep = "\n"
  )
}

#' Get performance recommendations
#' @param status Character, performance status
#' @return Character, formatted recommendations
get_performance_recommendations <- function(status) {
  switch(status,
    "poor" = paste(
      "- Consider restarting the application",
      "- Clear cache and run garbage collection",
      "- Reduce data size or filtering complexity",
      "- Check for memory leaks in reactive expressions",
      sep = "\n"
    ),
    "acceptable" = paste(
      "- Monitor memory usage trends",
      "- Consider periodic cache clearing",
      "- Optimize complex computations",
      sep = "\n"
    ),
    "Performance is within acceptable ranges"
  )
}

log_app_event("debug", "INFO", "Debug metrics utilities loaded")