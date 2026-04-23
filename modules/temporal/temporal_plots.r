# TEMPORAL PLOT GENERATION
# Purpose: Create interactive temporal visualizations
# Contains:
# - Year distribution plots
# - Continent distribution plots
# - Temporal trend plots
# - Plot theme management
# - Empty plot generation for error states

## ---- YEAR DISTRIBUTION PLOT -------------------------------------------------
#' Create year distribution plot
#' @param data Data frame with temporal data
#' @return Plotly object with year distribution
create_year_plot <- function(data) {
  render_start <- Sys.time()
  
  tryCatch({
    log_app_event("temporal", "DEBUG", "Creating year distribution plot")
    
    if (is.null(data) || !nrow(data)) {
      return(create_empty_temporal_plot("No data available for year plot"))
    }
    
    # Aggregate data by year
    year_data <- aggregate_temporal_data(data, "year")
    
    if (is.null(year_data) || !nrow(year_data)) {
      return(create_empty_temporal_plot("No temporal data to display"))
    }
    
    # Create ggplot
    p <- ggplot2::ggplot(year_data, ggplot2::aes(x = factor(year), y = count)) +
      ggplot2::geom_bar(
        stat = "identity", 
        fill = TEMPORAL_COLORS$primary, 
        color = "white",
        alpha = 0.8,
        width = 0.7
      ) +
      ggplot2::geom_text(
        ggplot2::aes(label = paste0(count, "\n(", percentage, "%)")),
        vjust = -0.3, 
        size = 3, 
        color = TEMPORAL_COLORS$primary,
        fontface = "bold"
      ) +
      ggplot2::labs(
        title = "Outbreak Sequences by Year",
        x = "Year", 
        y = "Number of Sequences",
        caption = paste("Total sequences:", sum(year_data$count))
      ) +
      create_temporal_theme() +
      ggplot2::scale_y_continuous(
        expand = ggplot2::expansion(mult = c(0, 0.15)),
        labels = scales::comma_format()
      )
    
    # Handle x-axis rotation for many years
    if (nrow(year_data) > 10) {
      p <- p + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
    }
    
    # Convert to plotly
    plotly_obj <- plotly::ggplotly(p, tooltip = c("x", "y")) %>%
      plotly::layout(
        showlegend = FALSE,
        hovermode = "x unified"
      ) %>%
      plotly::config(displayModeBar = TRUE, 
                    modeBarButtonsToRemove = c("pan2d", "lasso2d"))
    
    # Record performance
    render_time <- as.numeric(difftime(Sys.time(), render_start, units = "secs"))
    record_temporal_performance("year_plot", render_time)
    
    log_app_event("temporal", "INFO", "Year plot created successfully")
    return(plotly_obj)
    
  }, error = function(e) {
    handle_temporal_error(e, "creating year plot")
    return(create_empty_temporal_plot("Error creating year plot"))
  })
}

## ---- CONTINENT DISTRIBUTION PLOT --------------------------------------------
#' Create continent distribution plot
#' @param data Data frame with temporal and geographic data
#' @return Plotly object with continent distribution
create_continent_plot <- function(data) {
  render_start <- Sys.time()
  
  tryCatch({
    log_app_event("temporal", "DEBUG", "Creating continent distribution plot")
    
    if (is.null(data) || !nrow(data) || !"continent" %in% names(data)) {
      return(create_empty_temporal_plot("No geographic data available for continent plot"))
    }
    
    # Aggregate data by continent
    continent_data <- data %>%
      dplyr::filter(!is.na(continent), continent != "") %>%
      dplyr::group_by(continent) %>%
      dplyr::summarise(count = dplyr::n(), .groups = "drop") %>%
      dplyr::arrange(dplyr::desc(count))
    
    if (nrow(continent_data) == 0) {
      return(create_empty_temporal_plot("No continent data to display"))
    }
    
    # Add percentages
    total_count <- sum(continent_data$count)
    continent_data$percentage <- round(100 * continent_data$count / total_count, 1)
    
    # Create ggplot
    p <- ggplot2::ggplot(continent_data, 
                        ggplot2::aes(x = stats::reorder(continent, count), y = count)) +
      ggplot2::geom_bar(
        stat = "identity", 
        fill = TEMPORAL_COLORS$success, 
        color = "white",
        alpha = 0.8,
        width = 0.7
      ) +
      ggplot2::geom_text(
        ggplot2::aes(label = paste0(count, "\n(", percentage, "%)")),
        hjust = -0.1, 
        size = 3, 
        color = TEMPORAL_COLORS$success,
        fontface = "bold"
      ) +
      ggplot2::coord_flip() +
      ggplot2::labs(
        title = "Outbreak Sequences by Continent",
        x = "Continent", 
        y = "Number of Sequences",
        caption = paste("Total sequences:", sum(continent_data$count))
      ) +
      create_temporal_theme() +
      ggplot2::scale_y_continuous(
        expand = ggplot2::expansion(mult = c(0, 0.15)),
        labels = scales::comma_format()
      )
    
    # Convert to plotly
    plotly_obj <- plotly::ggplotly(p, tooltip = c("x", "y")) %>%
      plotly::layout(
        showlegend = FALSE,
        hovermode = "y unified"
      ) %>%
      plotly::config(displayModeBar = TRUE, 
                    modeBarButtonsToRemove = c("pan2d", "lasso2d"))
    
    # Record performance
    render_time <- as.numeric(difftime(Sys.time(), render_start, units = "secs"))
    record_temporal_performance("continent_plot", render_time)
    
    log_app_event("temporal", "INFO", "Continent plot created successfully")
    return(plotly_obj)
    
  }, error = function(e) {
    handle_temporal_error(e, "creating continent plot")
    return(create_empty_temporal_plot("Error creating continent plot"))
  })
}

## ---- TEMPORAL TREND PLOT ----------------------------------------------------
#' Create temporal trend plot
#' @param data Data frame with temporal data
#' @param group_by Character, variable to group trends by (optional)
#' @return Plotly object with temporal trends
create_temporal_trend_plot <- function(data, group_by = NULL) {
  render_start <- Sys.time()
  
  tryCatch({
    log_app_event("temporal", "DEBUG", "Creating temporal trend plot")
    
    if (is.null(data) || !nrow(data)) {
      return(create_empty_temporal_plot("No data available for trend plot"))
    }
    
    # Aggregate data by month for smoother trends
    trend_data <- aggregate_temporal_data(data, "month", group_by)
    
    if (is.null(trend_data) || nrow(trend_data) < 3) {
      return(create_empty_temporal_plot("Insufficient data for trend analysis"))
    }
    
    # Convert month_year to date for plotting
    trend_data$date <- as.Date(paste0(trend_data$month_year, "-01"))
    
    # Create base plot
    if (is.null(group_by)) {
      # Simple time series
      p <- ggplot2::ggplot(trend_data, ggplot2::aes(x = date, y = count)) +
        ggplot2::geom_line(color = TEMPORAL_COLORS$primary, linewidth = 1, alpha = 0.8) +
        ggplot2::geom_point(color = TEMPORAL_COLORS$primary, size = 2, alpha = 0.7) +
        ggplot2::geom_smooth(
          method = "loess", 
          span = TEMPORAL_CONFIG$trend_smoothing_span,
          color = TEMPORAL_COLORS$secondary,
          fill = TEMPORAL_COLORS$secondary,
          alpha = 0.2
        )
    } else {
      # Grouped time series
      n_groups <- length(unique(trend_data[[group_by]]))
      colors <- if (n_groups <= length(TEMPORAL_COLORS$categorical)) {
        TEMPORAL_COLORS$categorical[1:n_groups]
      } else {
        scales::hue_pal()(n_groups)
      }
      
      p <- ggplot2::ggplot(trend_data, 
                          ggplot2::aes(x = date, y = count, 
                                      color = !!rlang::sym(group_by))) +
        ggplot2::geom_line(linewidth = 1, alpha = 0.8) +
        ggplot2::geom_point(size = 2, alpha = 0.7) +
        ggplot2::scale_color_manual(values = colors)
    }
    
    # Add labels and theme
    p <- p +
      ggplot2::labs(
        title = "Temporal Trends in Outbreak Sequences",
        x = "Date", 
        y = "Number of Sequences",
        color = if (!is.null(group_by)) {
          tools::toTitleCase(gsub("_", " ", group_by))
        } else {
          NULL
        }
      ) +
      create_temporal_theme() +
      ggplot2::scale_x_date(
        date_labels = "%Y-%m",
        date_breaks = "6 months"
      ) +
      ggplot2::scale_y_continuous(
        labels = scales::comma_format()
      )
    
    # Rotate x-axis labels if many time points
    if (nrow(trend_data) > 20) {
      p <- p + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
    }
    
    # Convert to plotly
    plotly_obj <- plotly::ggplotly(p, tooltip = c("x", "y", "colour")) %>%
      plotly::layout(
        hovermode = "x unified"
      ) %>%
      plotly::config(displayModeBar = TRUE, 
                    modeBarButtonsToRemove = c("pan2d", "lasso2d"))
    
    # Record performance
    render_time <- as.numeric(difftime(Sys.time(), render_start, units = "secs"))
    record_temporal_performance("trend_plot", render_time)
    
    log_app_event("temporal", "INFO", "Temporal trend plot created successfully")
    return(plotly_obj)
    
  }, error = function(e) {
    handle_temporal_error(e, "creating temporal trend plot")
    return(create_empty_temporal_plot("Error creating trend plot"))
  })
}

## ---- PLOT THEME -------------------------------------------------------------
#' Create temporal theme for consistent plot styling
#' @return ggplot2 theme object
create_temporal_theme <- function() {
  ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title = ggplot2::element_text(size = 14, face = "bold", hjust = 0.5),
      plot.subtitle = ggplot2::element_text(size = 12, hjust = 0.5),
      plot.caption = ggplot2::element_text(size = 10, color = "gray60"),
      axis.title = ggplot2::element_text(size = 11, face = "bold"),
      axis.text = ggplot2::element_text(size = 10),
      legend.title = ggplot2::element_text(size = 11, face = "bold"),
      legend.text = ggplot2::element_text(size = 10),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(color = "gray90", linewidth = 0.5),  # Changed size to linewidth
      plot.background = ggplot2::element_rect(fill = "white", color = NA),
      panel.background = ggplot2::element_rect(fill = "white", color = NA)
    )
}

## ---- EMPTY PLOT FOR ERROR STATES --------------------------------------------
#' Create empty temporal plot for error states
#' @param message Character, message to display
#' @return Plotly object with message
create_empty_temporal_plot <- function(message = "No data available") {
  p <- ggplot2::ggplot() +
    ggplot2::annotate(
      "text", 
      x = 0.5, y = 0.5, 
      label = message,
      size = 6, 
      color = "gray60"
    ) +
    ggplot2::xlim(0, 1) +
    ggplot2::ylim(0, 1) +
    ggplot2::theme_void()
  
  plotly::ggplotly(p) %>%
    plotly::layout(showlegend = FALSE) %>%
    plotly::config(displayModeBar = FALSE)
}

log_app_event("temporal", "INFO", "Temporal plotting functions loaded")