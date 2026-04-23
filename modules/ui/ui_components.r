# UI REUSABLE COMPONENTS
# Purpose: Reusable UI component builders
# Contains:
# - Card components
# - Box wrappers
# - Button builders
# - Icon helpers
# - Loading indicators
# - Status badges
# - Info panels

## ---- CARD COMPONENTS --------------------------------------------------------
#' Create a styled card component
#' @param title Character, card title
#' @param content UI elements for card body
#' @param footer UI elements for card footer (optional)
#' @param status Character, status color ("primary", "success", "warning", "danger")
#' @param collapsed Logical, start collapsed
#' @return Shiny UI element
create_card <- function(title, content, footer = NULL, status = "primary", collapsed = FALSE) {
  tryCatch({
    shinydashboard::box(
      title = title,
      status = status,
      solidHeader = TRUE,
      collapsible = TRUE,
      collapsed = collapsed,
      width = 12,
      content,
      if (!is.null(footer)) {
        div(class = "box-footer", footer)
      }
    )
  }, error = function(e) {
    handle_ui_error(e, "creating card component")
    div(class = "alert alert-danger", "Error creating card")
  })
}

#' Create an info box
#' @param title Character, box title
#' @param value Character or numeric, main value to display
#' @param subtitle Character, subtitle text (optional)
#' @param icon Character, icon name
#' @param color Character, box color
#' @return Shiny UI element
create_info_box <- function(title, value, subtitle = NULL, icon = "info-circle", color = "blue") {
  tryCatch({
    shinydashboard::infoBox(
      title = title,
      value = value,
      subtitle = subtitle,
      icon = icon(icon),
      color = color,
      width = NULL,
      fill = FALSE
    )
  }, error = function(e) {
    handle_ui_error(e, "creating info box")
    NULL
  })
}

#' Create a value box
#' @param value Character or numeric, main value
#' @param subtitle Character, description
#' @param icon Character, icon name
#' @param color Character, box color
#' @return Shiny UI element
create_value_box <- function(value, subtitle, icon = "chart-bar", color = "blue") {
  tryCatch({
    shinydashboard::valueBox(
      value = value,
      subtitle = subtitle,
      icon = icon(icon),
      color = color,
      width = NULL
    )
  }, error = function(e) {
    handle_ui_error(e, "creating value box")
    NULL
  })
}

## ---- BUTTON BUILDERS --------------------------------------------------------
#' Create a styled action button
#' @param inputId Character, input ID
#' @param label Character, button label
#' @param icon_name Character, icon name (optional)
#' @param style Character, button style ("primary", "success", "danger", etc.)
#' @param size Character, button size ("xs", "sm", "md", "lg")
#' @param block Logical, full-width button
#' @return Shiny UI element
create_action_button <- function(inputId, label, icon_name = NULL, 
                                style = "primary", size = "md", block = FALSE) {
  tryCatch({
    btn_class <- paste0("btn-", style)
    if (size != "md") btn_class <- paste(btn_class, paste0("btn-", size))
    if (block) btn_class <- paste(btn_class, "btn-block")
    
    actionButton(
      inputId = inputId,
      label = label,
      icon = if (!is.null(icon_name)) icon(icon_name) else NULL,
      class = btn_class
    )
  }, error = function(e) {
    handle_ui_error(e, "creating action button")
    NULL
  })
}

#' Create a download button
#' @param outputId Character, output ID
#' @param label Character, button label
#' @param icon_name Character, icon name
#' @param style Character, button style
#' @return Shiny UI element
create_download_button <- function(outputId, label = "Download", 
                                  icon_name = "download", style = "primary") {
  tryCatch({
    downloadButton(
      outputId = outputId,
      label = label,
      icon = icon(icon_name),
      class = paste0("btn-", style)
    )
  }, error = function(e) {
    handle_ui_error(e, "creating download button")
    NULL
  })
}

## ---- ICON HELPERS -----------------------------------------------------------
#' Create an icon with optional text
#' @param icon_name Character, icon name
#' @param text Character, text to display after icon (optional)
#' @param color Character, icon color (optional)
#' @return Shiny UI element
create_icon <- function(icon_name, text = NULL, color = NULL) {
  icon_element <- icon(icon_name)
  
  if (!is.null(color)) {
    icon_element <- tagAppendAttributes(icon_element, style = paste0("color: ", color, ";"))
  }
  
  if (!is.null(text)) {
    span(icon_element, " ", text)
  } else {
    icon_element
  }
}

#' Create a status icon
#' @param status Character, status type ("success", "warning", "error", "info")
#' @param tooltip Character, tooltip text (optional)
#' @return Shiny UI element
create_status_icon <- function(status, tooltip = NULL) {
  icon_map <- list(
    success = list(icon = "check-circle", color = UI_COLORS$success),
    warning = list(icon = "exclamation-triangle", color = UI_COLORS$warning),
    error = list(icon = "times-circle", color = UI_COLORS$danger),
    info = list(icon = "info-circle", color = UI_COLORS$info)
  )
  
  config <- icon_map[[status]]
  if (is.null(config)) config <- icon_map$info
  
  icon_element <- create_icon(config$icon, color = config$color)
  
  if (!is.null(tooltip)) {
    icon_element <- tagAppendAttributes(
      icon_element,
      title = tooltip,
      `data-toggle` = "tooltip"
    )
  }
  
  return(icon_element)
}

## ---- LOADING INDICATORS -----------------------------------------------------
#' Create a loading spinner
#' @param size Character, spinner size ("sm", "md", "lg")
#' @param message Character, loading message (optional)
#' @return Shiny UI element
create_loading_spinner <- function(size = "md", message = "Loading...") {
  size_class <- switch(size,
    sm = "fa-sm",
    md = "",
    lg = "fa-2x",
    ""
  )
  
  div(
    class = "text-center",
    style = "padding: 20px;",
    icon("spinner", class = paste("fa-spin", size_class)),
    if (!is.null(message)) {
      div(style = "margin-top: 10px;", message)
    }
  )
}

#' Create a loading overlay
#' @param content UI elements to overlay
#' @param loading_id Character, ID for the loading indicator
#' @return Shiny UI element
create_loading_overlay <- function(content, loading_id = "loading") {
  div(
    style = "position: relative;",
    content,
    conditionalPanel(
      condition = sprintf("$('#%s').hasClass('loading')", loading_id),
      div(
        class = "loading-overlay",
        style = paste(
          "position: absolute;",
          "top: 0; left: 0; right: 0; bottom: 0;",
          "background: rgba(255,255,255,0.8);",
          "display: flex;",
          "align-items: center;",
          "justify-content: center;",
          "z-index: 1000;"
        ),
        create_loading_spinner(size = "lg")
      )
    )
  )
}

## ---- STATUS BADGES ----------------------------------------------------------
#' Create a status badge
#' @param text Character, badge text
#' @param type Character, badge type ("success", "warning", "danger", "info", "default")
#' @return Shiny UI element
create_badge <- function(text, type = "default") {
  class_name <- switch(type,
    success = "badge-success",
    warning = "badge-warning",
    danger = "badge-danger",
    info = "badge-info",
    primary = "badge-primary",
    "badge-secondary"
  )
  
  span(class = paste("badge", class_name), text)
}

#' Create quality indicator badges
#' @param has_coordinates Logical
#' @param has_date Logical
#' @param has_pubmed Logical
#' @return Shiny UI element
create_quality_badges <- function(has_coordinates = FALSE, has_date = FALSE, has_pubmed = FALSE) {
  badges <- list()
  
  if (has_coordinates) {
    badges <- c(badges, list(
      create_badge("Coordinates", "success")
    ))
  }
  
  if (has_date) {
    badges <- c(badges, list(
      create_badge("Date", "success")
    ))
  }
  
  if (has_pubmed) {
    badges <- c(badges, list(
      create_badge("PubMed", "info")
    ))
  }
  
  if (length(badges) == 0) {
    return(span(class = "text-muted", "No quality flags"))
  }
  
  div(class = "quality-badges", badges)
}

## ---- INFO PANELS ------------------------------------------------------------
#' Create an alert panel
#' @param message Character, alert message
#' @param type Character, alert type ("success", "info", "warning", "danger")
#' @param dismissible Logical, can be dismissed
#' @return Shiny UI element
create_alert <- function(message, type = "info", dismissible = TRUE) {
  class_name <- paste0("alert alert-", type)
  if (dismissible) class_name <- paste(class_name, "alert-dismissible")
  
  div(
    class = class_name,
    role = "alert",
    if (dismissible) {
      tags$button(
        type = "button",
        class = "close",
        `data-dismiss` = "alert",
        `aria-label` = "Close",
        span(`aria-hidden` = "true", HTML("&times;"))
      )
    },
    message
  )
}

#' Create a help panel
#' @param title Character, help title
#' @param content Character or UI, help content
#' @return Shiny UI element
create_help_panel <- function(title, content) {
  div(
    class = "help-panel",
    style = paste(
      "background-color:", UI_COLORS$background_light, ";",
      "border-left: 4px solid", UI_COLORS$info, ";",
      "padding: 15px;",
      "margin: 10px 0;"
    ),
    h5(
      icon("question-circle"),
      " ",
      title
    ),
    p(content)
  )
}

## ---- PANEL WRAPPERS ---------------------------------------------------------
#' Create a collapsible panel
#' @param id Character, panel ID
#' @param title Character, panel title
#' @param content UI elements
#' @param collapsed Logical, start collapsed
#' @return Shiny UI element
create_collapsible_panel <- function(id, title, content, collapsed = FALSE) {
  panel_id <- paste0("panel_", id)
  collapse_id <- paste0("collapse_", id)
  
  div(
    class = "panel panel-default",
    id = panel_id,
    div(
      class = "panel-heading",
      role = "tab",
      h4(
        class = "panel-title",
        tags$a(
          `data-toggle` = "collapse",
          href = paste0("#", collapse_id),
          title
        )
      )
    ),
    div(
      id = collapse_id,
      class = if (collapsed) "panel-collapse collapse" else "panel-collapse collapse in",
      div(
        class = "panel-body",
        content
      )
    )
  )
}

#' Create a tabbed panel
#' @param id Character, panel ID
#' @param tabs List of tab definitions (id, title, content)
#' @return Shiny UI element
create_tabbed_panel <- function(id, tabs) {
  tryCatch({
    tab_panels <- lapply(tabs, function(tab) {
      tabPanel(
        title = tab$title,
        value = tab$id,
        tab$content
      )
    })
    
    do.call(tabsetPanel, c(list(id = id, type = "tabs"), tab_panels))
    
  }, error = function(e) {
    handle_ui_error(e, "creating tabbed panel")
    div(class = "alert alert-danger", "Error creating tabbed panel")
  })
}

## ---- UTILITY COMPONENTS -----------------------------------------------------
#' Create a horizontal rule with text
#' @param text Character, text to display
#' @return Shiny UI element
create_hr_with_text <- function(text) {
  div(
    style = "display: flex; align-items: center; margin: 20px 0;",
    div(style = "flex: 1; border-top: 1px solid #dee2e6;"),
    div(
      style = "padding: 0 10px; color: #6c757d; font-weight: bold;",
      text
    ),
    div(style = "flex: 1; border-top: 1px solid #dee2e6;")
  )
}

#' Create a tooltip wrapper
#' @param element UI element to wrap
#' @param tooltip Character, tooltip text
#' @param placement Character, tooltip placement ("top", "bottom", "left", "right")
#' @return Shiny UI element
create_tooltip <- function(element, tooltip, placement = "top") {
  tagAppendAttributes(
    element,
    title = tooltip,
    `data-toggle` = "tooltip",
    `data-placement` = placement
  )
}

log_app_event("ui", "INFO", "UI components loaded")