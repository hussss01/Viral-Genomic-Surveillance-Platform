# AUTH UI COMPONENTS
# Login form and authentication interface

#' Create login modal dialog
#' @return Shiny modal dialog
create_login_modal <- function() {
  modalDialog(
    title = tags$div(
      icon("lock"),
      "Authentication Required"
    ),
    size = "s",
    easyClose = FALSE,
    footer = NULL,
    
    tags$div(
      class = "login-form",
      
      # Username input
      textInput(
        "username",
        "Username:",
        value = "",
        placeholder = "Enter username"
      ),
      
      # Password input
      passwordInput(
        "password",
        "Password:",
        value = "",
        placeholder = "Enter password"
      ),
      
      # Login button
      actionButton(
        "login_btn",
        "Login",
        class = "btn-primary btn-block",
        icon = icon("sign-in-alt")
      ),
      
      # Help text
      tags$div(
        class = "help-text text-muted",
        style = "margin-top: 15px; font-size: 0.9em;",
        tags$p("Demo credentials:"),
        tags$ul(
          tags$li("Admin: a / a"),
          tags$li("Demo: demo / demo"),
          tags$li("Guest: guest / guest123")
        )
      )
    )
  )
}

#' Create user info display
#' @param auth_values Reactive values with auth state
#' @return Shiny UI element
create_user_info_display <- function() {
  uiOutput("user_info_display")
}

#' Render user info display
#' @param output Shiny output object
#' @param auth_values Reactive values with auth state
render_user_info_display <- function(output, auth_values) {
  output$user_info_display <- renderUI({
    if (!isTRUE(auth_values$authenticated)) {
      return(NULL)
    }
    
    display_name <- auth_values$user_display_name %||% auth_values$username
    role_badge <- tags$span(
      class = paste0("badge badge-", 
                    if (auth_values$user_role == "admin") "danger" 
                    else if (auth_values$user_role == "researcher") "info"
                    else "secondary"),
      auth_values$user_role
    )
    
    tags$div(
      class = "user-info",
      tags$span(icon("user"), display_name),
      role_badge,
      actionButton(
        "logout_btn",
        "Logout",
        class = "btn-sm btn-warning",
        icon = icon("sign-out-alt"),
        style = "margin-left: 10px;"
      )
    )
  })
}

#' Create session timeout warning
#' @return Shiny notification
create_timeout_warning <- function() {
  showNotification(
    "Your session will expire soon. Please save your work.",
    type = "warning",
    duration = 10,
    id = "session_timeout_warning"
  )
}

log_app_event("auth", "INFO", "Auth UI components loaded")