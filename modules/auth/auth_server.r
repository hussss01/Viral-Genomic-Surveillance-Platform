# AUTH SERVER LOGIC
# Main authentication server function

#' Authentication module server function
#' @param input Shiny input object
#' @param output Shiny output object
#' @param session Shiny session object
#' @param auth_values Reactive values with auth state
#' @return Updated auth_values with authentication state
auth_server <- function(input, output, session, auth_values) {
  log_app_event("auth", "INFO", "Authentication module server initialized")
  
  # Initialize auth snapshot for session cleanup
  session$userData$auth_snapshot <- list(
    authenticated = FALSE,
    username = NULL,
    user_role = NULL,
    permissions = character(0),
    session_token = NULL,
    login_time = NULL,
    last_activity = NULL
  )
  
  # Keep snapshot updated
  observeEvent(
    list(
      auth_values$authenticated,
      auth_values$username,
      auth_values$user_role,
      auth_values$user_permissions,
      auth_values$session_token,
      auth_values$login_time,
      auth_values$last_activity
    ),
    {
      update_auth_snapshot(session, auth_values)
    },
    ignoreInit = FALSE
  )
  
  # Session cleanup handler
  session$onSessionEnded(function() {
    snapshot <- get_auth_snapshot(session)
    log_app_event(
      "auth", "INFO",
      sprintf(
        "Session ended (authed=%s, user=%s, role=%s)",
        isTRUE(snapshot$authenticated),
        snapshot$username %||% "<unknown>",
        snapshot$user_role %||% "<unknown>"
      )
    )
  })
  
  ## ---- ADD THESE TWO OBSERVERS HERE (after session cleanup) ----------------
  
  ## ---- SHOW LOGIN MODAL ON STARTUP ------------------------------------------
  # Show login modal when user is not authenticated
  observe({
    if (!isTRUE(auth_values$authenticated)) {
      showModal(create_login_modal())
    }
  })
  
  ## ---- HIDE LOGIN MODAL ON SUCCESS ------------------------------------------
  # Hide login modal when authentication succeeds
  observeEvent(auth_values$authenticated, {
    if (isTRUE(auth_values$authenticated)) {
      removeModal()
    }
  })
  
  ## ---- LOGIN HANDLER --------------------------------------------------------
  observeEvent(input$login_btn, {
    tryCatch({
      username_input <- input$username
      password_input <- input$password
      
      log_app_event("auth", "INFO", "Login attempt initiated", 
                   paste("user:", username_input %||% "empty"))
      
      # Validate credentials
      validation_result <- validate_user(
        username_input, 
        password_input, 
        session_info = list(clientData = session$clientData)
      )
      
      if (validation_result$valid) {
        # Successful login - update auth state
        auth_values$authenticated <- TRUE
        auth_values$user_role <- validation_result$role
        auth_values$username <- trimws(username_input)
        auth_values$login_time <- Sys.time()
        auth_values$last_activity <- Sys.time()
        auth_values$session_token <- generate_session_token(auth_values$username)
        auth_values$user_permissions <- validation_result$permissions
        auth_values$user_display_name <- validation_result$display_name
        auth_values$login_attempts <- 0
        auth_values$is_locked_out <- FALSE
        
        # Add to login history
        add_to_login_history(auth_values)
        
        # Clear password input for security
        updateTextInput(session, "password", value = "")
        
        # Show success notification
        welcome_msg <- if (!is.null(validation_result$display_name)) {
          paste("Welcome", validation_result$display_name)
        } else {
          paste("Welcome", auth_values$username)
        }
        
        showNotification(
          paste(welcome_msg, "! Login successful."),
          type = "message",
          duration = 3
        )
        
        log_app_event("auth", "INFO", 
                     paste("Successful login completed for user:", 
                           auth_values$username))
        
      } else {
        # Failed login
        auth_values$login_attempts <- (auth_values$login_attempts %||% 0) + 1
        
        # Clear password input
        updateTextInput(session, "password", value = "")
        
        # Show error notification
        showNotification(
          validation_result$message %||% "Invalid credentials. Please try again.",
          type = "error",
          duration = 5
        )
        
        log_app_event("auth", "WARN", 
                     paste("Login failed for user:", username_input %||% "empty"))
      }
      
    }, error = function(e) {
      handle_auth_error(e, "processing login", input$username)
      
      updateTextInput(session, "password", value = "")
      showNotification(
        "Login system error. Please try again.",
        type = "error",
        duration = 5
      )
    })
  })
  
  ## ---- LOGOUT HANDLER -------------------------------------------------------
  observeEvent(input$logout_btn, {
    tryCatch({
      logged_out_user <- auth_values$username
      session_duration <- get_session_duration(auth_values)
      
      # Reset auth state
      reset_auth_state(auth_values)
      
      # Clear form inputs
      updateTextInput(session, "username", value = "")
      updateTextInput(session, "password", value = "")
      
      # Show logout notification
      showNotification(
        "Logged out successfully",
        type = "message",
        duration = 3
      )
      
      duration_msg <- if (!is.na(session_duration)) {
        paste("session duration:", round(session_duration, 1), "minutes")
      } else {
        ""
      }
      
      log_app_event("auth", "INFO", 
                   paste("User logout completed:", logged_out_user %||% "unknown"),
                   duration_msg)
      
    }, error = function(e) {
      handle_auth_error(e, "processing logout", auth_values$username)
      
      # Force logout even if error
      reset_auth_state(auth_values)
    })
  })
  
  ## ---- SESSION TIMEOUT MONITOR ----------------------------------------------
  observe({
    # Check session timeout every 60 seconds for authenticated users
    if (isTRUE(auth_values$authenticated)) {
      invalidateLater(60000, session)  # 60 seconds
      
      # Check for timeout warning
      if (should_show_timeout_warning(auth_values, warning_minutes = 5)) {
        create_timeout_warning()
      }
      
      # Handle timeout
      if (is_session_expired(auth_values)) {
        handle_session_timeout(auth_values, session)
      }
    }
  })
  
  ## ---- ACTIVITY TRACKER -----------------------------------------------------
  # Update last activity on any input change
  observe({
    # Track activity on any input change
    lapply(names(input), function(input_name) {
      input[[input_name]]  # Access input to create dependency
    })
    
    # Update activity if user is authenticated
    if (isTRUE(auth_values$authenticated)) {
      update_last_activity(auth_values)
    }
  })
  
  ## ---- REACTIVE OUTPUTS (for UI conditionals) ------------------------------
  output$authenticated <- reactive({
    isTRUE(auth_values$authenticated)
  })
  outputOptions(output, "authenticated", suspendWhenHidden = FALSE)
  
  output$user_role <- reactive({
    auth_values$user_role %||% ""
  })
  outputOptions(output, "user_role", suspendWhenHidden = FALSE)
  
  output$username <- reactive({
    auth_values$username %||% ""
  })
  outputOptions(output, "username", suspendWhenHidden = FALSE)
  
  # Render user info display
  render_user_info_display(output, auth_values)
  
  ## ---- RETURN AUTH VALUES ---------------------------------------------------
  log_app_event("auth", "INFO", "Authentication module server setup completed")
  return(auth_values)
}

log_app_event("auth", "INFO", "Auth server logic loaded")