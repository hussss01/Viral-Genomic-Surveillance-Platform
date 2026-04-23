# AUTH STATE MANAGEMENT
# State initialization and tracking

# Module-level state for login attempt tracking
auth_state_env <- new.env(parent = emptyenv())
auth_state_env$failed_attempts <- list()
auth_state_env$lockouts <- list()

#' Initialize authentication reactive values
#' @return reactiveValues object with standardized auth state
init_auth <- function() {
  log_app_event("auth", "INFO", "Initializing authentication module state")
  
  reactiveValues(
    # Core authentication state
    authenticated = FALSE,
    user_role = NULL,
    username = NULL,
    
    # Session management
    login_time = NULL,
    last_activity = NULL,
    session_token = NULL,
    
    # Security tracking
    login_attempts = 0,
    is_locked_out = FALSE,
    lockout_expires = NULL,
    
    # User metadata
    user_permissions = character(0),
    user_display_name = NULL,
    login_history = list()
  )
}

#' Reset authentication state
#' @param auth_values Reactive values with auth state
reset_auth_state <- function(auth_values) {
  auth_values$authenticated <- FALSE
  auth_values$user_role <- NULL
  auth_values$username <- NULL
  auth_values$login_time <- NULL
  auth_values$last_activity <- NULL
  auth_values$session_token <- NULL
  auth_values$user_permissions <- character(0)
  auth_values$user_display_name <- NULL
  auth_values$login_attempts <- 0
  auth_values$is_locked_out <- FALSE
  auth_values$lockout_expires <- NULL
  
  log_app_event("auth", "DEBUG", "Auth state reset")
}

#' Get authentication snapshot (non-reactive)
#' @param session Shiny session object
#' @return List with auth state snapshot
get_auth_snapshot <- function(session) {
  session$userData$auth_snapshot %||% list(
    authenticated = FALSE,
    username = NULL,
    user_role = NULL,
    permissions = character(0),
    session_token = NULL,
    login_time = NULL,
    last_activity = NULL
  )
}

#' Update authentication snapshot
#' @param session Shiny session object
#' @param auth_values Reactive values with auth state
update_auth_snapshot <- function(session, auth_values) {
  session$userData$auth_snapshot <- list(
    authenticated = isTRUE(auth_values$authenticated),
    username      = auth_values$username %||% NULL,
    user_role     = auth_values$user_role %||% NULL,
    permissions   = auth_values$user_permissions %||% character(0),
    session_token = auth_values$session_token %||% NULL,
    login_time    = auth_values$login_time,
    last_activity = auth_values$last_activity
  )
}

#' Handle errors specific to auth module
#' @param error Error object from tryCatch
#' @param operation Character, what operation was being performed
#' @param username Character, username involved (optional)
handle_auth_error <- function(error, operation, username = NULL) {
  context <- if (!is.null(username)) paste("user:", username) else ""
  
  if (exists("handle_app_error", envir = .GlobalEnv)) {
    handle_app_error(error, "auth", operation, show_notification = FALSE)
  } else {
    log_app_event("auth", "ERROR", paste("Error in", operation, ":", error$message), context)
  }
  
  # Always log security-related errors
  log_app_event("auth", "WARN", 
               paste("Security event -", operation, "failed:", error$message), 
               context)
}

log_app_event("auth", "INFO", "Auth state utilities loaded")