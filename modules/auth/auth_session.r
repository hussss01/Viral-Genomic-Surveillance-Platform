# AUTH SESSION MANAGEMENT
# Session lifecycle and timeout handling

#' Check if user session has expired
#' @param auth_values Reactive values with auth state
#' @return Logical, TRUE if session is expired
is_session_expired <- function(auth_values) {
  if (!isTRUE(auth_values$authenticated) || is.null(auth_values$login_time)) {
    return(FALSE)  # Not logged in, so can't be expired
  }
  
  session_age_minutes <- as.numeric(difftime(Sys.time(), 
                                             auth_values$login_time, 
                                             units = "mins"))
  
  # Get configured timeout
  timeout_minutes <- if (exists("AUTH_CONFIG", envir = .GlobalEnv)) {
    AUTH_CONFIG$session_timeout_minutes %||% SESSION_TIMEOUT_MINUTES
  } else {
    SESSION_TIMEOUT_MINUTES
  }
  
  return(session_age_minutes > timeout_minutes)
}

#' Update user's last activity timestamp
#' @param auth_values Reactive values with auth state
update_last_activity <- function(auth_values) {
  if (isTRUE(auth_values$authenticated)) {
    auth_values$last_activity <- Sys.time()
  }
}

#' Generate session token for security tracking
#' @param username Character, username
#' @return Character, session token
generate_session_token <- function(username) {
  paste0(username, "_", 
         format(Sys.time(), "%Y%m%d_%H%M%S"), "_", 
         sample(1000:9999, 1))
}

#' Get session duration in minutes
#' @param auth_values Reactive values with auth state
#' @return Numeric, session duration in minutes or NA
get_session_duration <- function(auth_values) {
  if (!isTRUE(auth_values$authenticated) || is.null(auth_values$login_time)) {
    return(NA_real_)
  }
  
  as.numeric(difftime(Sys.time(), auth_values$login_time, units = "mins"))
}

#' Get remaining session time in minutes
#' @param auth_values Reactive values with auth state
#' @return Numeric, remaining time in minutes or NA
get_remaining_session_time <- function(auth_values) {
  if (!isTRUE(auth_values$authenticated) || is.null(auth_values$login_time)) {
    return(NA_real_)
  }
  
  timeout_minutes <- if (exists("AUTH_CONFIG", envir = .GlobalEnv)) {
    AUTH_CONFIG$session_timeout_minutes %||% SESSION_TIMEOUT_MINUTES
  } else {
    SESSION_TIMEOUT_MINUTES
  }
  
  elapsed <- get_session_duration(auth_values)
  remaining <- timeout_minutes - elapsed
  
  max(0, remaining)
}

#' Check if session timeout warning should be shown
#' @param auth_values Reactive values with auth state
#' @param warning_minutes Numeric, minutes before timeout to warn
#' @return Logical
should_show_timeout_warning <- function(auth_values, warning_minutes = 5) {
  if (!isTRUE(auth_values$authenticated)) {
    return(FALSE)
  }
  
  remaining <- get_remaining_session_time(auth_values)
  
  if (is.na(remaining)) {
    return(FALSE)
  }
  
  remaining <= warning_minutes && remaining > 0
}

#' Handle session timeout
#' @param auth_values Reactive values with auth state
#' @param session Shiny session object
handle_session_timeout <- function(auth_values, session) {
  logged_out_user <- auth_values$username
  
  # Reset auth state
  reset_auth_state(auth_values)
  
  # Clear form inputs
  updateTextInput(session, "username", value = "")
  updateTextInput(session, "password", value = "")
  
  # Show notification
  showNotification(
    "Session expired. Please login again.",
    type = "warning",
    duration = 8
  )
  
  log_app_event("auth", "INFO", 
               paste("Session timeout for user:", logged_out_user %||% "unknown"))
}

#' Add login to history
#' @param auth_values Reactive values with auth state
add_to_login_history <- function(auth_values) {
  if (!isTRUE(auth_values$authenticated)) {
    return()
  }
  
  login_record <- list(
    timestamp = Sys.time(),
    username = auth_values$username,
    role = auth_values$user_role,
    session_token = auth_values$session_token
  )
  
  auth_values$login_history <- append(
    auth_values$login_history,
    list(login_record),
    after = 0
  )
  
  # Keep only last 10 login records
  if (length(auth_values$login_history) > 10) {
    auth_values$login_history <- auth_values$login_history[1:10]
  }
}

log_app_event("auth", "INFO", "Auth session utilities loaded")