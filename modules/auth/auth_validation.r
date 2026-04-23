# AUTH VALIDATION
# Credential validation and password security

#' Get user credentials database
#' @return Data frame with user authentication information
#' @note In production, replace with secure database or LDAP
get_user_credentials <- function() {
  tryCatch({
    # Use demo credentials from constants
    credentials_df <- DEMO_CREDENTIALS
    
    log_app_event("auth", "DEBUG", 
                 "User credentials database loaded", 
                 paste("users:", nrow(credentials_df)))
    return(credentials_df)
    
  }, error = function(e) {
    handle_auth_error(e, "loading user credentials")
    
    # Return minimal fallback credentials
    data.frame(
      username = "admin",
      password = "admin", 
      role = USER_ROLES$ADMIN,
      display_name = "Emergency Admin",
      permissions = "view_data,manage_users",
      enabled = TRUE,
      created_date = as.character(Sys.Date()),
      last_login = NA,
      stringsAsFactors = FALSE
    )
  })
}

#' Create standardized authentication result
#' @param success Logical, whether authentication succeeded
#' @param message Character, result message
#' @param role Character, user role (if successful)
#' @param permissions Character vector, user permissions
#' @param display_name Character, user display name
#' @param user_data List, additional user data
#' @return List with standardized auth result structure
create_auth_result <- function(success, 
                              message = "", 
                              role = NULL, 
                              permissions = character(0), 
                              display_name = NULL, 
                              user_data = NULL) {
  list(
    valid = success,
    success = success,
    message = message,
    role = role,
    permissions = permissions,
    display_name = display_name,
    user_data = user_data,
    timestamp = Sys.time()
  )
}

#' Validate user credentials securely
#' @param username Character, username to validate
#' @param password Character, password to validate
#' @param session_info List, additional session information for logging
#' @return List with validation results
validate_user <- function(username, password, session_info = NULL) {
  # Input validation
  if (is.null(username) || is.null(password) || 
      trimws(username) == "" || trimws(password) == "") {
    log_app_event("auth", "WARN", 
                 "Login attempt with empty credentials", 
                 paste("IP:", session_info$clientData$url_hostname %||% "unknown"))
    return(create_auth_result(FALSE, "Empty username or password"))
  }
  
  username <- trimws(username)
  password <- trimws(password)
  
  # Check for account lockout
  if (is_account_locked(username)) {
    log_app_event("auth", "WARN", 
                 paste("Login attempt for locked account:", username))
    return(create_auth_result(FALSE, 
           "Account temporarily locked due to failed attempts"))
  }
  
  tryCatch({
    # Get credentials database
    credentials_df <- get_user_credentials()
    
    # Find user record
    user_record <- credentials_df[credentials_df$username == username, ]
    
    if (nrow(user_record) == 0) {
      log_app_event("auth", "WARN", 
                   paste("Login attempt for non-existent user:", username))
      record_failed_attempt(username)
      return(create_auth_result(FALSE, "Invalid username or password"))
    }
    
    user_record <- user_record[1, ]  # Take first match
    
    # Check if account is enabled
    if (!isTRUE(user_record$enabled)) {
      log_app_event("auth", "WARN", 
                   paste("Login attempt for disabled account:", username))
      return(create_auth_result(FALSE, "Account is disabled"))
    }
    
    # Validate password
    if (!validate_password(password, user_record$password)) {
      log_app_event("auth", "WARN", 
                   paste("Failed login attempt for user:", username))
      record_failed_attempt(username)
      return(create_auth_result(FALSE, "Invalid username or password"))
    }
    
    # Successful authentication
    clear_failed_attempts(username)
    log_app_event("auth", "INFO", paste("Successful login for user:", username))
    
    # Parse permissions
    permissions <- if (!is.na(user_record$permissions) && 
                      user_record$permissions != "") {
      trimws(strsplit(user_record$permissions, ",")[[1]])
    } else {
      character(0)
    }
    
    return(create_auth_result(
      success = TRUE,
      message = "Authentication successful",
      role = user_record$role,
      permissions = permissions,
      display_name = user_record$display_name,
      user_data = list(
        created_date = user_record$created_date,
        last_login = user_record$last_login
      )
    ))
    
  }, error = function(e) {
    handle_auth_error(e, "validating user credentials", username)
    return(create_auth_result(FALSE, "Authentication system error"))
  })
}

#' Validate password against stored hash or plain text (demo mode)
#' @param input_password Character, password provided by user
#' @param stored_password Character, stored password (hash or plain text)
#' @return Logical, TRUE if password is valid
validate_password <- function(input_password, stored_password) {
  tryCatch({
    # In production, use bcrypt or similar:
    # bcrypt::checkpw(input_password, stored_password)
    
    # For demo purposes, use plain text comparison
    # TODO: Replace with proper password hashing in production
    identical(input_password, stored_password)
    
  }, error = function(e) {
    log_app_event("auth", "ERROR", "Error in password validation")
    FALSE
  })
}

#' Hash password securely (for production use)
#' @param password Character, plain text password
#' @return Character, hashed password
#' @note Currently returns plain text for demo - implement bcrypt for production
hash_password <- function(password) {
  # In production, use:
  # bcrypt::hashpw(password, bcrypt::gensalt(rounds = BCRYPT_ROUNDS))
  
  # For demo, return as-is (NOT secure)
  log_app_event("auth", "WARN", 
               "Warning: Using plain text password storage (demo mode)")
  password
}

#' Check if account is currently locked out
#' @param username Character, username to check
#' @return Logical, TRUE if account is locked
is_account_locked <- function(username) {
  lockout_info <- auth_state_env$lockouts[[username]]
  
  if (is.null(lockout_info)) {
    return(FALSE)
  }
  
  # Check if lockout has expired
  if (Sys.time() > lockout_info$expires) {
    auth_state_env$lockouts[[username]] <- NULL
    log_app_event("auth", "INFO", paste("Lockout expired for user:", username))
    return(FALSE)
  }
  
  return(TRUE)
}

#' Record a failed login attempt
#' @param username Character, username that failed
record_failed_attempt <- function(username) {
  current_attempts <- auth_state_env$failed_attempts[[username]] %||% 0
  current_attempts <- current_attempts + 1
  auth_state_env$failed_attempts[[username]] <- current_attempts
  
  log_app_event("auth", "WARN", 
               paste("Failed attempt", current_attempts, "for user:", username))
  
  # Check if lockout threshold reached
  if (current_attempts >= MAX_LOGIN_ATTEMPTS) {
    lockout_expires <- Sys.time() + (LOCKOUT_DURATION_MINUTES * 60)
    auth_state_env$lockouts[[username]] <- list(
      attempts = current_attempts,
      locked_at = Sys.time(),
      expires = lockout_expires
    )
    
    log_app_event("auth", "WARN", 
                 paste("Account locked for user:", username, 
                       "until:", lockout_expires))
  }
}

#' Clear failed attempts for successful login
#' @param username Character, username to clear
clear_failed_attempts <- function(username) {
  auth_state_env$failed_attempts[[username]] <- NULL
  auth_state_env$lockouts[[username]] <- NULL
}

log_app_event("auth", "INFO", "Auth validation utilities loaded")