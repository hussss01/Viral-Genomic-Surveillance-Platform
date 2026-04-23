# AUTH PERMISSIONS
# Permission checking and role-based access control

#' Check if user has specific permission
#' @param auth_values Reactive values with auth state
#' @param permission Character, permission to check
#' @return Logical, TRUE if user has permission
has_permission <- function(auth_values, permission) {
  if (!isTRUE(auth_values$authenticated)) {
    return(FALSE)
  }
  
  tryCatch({
    # Get user's current permissions
    user_permissions <- auth_values$user_permissions
    
    if (is.null(user_permissions) || length(user_permissions) == 0) {
      # Fallback to role-based lookup
      credentials_df <- get_user_credentials()
      user_record <- credentials_df[credentials_df$username == auth_values$username, ]
      
      if (nrow(user_record) > 0) {
        user_permissions <- trimws(strsplit(user_record$permissions[1], ",")[[1]])
      } else {
        return(FALSE)
      }
    }
    
    # Check if user has the specific permission
    result <- permission %in% user_permissions
    
    log_app_event("auth", "DEBUG", 
                 paste("Permission check for", auth_values$username, 
                       ":", permission, "=", result))
    return(result)
    
  }, error = function(e) {
    handle_auth_error(e, "checking permissions", auth_values$username)
    return(FALSE)
  })
}

#' Get all permissions for a user role
#' @param role Character, user role
#' @return Character vector of permissions
get_role_permissions <- function(role) {
  ROLE_PERMISSIONS[[role]] %||% character(0)
}

#' Check if user can view data
#' @param auth_values Reactive values with auth state
#' @return Logical
can_view_data <- function(auth_values) {
  has_permission(auth_values, PERMISSION_LEVELS$VIEW_DATA)
}

#' Check if user can download data
#' @param auth_values Reactive values with auth state
#' @return Logical
can_download_data <- function(auth_values) {
  has_permission(auth_values, PERMISSION_LEVELS$DOWNLOAD_DATA)
}

#' Check if user can upload data
#' @param auth_values Reactive values with auth state
#' @return Logical
can_upload_data <- function(auth_values) {
  has_permission(auth_values, PERMISSION_LEVELS$UPLOAD_DATA)
}

#' Check if user can manage other users
#' @param auth_values Reactive values with auth state
#' @return Logical
can_manage_users <- function(auth_values) {
  has_permission(auth_values, PERMISSION_LEVELS$MANAGE_USERS)
}

#' Check if user can access debug features
#' @param auth_values Reactive values with auth state
#' @return Logical
can_access_debug <- function(auth_values) {
  # Debug access requires both permission AND debug mode enabled
  has_permission(auth_values, PERMISSION_LEVELS$DEBUG_ACCESS) && 
    exists("DEBUG_CONFIG", envir = .GlobalEnv) && 
    isTRUE(DEBUG_CONFIG$enabled)
}

#' Get user's effective permissions list
#' @param auth_values Reactive values with auth state
#' @return Named list of permission checks
get_user_permissions_summary <- function(auth_values) {
  if (!isTRUE(auth_values$authenticated)) {
    return(list(
      view_data = FALSE,
      download_data = FALSE,
      upload_data = FALSE,
      manage_users = FALSE,
      debug_access = FALSE
    ))
  }
  
  list(
    view_data = can_view_data(auth_values),
    download_data = can_download_data(auth_values),
    upload_data = can_upload_data(auth_values),
    manage_users = can_manage_users(auth_values),
    debug_access = can_access_debug(auth_values)
  )
}

log_app_event("auth", "INFO", "Auth permissions utilities loaded")