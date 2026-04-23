# AUTH CONSTANTS
# Authentication configuration and role definitions

# Session management constants
SESSION_TIMEOUT_MINUTES <- 30
MAX_LOGIN_ATTEMPTS <- 5
LOCKOUT_DURATION_MINUTES <- 15

# Security constants
MIN_PASSWORD_LENGTH <- 3  # Relaxed for demo, increase for production
BCRYPT_ROUNDS <- 12       # For password hashing in production

# Permission levels
PERMISSION_LEVELS <- list(
  VIEW_DATA = "view_data",
  DOWNLOAD_DATA = "download_data", 
  UPLOAD_DATA = "upload_data",
  MANAGE_USERS = "manage_users",
  MANAGE_LAB = "manage_lab",
  DEBUG_ACCESS = "debug_access"
)

# User role definitions
USER_ROLES <- list(
  GUEST = "guest",
  USER = "user", 
  RESEARCHER = "researcher",
  LAB_ADMIN = "lab_admin",
  ADMIN = "admin"
)

# Role-to-permission mapping
ROLE_PERMISSIONS <- list(
  guest = c(PERMISSION_LEVELS$VIEW_DATA),
  user = c(PERMISSION_LEVELS$VIEW_DATA),
  researcher = c(
    PERMISSION_LEVELS$VIEW_DATA, 
    PERMISSION_LEVELS$DOWNLOAD_DATA, 
    PERMISSION_LEVELS$UPLOAD_DATA
  ),
  lab_admin = c(
    PERMISSION_LEVELS$VIEW_DATA, 
    PERMISSION_LEVELS$DOWNLOAD_DATA, 
    PERMISSION_LEVELS$UPLOAD_DATA, 
    PERMISSION_LEVELS$MANAGE_LAB
  ),
  admin = c(
    PERMISSION_LEVELS$VIEW_DATA, 
    PERMISSION_LEVELS$DOWNLOAD_DATA, 
    PERMISSION_LEVELS$UPLOAD_DATA, 
    PERMISSION_LEVELS$MANAGE_USERS, 
    PERMISSION_LEVELS$DEBUG_ACCESS
  )
)

# Demo user credentials (replace with database in production)
DEMO_CREDENTIALS <- data.frame(
  username = c("demo", "a", "researcher", "lab_admin", "guest"),
  password = c("demo", "a", "research2024", "lab_secure", "guest123"),
  role = c(USER_ROLES$USER, USER_ROLES$ADMIN, USER_ROLES$RESEARCHER, 
           USER_ROLES$LAB_ADMIN, USER_ROLES$GUEST),
  display_name = c("Demo User", "Administrator", "Research User", 
                  "Lab Administrator", "Guest User"),
  permissions = c(
    "view_data",
    "view_data,download_data,upload_data,manage_users,debug_access",
    "view_data,download_data,upload_data",
    "view_data,download_data,upload_data,manage_lab",
    "view_data"
  ),
  enabled = c(TRUE, TRUE, TRUE, TRUE, TRUE),
  created_date = c("2024-01-01", "2024-01-01", "2024-02-15", "2024-02-20", "2024-03-01"),
  last_login = c(NA, NA, NA, NA, NA),
  stringsAsFactors = FALSE
)

log_app_event("auth", "INFO", "Auth constants loaded")