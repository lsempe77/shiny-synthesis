# auth.R - Authentication Functions
# Handle user authentication and role management

# Helper function to get user role
get_user_role <- function(email) {
  email <- tolower(trimws(email))
  
  # Check if user is the specific admin
  if (email == tolower(ADMIN_EMAIL)) {
    return("admin")
  }
  
  # Check if user has the organization domain
  if (grepl(paste0(REVIEWER_DOMAIN, "$"), email, ignore.case = TRUE)) {
    return("reviewer")
  }
  
  # Not authorized
  return(NULL)
}

# Validate user credentials
validate_user <- function(email, name) {
  # Basic validation
  if (is.null(email) || is.null(name) || email == "" || name == "") {
    return(list(valid = FALSE, message = "Email and name are required"))
  }
  
  # Check email format
  if (!grepl("@", email)) {
    return(list(valid = FALSE, message = "Please enter a valid email address"))
  }
  
  # Check authorization
  role <- get_user_role(email)
  if (is.null(role)) {
    return(list(valid = FALSE, message = "Access denied. Please use a @3ieimpact.org email address."))
  }
  
  return(list(valid = TRUE, role = role, message = "Authentication successful"))
}

# Get welcome message based on role
get_welcome_message <- function(role) {
  if (role == "admin") {
    return("Welcome Administrator! Full access granted.")
  } else {
    return("Welcome Reviewer! You can review and approve studies.")
  }
}

# Check if user has admin privileges
is_admin <- function(user_role) {
  !is.null(user_role) && user_role == "admin"
}

# Get user display name with role
get_user_display <- function(user_name, user_role) {
  if (is.null(user_name) || is.null(user_role)) {
    return("")
  }
  
  role_text <- if(user_role == "admin") " (Admin)" else " (Reviewer)"
  return(paste("Welcome,", as.character(user_name), role_text))
}