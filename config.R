# config.R - Configuration Settings
# All app configuration in one place

# ==================== USER AUTHORIZATION ====================

# Admin email - specific user with full access
ADMIN_EMAIL <- "lsempe@3ieimpact.org"

# Organization domain for reviewers
REVIEWER_DOMAIN <- "@3ieimpact.org"

# ==================== UI STYLING ====================

# Custom CSS for the application
APP_CSS <- "
body { 
  background: linear-gradient(135deg, #2c3e50 0%, #3498db 100%);
  min-height: 100vh;
  font-family: 'Segoe UI', Tahoma, Geneva, Verdana, sans-serif;
}

.auth-container {
  max-width: 450px;
  margin: 10% auto;
  background: white;
  padding: 40px;
  border-radius: 15px;
  box-shadow: 0 15px 35px rgba(0,0,0,0.2);
}

.auth-title {
  text-align: center;
  margin-bottom: 20px;
  color: #2c3e50;
  font-weight: 600;
}

.auth-subtitle {
  text-align: center;
  color: #7f8c8d;
  margin-bottom: 25px;
  font-size: 14px;
}

.btn-auth {
  width: 100%;
  background: linear-gradient(45deg, #3498db, #2c3e50);
  border: none;
  padding: 15px;
  border-radius: 8px;
  color: white;
  font-weight: 500;
  margin-top: 20px;
  transition: all 0.3s ease;
}

.btn-auth:hover {
  transform: translateY(-2px);
  box-shadow: 0 8px 25px rgba(52, 152, 219, 0.3);
  background: linear-gradient(45deg, #2980b9, #34495e);
}

.form-control {
  border: 2px solid #ecf0f1;
  border-radius: 8px;
  padding: 12px 15px;
  font-size: 16px;
  transition: border-color 0.3s ease;
}

.form-control:focus {
  border-color: #3498db;
  box-shadow: 0 0 0 0.2rem rgba(52, 152, 219, 0.25);
}

.status-approved { background-color: #d4edda !important; }
.status-disapproved { background-color: #f8d7da !important; }
.status-pending { background-color: #fff3cd !important; }
.status-edited { background-color: #cce5ff !important; }

/* Field-level status styling */
.field-approved {
  border-left: 4px solid #28a745;
  background-color: #d4edda;
}

.field-disapproved {
  border-left: 4px solid #dc3545;
  background-color: #f8d7da;
}

.field-pending {
  border-left: 4px solid #ffc107;
  background-color: #fff3cd;
}

.field-actions {
  margin-top: 8px;
  text-align: right;
}

.field-status-badge {
  font-size: 11px;
  padding: 2px 8px;
  border-radius: 12px;
  font-weight: bold;
  text-transform: uppercase;
}

.badge-approved {
  background-color: #28a745;
  color: white;
}

.badge-disapproved {
  background-color: #dc3545;
  color: white;
}

.badge-pending {
  background-color: #ffc107;
  color: #212529;
}

/* Disapproval dropdown styling */
.disapproval-dropdown {
  display: none;
  margin-top: 5px;
  padding: 8px;
  background-color: #f8f9fa;
  border: 1px solid #dee2e6;
  border-radius: 5px;
}

.disapproval-reasons {
  margin-bottom: 8px;
}

.reason-button {
  margin: 2px;
  font-size: 11px;
  padding: 4px 8px;
}

.disapproval-info {
  font-size: 11px;
  color: #666;
  font-style: italic;
  margin-top: 5px;
}
"

# ==================== DATA PROCESSING SETTINGS ====================

# Fields that should be editable (long text fields)
EDITABLE_FIELDS <- c("population", "intervention", "outcome", "study_design", "context")

# Fields that can be reviewed at field level
REVIEWABLE_FIELDS <- c("population", "intervention", "outcome", "study_design", "context", "evaluation_method")

# Fields to show in metadata box (short fields)  
METADATA_FIELDS <- c("country", "sector", "year", "evaluation_method", "entity_id", "source_file")

# System fields (not displayed to users)
SYSTEM_FIELDS <- c("status", "reviewer", "reviewer_email", "review_date", "source_file", "source_folder", "import_date")

# Field-level status tracking fields (added dynamically)
# These will be created as: population_status, intervention_status, etc.

# ==================== GOOGLE DRIVE SETTINGS ====================

# Google Drive authentication settings
GDRIVE_AUTH_CACHE <- ".secrets"
GDRIVE_SCOPES <- c("https://www.googleapis.com/auth/drive")

# File processing limits
MAX_FOLDERS_PER_DIRECTORY <- 100
MAX_JSON_FILES_TO_PROCESS <- 500

# ==================== FIELD-LEVEL REVIEW SETTINGS ====================

# Field review statuses
FIELD_STATUS_OPTIONS <- c("pending", "approved", "disapproved", "needs_revision")

# Disapproval reasons
DISAPPROVAL_REASONS <- list(
  "complicated" = list(
    label = "Too Complicated",
    icon = "exclamation-triangle",
    color = "btn-warning",
    description = "The content is overly complex or convoluted"
  ),
  "hallucination" = list(
    label = "Hallucination",
    icon = "eye-slash", 
    color = "btn-danger",
    description = "Contains inaccurate or fabricated information"
  ),
  "basic" = list(
    label = "Too Basic",
    icon = "minus-circle",
    color = "btn-secondary",
    description = "The content lacks sufficient depth or detail"
  )
)

# Helper function to get field status column name
get_field_status_col <- function(field_name) {
  paste0(field_name, "_status")
}

# Helper function to get field reviewer column name
get_field_reviewer_col <- function(field_name) {
  paste0(field_name, "_reviewer")
}

# Helper function to get field review date column name
get_field_date_col <- function(field_name) {
  paste0(field_name, "_review_date")
}

# Helper function to get field disapproval reason column name
get_field_reason_col <- function(field_name) {
  paste0(field_name, "_disapproval_reason")
}

# Helper function to initialize field-level status columns
initialize_field_status_columns <- function(data) {
  for (field in REVIEWABLE_FIELDS) {
    status_col <- get_field_status_col(field)
    reviewer_col <- get_field_reviewer_col(field)
    date_col <- get_field_date_col(field)
    reason_col <- get_field_reason_col(field)
    
    if (!status_col %in% names(data)) {
      data[[status_col]] <- rep("pending", nrow(data))
    }
    if (!reviewer_col %in% names(data)) {
      data[[reviewer_col]] <- rep("", nrow(data))
    }
    if (!date_col %in% names(data)) {
      data[[date_col]] <- rep("", nrow(data))
    }
    if (!reason_col %in% names(data)) {
      data[[reason_col]] <- rep("", nrow(data))
    }
  }
  return(data)
}