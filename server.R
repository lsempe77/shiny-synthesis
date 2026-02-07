# server.R - Server Logic
# Handle all server-side functionality

server <- function(input, output, session) {
  
  # ==================== REACTIVE VALUES ====================
  
  values <- reactiveValues(
    authenticated = FALSE,
    user_email = NULL,
    user_name = NULL,
    user_role = NULL,
    studies = NULL,
    current_index = 1,
    gdrive_status = "Not connected",
    available_folders = NULL,
    selected_folder_id = NULL,
    current_folder_id = "root",
    folder_breadcrumb = list()
  )
  
  # ==================== PAGE ROUTING ====================
  
  # ==================== AUTOMATIC IMPORT ====================
  
  # Automatically import studies from Google Drive folder on startup
  default_folder_id <- "1VjDohi_Iqz53FYuN6CKVzWmAt2diXm8i"
  import_result <- import_json_from_folder(default_folder_id)
  if (import_result$success) {
    values$studies <- import_result$data
    values$current_index <- 1
    values$selected_folder_id <- default_folder_id
    # Optionally, show a notification on startup
    showNotification(import_result$message, type = "message")
  } else {
    showNotification(import_result$message, type = "error")
  }
  # Main UI routing
  output$page <- renderUI({
    if (values$authenticated) {
      main_ui
    } else {
      auth_ui
    }
  })
  
  # ==================== GOOGLE DRIVE INITIALIZATION ====================
  
  # Initialize Google Drive connection
  observe({
    if (values$gdrive_status == "Not connected") {
      values$gdrive_status <- "Connecting..."
      
      result <- init_gdrive()
      if (result$success) {
        values$gdrive_status <- "✅ Connected - Ready to browse folders"
        showNotification(result$message, type = "message")
      } else {
        values$gdrive_status <- paste("❌", result$message)
        showNotification(result$message, type = "error")
      }
    }
  })
  
  # ==================== AUTHENTICATION ====================
  
  # Show error message
  output$show_error <- reactive({
    !is.null(input$login) && input$login > 0 && !values$authenticated
  })
  outputOptions(output, "show_error", suspendWhenHidden = FALSE)
  
  # Error message text
  output$error_message <- renderText({
    "Access denied. Please use a valid @3ieimpact.org email address or contact lsempe@3ieimpact.org for access."
  })
  
  # Login process
  observeEvent(input$login, {
    req(input$email, input$name)
    
    validation <- validate_user(input$email, input$name)
    
    if (validation$valid) {
      values$authenticated <- TRUE
      values$user_email <- input$email
      values$user_name <- input$name
      values$user_role <- validation$role
      
      showNotification(get_welcome_message(validation$role), type = "message")
    } else {
      showNotification(validation$message, type = "error")
    }
  })
  
  # Logout process
  observeEvent(input$logout, {
    values$authenticated <- FALSE
    values$user_email <- NULL
    values$user_name <- NULL
    values$user_role <- NULL
    values$studies <- NULL
    values$current_index <- 1
    values$available_folders <- NULL
    values$selected_folder_id <- NULL
    
    showNotification("Logged out successfully", type = "message")
  })
  
  # ==================== UI STATE MANAGEMENT ====================
  
  # Role-based UI visibility
  output$is_admin <- reactive({
    values$authenticated && is_admin(values$user_role)
  })
  outputOptions(output, "is_admin", suspendWhenHidden = FALSE)
  
  # Welcome user display
  output$welcome_user <- renderText({
    tryCatch({
      get_user_display(values$user_name, values$user_role)
    }, error = function(e) {
      "Welcome, User"
    })
  })
  
  # Check if data exists
  output$has_data <- reactive({
    !is.null(values$studies) && nrow(values$studies) > 0
  })
  outputOptions(output, "has_data", suspendWhenHidden = FALSE)
  
  # ==================== FOLDER BROWSING ====================
  
  source("server_folder_navigation.R", local = TRUE)
  
  # ==================== DATA IMPORT ====================
  
  source("server_data_import.R", local = TRUE)
  
  # ==================== STUDY REVIEW ====================
  
  source("server_study_review.R", local = TRUE)
  
  # ==================== DASHBOARD ====================
  
  source("server_dashboard.R", local = TRUE)
  
  # ==================== DATA EXPORT ====================
  
  source("server_data_export.R", local = TRUE)
  
  # ==================== GOOGLE DRIVE STATUS ====================
  
  # Google Drive status display
  output$gdrive_status <- renderText({
    tryCatch({
      studies_count <- if (!is.null(values$studies)) nrow(values$studies) else 0
      status_text <- if (!is.null(values$gdrive_status)) as.character(values$gdrive_status) else "Unknown"
      paste("Status:", status_text, "| Studies loaded:", studies_count)
    }, error = function(e) {
      "Status: Error loading information"
    })
  })
  
}