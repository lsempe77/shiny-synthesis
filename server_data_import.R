# server_data_import.R - Data Import Logic
# Handle JSON file import from Google Drive

# ==================== DATA IMPORT ====================

# Import from current folder or selected folder
observeEvent(input$import_from_folder, {
  req(values$authenticated, is_admin(values$user_role))
  
  # Determine which folder to import from
  if (length(input$folders_table_rows_selected) > 0) {
    # Import from selected folder in table
    selected_row <- input$folders_table_rows_selected[1]
    folder_id <- values$available_folders$id[selected_row]
    folder_name <- values$available_folders$name[selected_row]
  } else if (length(values$folder_breadcrumb) > 0) {
    # Import from current folder
    current_folder <- values$folder_breadcrumb[[length(values$folder_breadcrumb)]]
    folder_id <- current_folder$id
    folder_name <- current_folder$name
  } else {
    showNotification("Please select a folder first", type = "warning")
    return()
  }
  
  showNotification(paste("📥 Importing JSON files from:", folder_name), type = "message", duration = 5)
  
  result <- import_json_from_folder(folder_id)
  if (result$success) {
    values$studies <- result$data
    values$current_index <- 1
    values$selected_folder_id <- folder_id
    
    # Clear folder browser
    values$available_folders <- NULL
    values$folder_breadcrumb <- list()
    
    showNotification(result$message, type = "message")
  } else {
    showNotification(result$message, type = "error")
  }
})

# ==================== SAVE RESULTS ====================

# Save results back to Google Drive
observeEvent(input$save_results, {
  req(values$authenticated, is_admin(values$user_role))
  req(!is.null(values$studies), !is.null(values$selected_folder_id))
  
  showNotification("💾 Saving results to Google Drive...", type = "message", duration = 3)
  
  result <- save_results_to_gdrive(values$studies, values$selected_folder_id)
  showNotification(result$message, type = if(result$success) "message" else "error")
})