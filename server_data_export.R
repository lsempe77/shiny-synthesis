# server_data_export.R - Data Export Logic
# Handle data downloads and exports (Admin only)

# ==================== DOWNLOAD HANDLERS ====================

# Download all data as JSON
output$download_json <- downloadHandler(
  filename = function() {
    paste0("reviewed_studies_", Sys.Date(), ".json")
  },
  content = function(file) {
    # Check admin permissions
    req(values$authenticated, is_admin(values$user_role))
    req(values$studies)
    
    tryCatch({
      # Export with metadata
      export_data <- values$studies
      export_data$export_date <- Sys.Date()
      export_data$export_user <- values$user_email
      
      # Write JSON
      writeLines(toJSON(export_data, pretty = TRUE), file)
      
    }, error = function(e) {
      # Write error to file if export fails
      writeLines(paste("Export error:", e$message), file)
    })
  }
)

# Download all data as CSV
output$download_csv <- downloadHandler(
  filename = function() {
    paste0("reviewed_studies_", Sys.Date(), ".csv")
  },
  content = function(file) {
    # Check admin permissions
    req(values$authenticated, is_admin(values$user_role))
    req(values$studies)
    
    tryCatch({
      # Export with metadata
      export_data <- values$studies
      export_data$export_date <- Sys.Date()
      export_data$export_user <- values$user_email
      
      # Write CSV
      write.csv(export_data, file, row.names = FALSE, na = "")
      
    }, error = function(e) {
      # Write error message if export fails
      error_df <- data.frame(Error = paste("Export error:", e$message))
      write.csv(error_df, file, row.names = FALSE)
    })
  }
)

# Download approved studies only as JSON
output$download_approved <- downloadHandler(
  filename = function() {
    paste0("approved_studies_", Sys.Date(), ".json")
  },
  content = function(file) {
    # Check admin permissions
    req(values$authenticated, is_admin(values$user_role))
    req(values$studies)
    
    tryCatch({
      # Filter for approved studies only
      approved_data <- values$studies[values$studies$status == "approved", ]
      
      if (nrow(approved_data) == 0) {
        # No approved studies
        writeLines('{"message": "No approved studies found"}', file)
        return()
      }
      
      # Add export metadata
      approved_data$export_date <- Sys.Date()
      approved_data$export_user <- values$user_email
      approved_data$export_type <- "approved_only"
      
      # Write JSON
      writeLines(toJSON(approved_data, pretty = TRUE), file)
      
    }, error = function(e) {
      # Write error to file if export fails
      writeLines(paste0('{"error": "', e$message, '"}'), file)
    })
  }
)

# ==================== EXPORT STATISTICS ====================

# Helper function to get export statistics
get_export_stats <- reactive({
  if (is.null(values$studies)) {
    return(list(
      total = 0,
      approved = 0,
      disapproved = 0,
      pending = 0,
      reviewed_by_user = 0
    ))
  }
  
  list(
    total = nrow(values$studies),
    approved = sum(values$studies$status == "approved", na.rm = TRUE),
    disapproved = sum(values$studies$status == "disapproved", na.rm = TRUE),
    pending = sum(values$studies$status == "pending", na.rm = TRUE),
    reviewed_by_user = sum(values$studies$reviewer_email == values$user_email, na.rm = TRUE)
  )
})