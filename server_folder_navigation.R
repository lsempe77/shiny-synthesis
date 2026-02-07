# server_folder_navigation.R - Folder Navigation Logic
# Handle Google Drive folder browsing and navigation

# ==================== FOLDER BROWSING ====================

# Browse folders - start from root
observeEvent(input$browse_folders, {
  req(values$authenticated, is_admin(values$user_role))
  
  values$current_folder_id <- "root"
  values$folder_breadcrumb <- list(list(name = "Root", id = "root"))
  
  showNotification("🔍 Opening Google Drive browser...", type = "message", duration = 2)
  
  result <- browse_gdrive_folders("root")
  if (result$success) {
    values$available_folders <- result$folders
  } else {
    showNotification(result$message, type = "error")
  }
})

# Navigate into a folder
observeEvent(input$open_folder, {
  req(length(input$folders_table_rows_selected) > 0)
  
  selected_row <- input$folders_table_rows_selected[1]
  folder_id <- values$available_folders$id[selected_row]
  folder_name <- values$available_folders$name[selected_row]
  
  showNotification(paste("📂 Opening folder:", folder_name), type = "message", duration = 2)
  
  # Add to breadcrumb
  values$folder_breadcrumb <- append(values$folder_breadcrumb, 
                                     list(list(name = folder_name, id = folder_id)))
  values$current_folder_id <- folder_id
  
  result <- browse_gdrive_folders(folder_id)
  if (result$success) {
    values$available_folders <- result$folders
  } else {
    showNotification(result$message, type = "error")
  }
})

# Go back to parent folder
observeEvent(input$go_back, {
  if (length(values$folder_breadcrumb) > 1) {
    # Remove current folder from breadcrumb
    values$folder_breadcrumb <- values$folder_breadcrumb[-length(values$folder_breadcrumb)]
    
    # Get parent folder
    parent_folder <- values$folder_breadcrumb[[length(values$folder_breadcrumb)]]
    values$current_folder_id <- parent_folder$id
    
    showNotification(paste("⬅️ Going back to:", parent_folder$name), type = "message", duration = 2)
    
    result <- browse_gdrive_folders(parent_folder$id)
    if (result$success) {
      values$available_folders <- result$folders
    } else {
      showNotification(result$message, type = "error")
    }
  }
})

# Refresh current folder
observeEvent(input$refresh_folder, {
  showNotification("🔄 Refreshing folder contents...", type = "message", duration = 2)
  
  result <- browse_gdrive_folders(values$current_folder_id)
  if (result$success) {
    values$available_folders <- result$folders
  } else {
    showNotification(result$message, type = "error")
  }
})

# ==================== UI OUTPUTS ====================

# Show folder browser
output$show_folder_browser <- reactive({
  !is.null(values$available_folders)
})
outputOptions(output, "show_folder_browser", suspendWhenHidden = FALSE)

# Show back button
output$can_go_back <- reactive({
  length(values$folder_breadcrumb) > 1
})
outputOptions(output, "can_go_back", suspendWhenHidden = FALSE)

# Current location display
output$current_location <- renderText({
  tryCatch({
    if (length(values$folder_breadcrumb) > 0) {
      folder_names <- sapply(values$folder_breadcrumb, function(x) {
        if (is.list(x) && "name" %in% names(x)) {
          as.character(x$name)
        } else {
          "Unknown"
        }
      })
      paste(folder_names, collapse = " > ")
    } else {
      "Root"
    }
  }, error = function(e) {
    "Error loading location"
  })
})

# Folders table
output$folders_table <- DT::renderDataTable({
  req(values$available_folders)
  
  display_data <- values$available_folders[, "name", drop = FALSE]
  
  DT::datatable(
    display_data,
    selection = "single",
    options = list(
      pageLength = 15,
      searching = TRUE,
      scrollY = "250px",
      scrollCollapse = TRUE,
      dom = 'ft'  # Only show filter and table
    ),
    rownames = FALSE
  )
})

# ==================== FOLDER SELECTION ====================

# Select current folder for import
observeEvent(input$select_this_folder, {
  if (length(values$folder_breadcrumb) > 0) {
    current_folder <- values$folder_breadcrumb[[length(values$folder_breadcrumb)]]
    values$selected_folder_id <- current_folder$id
    
    showNotification(paste("✅ Selected folder:", current_folder$name), type = "message")
  }
})

# Cancel folder selection
observeEvent(input$cancel_folder_selection, {
  values$available_folders <- NULL
  values$folder_breadcrumb <- list()
  values$current_folder_id <- "root"
})