# server_dashboard.R - Dashboard Logic
# Handle dashboard statistics and visualizations

# ==================== VALUE BOXES ====================

# Total studies
output$total_studies <- renderValueBox({
  count <- if (!is.null(values$studies)) nrow(values$studies) else 0
  valueBox(
    value = count, 
    subtitle = "Total Studies", 
    icon = icon("file-alt"),
    color = "blue"
  )
})

# Approved studies
output$approved_studies <- renderValueBox({
  count <- if (!is.null(values$studies)) {
    sum(values$studies$status == "approved", na.rm = TRUE)
  } else {
    0
  }
  valueBox(
    value = count, 
    subtitle = "Approved", 
    icon = icon("check-circle"),
    color = "green"
  )
})

# Pending studies
output$pending_studies <- renderValueBox({
  count <- if (!is.null(values$studies)) {
    sum(values$studies$status == "pending", na.rm = TRUE)
  } else {
    0
  }
  valueBox(
    value = count, 
    subtitle = "Pending", 
    icon = icon("clock"),
    color = "yellow"
  )
})

# ==================== VISUALIZATIONS ====================

# Status distribution plot
output$status_plot <- renderPlotly({
  req(values$studies)
  
  tryCatch({
    # Calculate status counts
    status_counts <- table(values$studies$status)
    
    # Create plotly bar chart
    p <- plot_ly(
      x = names(status_counts), 
      y = as.numeric(status_counts), 
      type = "bar",
      marker = list(
        color = c("approved" = "#28a745", "disapproved" = "#dc3545", "pending" = "#ffc107")[names(status_counts)]
      )
    ) %>%
      layout(
        title = "Status Distribution",
        xaxis = list(title = "Status"),
        yaxis = list(title = "Count"),
        showlegend = FALSE
      )
    
    return(p)
    
  }, error = function(e) {
    # Return empty plot on error
    plot_ly() %>%
      layout(title = "Error loading status chart")
  })
})

# Studies by sector plot
output$sector_plot <- renderPlotly({
  req(values$studies)
  
  tryCatch({
    # Check if sector column exists
    if (!"sector" %in% names(values$studies)) {
      return(plot_ly() %>% layout(title = "No sector data available"))
    }
    
    # Calculate sector counts (excluding NA)
    sector_data <- values$studies[!is.na(values$studies$sector) & values$studies$sector != "", ]
    
    if (nrow(sector_data) == 0) {
      return(plot_ly() %>% layout(title = "No sector data available"))
    }
    
    sector_counts <- table(sector_data$sector)
    
    # Create pie chart
    p <- plot_ly(
      labels = names(sector_counts), 
      values = as.numeric(sector_counts), 
      type = "pie",
      textinfo = "label+percent",
      textposition = "inside"
    ) %>%
      layout(
        title = "Studies by Sector",
        showlegend = TRUE
      )
    
    return(p)
    
  }, error = function(e) {
    # Return empty plot on error
    plot_ly() %>%
      layout(title = "Error loading sector chart")
  })
})

# ==================== STUDIES TABLE ====================

# Studies overview table
output$studies_table <- DT::renderDataTable({
  req(values$studies)
  
  tryCatch({
    # Select columns to display
    display_cols <- c("entity_id", "country", "sector", "year", "evaluation_method", "status", "reviewer")
    available_cols <- intersect(display_cols, names(values$studies))
    
    if (length(available_cols) == 0) {
      return(data.frame(Message = "No data to display"))
    }
    
    display_data <- values$studies[, available_cols, drop = FALSE]
    
    # Clean up data for display
    display_data <- display_data %>%
      mutate_all(function(x) {
        ifelse(is.na(x) | x == "", "N/A", as.character(x))
      })
    
    # Create datatable
    DT::datatable(
      display_data,
      options = list(
        pageLength = 10,
        scrollX = TRUE,
        searchHighlight = TRUE,
        dom = 'Bfrtip',
        buttons = c('copy', 'csv', 'excel')
      ),
      rownames = FALSE,
      filter = 'top'
    ) %>%
      formatStyle(
        "status",
        backgroundColor = styleEqual(
          c("approved", "disapproved", "pending"),
          c("#d4edda", "#f8d7da", "#fff3cd")
        )
      )
    
  }, error = function(e) {
    # Return error message in table format
    DT::datatable(
      data.frame(Error = paste("Could not load studies table:", e$message)),
      options = list(dom = 't'),
      rownames = FALSE
    )
  })
})