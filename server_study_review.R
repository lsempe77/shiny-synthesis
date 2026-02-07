# server_study_review.R - Study Review Logic with Field-Level Approval
# Handle study navigation, display, and field-level review actions

# ==================== STUDY NAVIGATION ====================

# Get current study safely
current_study <- reactive({
  if (is.null(values$studies) || nrow(values$studies) == 0) {
    return(NULL)
  }
  
  if (values$current_index > nrow(values$studies)) {
    values$current_index <- 1
  }
  
  return(values$studies[values$current_index, ])
})

# Navigation - next study
observeEvent(input$next_study, {
  if (!is.null(values$studies) && values$current_index < nrow(values$studies)) {
    values$current_index <- values$current_index + 1
  }
})

# Navigation - previous study
observeEvent(input$prev_study, {
  if (!is.null(values$studies) && values$current_index > 1) {
    values$current_index <- values$current_index - 1
  }
})

# Study counter display
output$study_counter <- renderText({
  tryCatch({
    if (!is.null(values$studies) && nrow(values$studies) > 0) {
      paste("Study", values$current_index, "of", nrow(values$studies))
    } else {
      "No studies loaded"
    }
  }, error = function(e) {
    "Error loading study count"
  })
})

# ==================== FIELD-LEVEL STUDY DISPLAY ====================

# Display study fields with individual approval/disapproval
output$study_fields <- renderUI({
  tryCatch({
    study <- current_study()
    
    if (is.null(study)) {
      return(div(h4("No study data available")))
    }
    
    # Initialize field-level status columns if they don't exist
    if (values$current_index == 1 && !paste0(REVIEWABLE_FIELDS[1], "_status") %in% names(values$studies)) {
      values$studies <- initialize_field_status_columns(values$studies)
    }
    
    # Filter fields to display
    display_fields <- setdiff(names(study), SYSTEM_FIELDS)
    
    # Remove field-level status columns from display (we'll show them as badges)
    field_status_cols <- paste0(rep(REVIEWABLE_FIELDS, each = 3), 
                                c("_status", "_reviewer", "_review_date"))
    display_fields <- setdiff(display_fields, field_status_cols)
    
    # Create UI elements for each field
    field_elements <- lapply(display_fields, function(field) {
      tryCatch({
        # Safely get field value
        value <- study[[field]]
        if (is.null(value) || length(value) == 0) {
          value <- "No data"
        } else {
          value <- as.character(value)[1]
          if (is.na(value) || value == "") {
            value <- "No data"
          }
        }
        
        # Create title
        title <- tools::toTitleCase(gsub("_", " ", field))
        
        # Check if this field can be reviewed
        is_reviewable <- field %in% REVIEWABLE_FIELDS
        
        if (is_reviewable) {
          # Get field-level status and reason
          status_col <- get_field_status_col(field)
          reviewer_col <- get_field_reviewer_col(field)
          reason_col <- get_field_reason_col(field)

          field_status <- if (status_col %in% names(study)) study[[status_col]] else "pending"
          field_reviewer <- if (reviewer_col %in% names(study)) study[[reviewer_col]] else ""
          disapproval_reason <- if (reason_col %in% names(study)) study[[reason_col]] else ""

          # Determine field styling based on status
          field_class <- switch(field_status,
                                "approved" = "field-approved",
                                "disapproved" = "field-disapproved",
                                "needs_revision" = "field-disapproved",
                                "field-pending"
          )

          badge_class <- switch(field_status,
                                "approved" = "badge-approved",
                                "disapproved" = "badge-disapproved", 
                                "needs_revision" = "badge-disapproved",
                                "badge-pending"
          )

          # Create badge text with reason if disapproved
          badge_text <- if (field_status == "disapproved" && disapproval_reason != "") {
            paste0(field_status, " (", DISAPPROVAL_REASONS[[disapproval_reason]]$label, ")")
          } else {
            field_status
          }

          # Create reviewable field with actions
          div(
            fluidRow(
              column(8, h5(title)),
              column(4, 
                     div(style = "text-align: right; margin-top: 5px;",
                         span(badge_text, class = paste("field-status-badge", badge_class))
                     )
              )
            ),
            div(
              class = field_class,
              style = "padding: 15px; border-radius: 5px; margin-bottom: 15px; min-height: 60px;",
              p(value, style = "margin: 0 0 10px 0; white-space: pre-wrap; word-wrap: break-word; line-height: 1.4;"),

              # Field-level action buttons
              div(class = "field-actions",
                  actionButton(
                    inputId = paste0("approve_", field),
                    label = NULL,
                    icon = icon("check"),
                    class = "btn-success btn-xs",
                    style = "margin-right: 5px; padding: 2px 8px;",
                    title = "Approve this field"
                  ),
                  actionButton(
                    inputId = paste0("revision_", field),
                    label = NULL,
                    icon = icon("edit"),
                    class = "btn-warning btn-xs",
                    style = "margin-right: 5px; padding: 2px 8px;",
                    title = "Mark for revision"
                  ),
                  actionButton(
                    inputId = paste0("reset_", field),
                    label = NULL,
                    icon = icon("undo"),
                    class = "btn-secondary btn-xs",
                    style = "padding: 2px 8px;",
                    title = "Reset status"
                  ),
                  # Inline disapproval reason buttons
                  tagList(lapply(names(DISAPPROVAL_REASONS), function(reason_key) {
                    reason_info <- DISAPPROVAL_REASONS[[reason_key]]
                    actionButton(
                      inputId = paste0("disapprove_", field, "_", reason_key),
                      label = reason_info$label,
                      icon = icon(reason_info$icon),
                      class = paste("reason-button", reason_info$color),
                      title = reason_info$description,
                      style = "margin: 2px;"
                    )
                  }))
              ),

              # Show reviewer info and disapproval reason only if reviewed and reason exists
              if (!is.null(field_reviewer) && field_reviewer != "") {
                review_text <- paste("Reviewed by:", field_reviewer)
                if (field_status == "disapproved" && !is.null(disapproval_reason) && disapproval_reason != "") {
                  reason_label <- DISAPPROVAL_REASONS[[disapproval_reason]]$label
                  reason_desc <- DISAPPROVAL_REASONS[[disapproval_reason]]$description
                  review_text <- paste(review_text, "| Reason:", reason_label, "-", reason_desc)
                  div(class = "disapproval-info", review_text)
                } else {
                  div(class = "disapproval-info", review_text)
                }
              } else {
                NULL
              }
            )
          )
          
        } else {
          # Non-reviewable field - display only
          div(
            h5(title),
            div(
              style = "background-color: #f8f9fa; padding: 15px; border-radius: 5px; margin-bottom: 15px; min-height: 60px;",
              p(value, style = "margin: 0; white-space: pre-wrap; word-wrap: break-word; line-height: 1.4;")
            )
          )
        }
        
      }, error = function(e) {
        div(
          h5("Error Field"),
          div(
            style = "background-color: #f8d7da; padding: 10px; border-radius: 5px; margin-bottom: 10px;",
            p("Error loading field data", style = "margin: 0; color: #721c24;")
          )
        )
      })
    })
    
    # Return all field elements
    do.call(tagList, field_elements)
    
  }, error = function(e) {
    div(
      h4("Error Loading Study Fields"),
      p("There was an error displaying the study data. Please try refreshing or selecting a different study.",
        style = "color: #721c24;")
    )
  })
})

# ==================== FIELD-LEVEL REVIEW ACTIONS ====================

# Create observers for field-level actions
observe({
  study <- current_study()
  
  if (!is.null(study)) {
    for (field in REVIEWABLE_FIELDS) {
      local({
        field_name <- field
        
        # Approve field
        observeEvent(input[[paste0("approve_", field_name)]], {
          update_field_status(field_name, "approved", "")
        }, ignoreInit = TRUE)
        
        # Show disapproval dropdown
        observeEvent(input[[paste0("show_disapproval_", field_name)]], {
          # Toggle dropdown visibility using JavaScript
          shinyjs::runjs(paste0("$('#disapproval_dropdown_", field_name, "').toggle();"))
        }, ignoreInit = TRUE)
        
        # Cancel disapproval (hide dropdown)
        observeEvent(input[[paste0("cancel_disapproval_", field_name)]], {
          shinyjs::runjs(paste0("$('#disapproval_dropdown_", field_name, "').hide();"))
        }, ignoreInit = TRUE)
        
        # Disapproval with specific reasons
        for (reason_key in names(DISAPPROVAL_REASONS)) {
          local({
            reason <- reason_key
            
            observeEvent(input[[paste0("disapprove_", field_name, "_", reason)]], {
              update_field_status(field_name, "disapproved", reason)
              # Hide dropdown after selection
              shinyjs::runjs(paste0("$('#disapproval_dropdown_", field_name, "').hide();"))
            }, ignoreInit = TRUE)
          })
        }
        
        # Mark for revision
        observeEvent(input[[paste0("revision_", field_name)]], {
          update_field_status(field_name, "needs_revision", "")
        }, ignoreInit = TRUE)
        
        # Reset field status
        observeEvent(input[[paste0("reset_", field_name)]], {
          update_field_status(field_name, "pending", "")
        }, ignoreInit = TRUE)
      })
    }
  }
})

# Helper function to update field status
update_field_status <- function(field_name, new_status, disapproval_reason = "") {
  if (!is.null(values$studies) && values$current_index <= nrow(values$studies)) {
    idx <- values$current_index
    
    # Update field-level columns
    status_col <- get_field_status_col(field_name)
    reviewer_col <- get_field_reviewer_col(field_name)
    date_col <- get_field_date_col(field_name)
    reason_col <- get_field_reason_col(field_name)
    
    # Ensure columns exist
    if (!status_col %in% names(values$studies)) {
      values$studies[[status_col]] <- "pending"
    }
    if (!reviewer_col %in% names(values$studies)) {
      values$studies[[reviewer_col]] <- ""
    }
    if (!date_col %in% names(values$studies)) {
      values$studies[[date_col]] <- ""
    }
    if (!reason_col %in% names(values$studies)) {
      values$studies[[reason_col]] <- ""
    }
    
    # Update the specific field status
    values$studies[[status_col]][idx] <- new_status
    # Update disapproval reason if status is disapproved
    if (new_status == "disapproved") {
      values$studies[[reason_col]][idx] <- disapproval_reason
    } else {
      values$studies[[reason_col]][idx] <- ""
    }
    
    if (new_status != "pending") {
      values$studies[[reviewer_col]][idx] <- values$user_name
      values$studies[[date_col]][idx] <- as.character(Sys.Date())
    } else {
      values$studies[[reviewer_col]][idx] <- ""
      values$studies[[date_col]][idx] <- ""
    }
    
    # Show notification
    field_title <- tools::toTitleCase(gsub("_", " ", field_name))
    status_message <- switch(new_status,
                             "approved" = "✅ approved",
                             "disapproved" = "❌ disapproved", 
                             "needs_revision" = "⚠️ marked for revision",
                             "🔄 reset to pending"
    )
    
    showNotification(paste(field_title, status_message), type = "message")
  }
}

# ==================== OVERALL STUDY STATUS ====================

# Calculate overall study status based on field statuses
get_overall_study_status <- reactive({
  study <- current_study()
  if (is.null(study)) return("NO DATA")
  
  # Get all field statuses
  field_statuses <- sapply(REVIEWABLE_FIELDS, function(field) {
    status_col <- get_field_status_col(field)
    if (status_col %in% names(study)) {
      study[[status_col]]
    } else {
      "pending"
    }
  })
  
  # Calculate overall status
  if (all(field_statuses == "approved")) {
    return("ALL APPROVED")
  } else if (any(field_statuses == "disapproved")) {
    return("SOME DISAPPROVED")
  } else if (any(field_statuses == "needs_revision")) {
    return("NEEDS REVISION")
  } else if (any(field_statuses == "approved")) {
    return("PARTIALLY APPROVED")
  } else {
    return("PENDING")
  }
})

# ==================== LEGACY STUDY-LEVEL ACTIONS (Optional) ====================

# Keep original study-level approve/disapprove for backward compatibility
observeEvent(input$approve, {
  req(current_study())
  
  # Approve all reviewable fields at once
  for (field in REVIEWABLE_FIELDS) {
    update_field_status(field, "approved")
  }
  
  showNotification("✅ All fields approved!", type = "message")
})

observeEvent(input$disapprove, {
  req(current_study())
  
  # Disapprove all reviewable fields at once  
  for (field in REVIEWABLE_FIELDS) {
    update_field_status(field, "disapproved")
  }
  
  showNotification("❌ All fields disapproved!", type = "message")
})

observeEvent(input$reset_status, {
  req(current_study())
  
  # Reset all reviewable fields at once
  for (field in REVIEWABLE_FIELDS) {
    update_field_status(field, "pending")
  }
  
  showNotification("🔄 All fields reset to pending!", type = "message")
})

# ==================== STATUS DISPLAYS ====================

# Metadata table display
output$metadata_table <- renderTable({
  tryCatch({
    study <- current_study()
    
    if (is.null(study)) {
      return(data.frame(Field = "No Data", Value = "No study selected"))
    }
    
    # Helper function to safely get field value
    safe_get <- function(field_name) {
      if (field_name %in% names(study) && !is.null(study[[field_name]]) && length(study[[field_name]]) > 0) {
        value <- study[[field_name]]
        if (!is.na(value) && value != "") {
          return(as.character(value)[1])
        }
      }
      return("N/A")
    }
    
    # Build metadata
    metadata_rows <- list()
    for (field in METADATA_FIELDS) {
      clean_name <- tools::toTitleCase(gsub("_", " ", field))
      metadata_rows[[clean_name]] <- safe_get(field)
    }
    
    data.frame(
      Field = names(metadata_rows),
      Value = unlist(metadata_rows),
      stringsAsFactors = FALSE
    )
    
  }, error = function(e) {
    data.frame(Field = "Error", Value = "Could not load metadata")
  })
}, striped = TRUE, hover = TRUE)

# Current overall status display
output$current_status <- renderText({
  tryCatch({
    get_overall_study_status()
  }, error = function(e) {
    "ERROR"
  })
})