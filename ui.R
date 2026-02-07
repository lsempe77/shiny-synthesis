# ui.R - User Interface Components
# Define all UI elements and layouts

# ==================== UI COMPONENT CREATORS (Define first) ====================

create_folder_browser_ui <- function() {
  tagList(
    div(style = "background-color: #f8f9fa; padding: 15px; border-radius: 5px; margin-bottom: 15px;",
        h5("📋 Instructions:"),
        tags$ul(
          tags$li("Click 'Browse Folders' to navigate your Google Drive"),
          tags$li("Navigate to the folder containing your JSON files"),
          tags$li("Click 'Import JSON Files' to load all JSON files from that folder")
        )
    ),
    
    # Folder browser button
    actionButton("browse_folders", "🗂️ Browse Google Drive Folders", 
                 icon = icon("folder"), class = "btn-primary", style = "margin-bottom: 15px;"),
    
    # Folder navigation interface
    conditionalPanel(
      condition = "output.show_folder_browser",
      div(style = "border: 1px solid #ddd; padding: 15px; border-radius: 5px; background-color: #f9f9f9;",
          
          # Breadcrumb navigation
          div(style = "margin-bottom: 10px;",
              h5("📂 Current Location:", style = "margin-bottom: 5px;"),
              textOutput("current_location"),
              div(style = "margin-top: 10px;",
                  conditionalPanel(
                    condition = "output.can_go_back",
                    actionButton("go_back", "⬅️ Back", class = "btn-secondary btn-sm", style = "margin-right: 10px;")
                  ),
                  actionButton("refresh_folder", "🔄 Refresh", class = "btn-info btn-sm")
              )
          ),
          
          # Folder list
          h5("📁 Select Folder:"),
          DT::dataTableOutput("folders_table", height = "300px"),
          
          br(),
          # Action buttons
          div(style = "text-align: center;",
              actionButton("open_folder", "📂 Open Folder", class = "btn-info", style = "margin-right: 10px;"),
              actionButton("select_this_folder", "✅ Use This Folder", class = "btn-success", style = "margin-right: 10px;"),
              actionButton("import_from_folder", "📥 Import JSON Files", class = "btn-warning", style = "margin-right: 10px;"),
              actionButton("cancel_folder_selection", "❌ Cancel", class = "btn-secondary")
          )
      )
    )
  )
}

create_study_navigation <- function() {
  fluidRow(
    column(6, h4(textOutput("study_counter"))),
    column(6, 
           div(style = "text-align: right;",
               actionButton("prev_study", "", icon = icon("chevron-left"), class = "btn-outline-secondary"),
               actionButton("next_study", "", icon = icon("chevron-right"), class = "btn-outline-secondary")
           )
    )
  )
}

create_review_actions <- function() {
  box(width = NULL, title = "Review Actions", status = "warning",
      div(style = "text-align: center;",
          actionButton("approve", "✅ Approve", icon = icon("check"), 
                       class = "btn-success", style = "margin: 5px; width: 120px;"),
          br(),
          actionButton("disapprove", "❌ Disapprove", icon = icon("times"), 
                       class = "btn-danger", style = "margin: 5px; width: 120px;"),
          br(),
          actionButton("reset_status", "🔄 Reset", icon = icon("undo"), 
                       class = "btn-warning", style = "margin: 5px; width: 120px;")
      ),
      hr(),
      h5("Current Status:", style = "text-align: center;"),
      div(style = "text-align: center; padding: 10px;", 
          div(id = "status_display", textOutput("current_status")))
  )
}

create_metadata_display <- function() {
  box(width = NULL, title = "Study Metadata", status = "info",
      conditionalPanel(
        condition = "output.has_data",
        div(style = "max-height: 300px; overflow-y: auto;",
            tableOutput("metadata_table"))
      )
  )
}

# ==================== TAB CREATORS ====================

create_review_tab <- function() {
  tabItem(tabName = "review",
          
          # Admin upload section
          conditionalPanel(condition = "output.is_admin",
                           fluidRow(
                             box(width = 12, title = "📁 Import from Google Drive", status = "primary",
                                 create_folder_browser_ui()
                             )
                           )
          ),
          
          # Google Drive status for all users
          fluidRow(
            box(width = 12, title = "☁️ Google Drive Status", status = "info",
                textOutput("gdrive_status"),
                br(),
                conditionalPanel(condition = "output.is_admin && output.has_data",
                                 actionButton("save_results", "💾 Save Results to Google Drive", 
                                              icon = icon("save"), class = "btn-success")
                )
            )
          ),
          
          # Study review interface
          conditionalPanel(condition = "output.has_data",
                           fluidRow(
                             column(8,
                                    box(width = NULL, title = "Study Details", status = "success",
                                        create_study_navigation(),
                                        hr(),
                                        uiOutput("study_fields")
                                    )
                             ),
                             
                             column(4,
                                    create_review_actions(),
                                    create_metadata_display()
                             )
                           )
          )
  )
}

create_dashboard_tab <- function() {
  tabItem(tabName = "dashboard",
          fluidRow(
            valueBoxOutput("total_studies"),
            valueBoxOutput("approved_studies"), 
            valueBoxOutput("pending_studies")
          ),
          
          fluidRow(
            box(width = 6, title = "Status Distribution", status = "primary",
                plotlyOutput("status_plot")
            ),
            box(width = 6, title = "Studies by Sector", status = "info", 
                plotlyOutput("sector_plot")
            )
          ),
          
          fluidRow(
            box(width = 12, title = "Studies Overview", status = "warning",
                DT::dataTableOutput("studies_table")
            )
          )
  )
}

create_export_tab <- function() {
  tabItem(tabName = "export",
          fluidRow(
            box(width = 12, title = "Export Options", status = "primary",
                h4("Download Reviewed Data"),
                p("Export your reviewed studies in various formats:"),
                br(),
                downloadButton("download_json", "Download as JSON", class = "btn-info"),
                br(), br(),
                downloadButton("download_csv", "Download as CSV", class = "btn-success"),
                br(), br(),
                downloadButton("download_approved", "Download Approved Only (JSON)", class = "btn-primary")
            )
          )
  )
}

# ==================== AUTHENTICATION UI ====================

auth_ui <- fluidPage(
  tags$head(tags$style(HTML(APP_CSS))),
  
  div(class = "auth-container",
      h2("Impact Evaluation Reviewer", class = "auth-title"),
      p("Access for 3ie Impact team members", class = "auth-subtitle"),
      
      textInput("email", "Email Address:", placeholder = "yourname@3ieimpact.org"),
      textInput("name", "Your Name:", placeholder = "Full Name"),
      
      actionButton("login", "Access Review System", class = "btn-auth"),
      
      conditionalPanel(
        condition = "output.show_error",
        div(style = "color: #e74c3c; text-align: center; margin-top: 15px;",
            textOutput("error_message"))
      ),
      
      div(class = "auth-footer",
          style = "text-align: center; margin-top: 30px; font-size: 12px; color: #95a5a6;",
          "Admin: lsempe@3ieimpact.org • Reviewers: @3ieimpact.org domain")
  )
)

# ==================== MAIN APPLICATION UI ====================

main_ui <- dashboardPage(
  
  # Header
  dashboardHeader(
    title = "Impact Evaluation Study Reviewer",
    tags$li(class = "dropdown", 
            actionLink("logout", "Logout", icon = icon("sign-out-alt"), 
                       style = "color: white; padding: 15px;"))
  ),
  
  # Sidebar
  dashboardSidebar(
    div(style = "padding: 15px; color: white; border-bottom: 1px solid #444;",
        h5(textOutput("welcome_user"), style = "margin: 0; color: #ecf0f1;")
    ),
    sidebarMenu(
      menuItem("Review Studies", tabName = "review", icon = icon("clipboard-check")),
      menuItem("Dashboard", tabName = "dashboard", icon = icon("chart-line")),
      conditionalPanel(condition = "output.is_admin", 
                       menuItem("Export Results", tabName = "export", icon = icon("download")))
    )
  ),
  
  # Main content
  dashboardBody(
    useShinyjs(),
    tags$head(tags$style(HTML(APP_CSS))),
    
    tabItems(
      # Review Studies Tab
      create_review_tab(),
      
      # Dashboard Tab  
      create_dashboard_tab(),
      
      # Export Tab
      create_export_tab()
    )
  )
)

# ==================== MAIN UI ROUTING ====================

# Main UI routing function
ui <- uiOutput("page")