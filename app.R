# app.R - Main Application Entry Point
# Impact Evaluation Study Reviewer

# Load required libraries
library(shiny)
library(shinydashboard)
library(DT)
library(jsonlite)
library(dplyr)
library(shinyWidgets)
library(plotly)
library(digest)
library(shinyjs)

APP_CSS <- "
  body {
    background-color: #f9f9f9;
  }
  .box {
    border-radius: 10px;
  }
"
# Check Google Drive packages
if (!require("googledrive", quietly = TRUE)) {
  stop("Please install googledrive package: install.packages('googledrive')")
}
if (!require("googlesheets4", quietly = TRUE)) {
  stop("Please install googlesheets4 package: install.packages('googlesheets4')")
}

library(googledrive)
library(googlesheets4)

# Source all module files
source("config.R")
source("auth.R") 
source("gdrive_functions.R")
source("ui.R")
source("server.R")

# Run the application
shinyApp(ui = ui, server = server)
