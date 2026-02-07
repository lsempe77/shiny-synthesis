# gdrive_functions.R - Google Drive Integration Functions
# Handle all Google Drive operations

# ==================== INITIALIZATION ====================

# Initialize Google Drive connection
init_gdrive <- function() {
  tryCatch({
    # Set up authentication
    options(gargle_oauth_cache = GDRIVE_AUTH_CACHE)
    options(gargle_oauth_email = TRUE)
    
    # Authenticate
    googledrive::drive_auth(cache = GDRIVE_AUTH_CACHE)
    googlesheets4::gs4_auth(token = googledrive::drive_token())
    
    return(list(success = TRUE, message = "✅ Connected to Google Drive"))
    
  }, error = function(e) {
    return(list(success = FALSE, message = paste("❌ Connection failed:", e$message)))
  })
}

# ==================== FOLDER BROWSING ====================

# Browse and navigate Google Drive folders interactively
browse_gdrive_folders <- function(parent_folder_id = "root") {
  tryCatch({
    message(paste("📂 Opening folder:", parent_folder_id))
    
    # Get current folder
    if (parent_folder_id == "root") {
      current_folder <- googledrive::drive_get(googledrive::as_id("root"))
      message("📁 Browsing root directory...")
    } else {
      current_folder <- googledrive::drive_get(googledrive::as_id(parent_folder_id))
      message(paste("📁 Browsing folder:", current_folder$name))
    }
    
    # Get folders in this directory only
    folder_contents <- googledrive::drive_ls(
      path = current_folder,
      type = "folder",
      verbose = FALSE
    )
    
    # Limit results for better performance
    if (nrow(folder_contents) > MAX_FOLDERS_PER_DIRECTORY) {
      folder_contents <- folder_contents[1:MAX_FOLDERS_PER_DIRECTORY, ]
      message(paste("⚠️ Showing first", MAX_FOLDERS_PER_DIRECTORY, "folders only"))
    }
    
    message(paste("🔍 Found", nrow(folder_contents), "folders"))
    
    if (nrow(folder_contents) > 0) {
      # Create folder list with parent info
      folder_list <- data.frame(
        name = folder_contents$name,
        id = folder_contents$id,
        parent_id = parent_folder_id,
        stringsAsFactors = FALSE
      )
      
      # Sort folders by name
      folder_list <- folder_list[order(folder_list$name), ]
      
      return(list(
        success = TRUE, 
        folders = folder_list, 
        current_folder_id = parent_folder_id,
        current_folder_name = if(parent_folder_id == "root") "Root" else current_folder$name
      ))
    } else {
      return(list(
        success = TRUE, 
        folders = data.frame(name = character(0), id = character(0), parent_id = character(0)), 
        current_folder_id = parent_folder_id,
        current_folder_name = if(parent_folder_id == "root") "Root" else current_folder$name,
        message = "No folders found in this directory"
      ))
    }
    
  }, error = function(e) {
    message(paste("❌ Error:", e$message))
    return(list(success = FALSE, message = paste("Error browsing folder:", e$message)))
  })
}

# ==================== DATA IMPORT ====================

# Import all JSON files from selected folder
import_json_from_folder <- function(folder_id) {
  tryCatch({
    message(paste("📂 Accessing folder with ID:", folder_id))
    
    # Get the specific folder object
    target_folder <- googledrive::drive_get(googledrive::as_id(folder_id))
    message(paste("📁 Folder name:", target_folder$name))
    
    # Get files from this specific folder only
    folder_files <- googledrive::drive_ls(
      path = target_folder,
      verbose = FALSE
    )
    
    message(paste("📊 Found", nrow(folder_files), "total files in this folder"))
    
    # Filter for JSON files only
    json_files <- folder_files[grepl("\\.json$", folder_files$name, ignore.case = TRUE), ]
    
    # Limit processing for performance
    if (nrow(json_files) > MAX_JSON_FILES_TO_PROCESS) {
      json_files <- json_files[1:MAX_JSON_FILES_TO_PROCESS, ]
      message(paste("⚠️ Processing first", MAX_JSON_FILES_TO_PROCESS, "JSON files only"))
    }
    
    message(paste("🔍 Found", nrow(json_files), "JSON files to process"))
    
    if (nrow(json_files) == 0) {
      return(list(success = FALSE, message = paste("No JSON files found in folder:", target_folder$name)))
    }
    
    # Process files
    result <- process_json_files(json_files, target_folder$name)
    return(result)
    
  }, error = function(e) {
    message(paste("❌ Import error:", e$message))
    return(list(success = FALSE, message = paste("Import error:", e$message)))
  })
}

# Process individual JSON files
process_json_files <- function(json_files, folder_name) {
  tryCatch({
    # Log which files we found
    message("📋 JSON files found:")
    for (i in 1:min(10, nrow(json_files))) {  # Show first 10
      message(paste("  •", json_files$name[i]))
    }
    if (nrow(json_files) > 10) {
      message(paste("  ... and", nrow(json_files) - 10, "more files"))
    }
    
    all_studies <- list()  # Use list for safer merging
    processed_files <- 0
    
    # Download and process each JSON file
    for (i in 1:nrow(json_files)) {
      file_name <- json_files$name[i]
      file_obj <- json_files[i, ]
      
      if (i %% 10 == 0) {  # Progress update every 10 files
        message(paste("📊 Progress:", i, "of", nrow(json_files), "files processed"))
      }
      
      tryCatch({
        # Download and process file
        file_data <- download_and_parse_json(file_obj, file_name, folder_name)
        
        if (!is.null(file_data) && nrow(file_data) > 0) {
          all_studies[[length(all_studies) + 1]] <- file_data
          processed_files <- processed_files + 1
        }
        
      }, error = function(e) {
        message(paste("  ❌ Error processing", file_name, ":", e$message))
      })
    }
    
    # Merge all datasets
    if (length(all_studies) > 0) {
      final_data <- merge_study_datasets(all_studies)
      
      if (!is.null(final_data)) {
        message(paste("🎉 Import complete:", nrow(final_data), "total studies"))
        
        return(list(
          success = TRUE, 
          data = final_data,
          message = paste("✅ Imported", nrow(final_data), "studies from", processed_files, "JSON files in folder:", folder_name)
        ))
      }
    }
    
    return(list(success = FALSE, message = paste("No valid data found in JSON files from folder:", folder_name)))
    
  }, error = function(e) {
    message(paste("❌ Processing error:", e$message))
    return(list(success = FALSE, message = paste("Processing error:", e$message)))
  })
}

# Download and parse individual JSON file
download_and_parse_json <- function(file_obj, file_name, folder_name) {
  # Download file
  temp_file <- tempfile(fileext = ".json")
  googledrive::drive_download(
    file = file_obj,
    path = temp_file,
    overwrite = TRUE,
    verbose = FALSE
  )
  
  # Read JSON data
  json_data <- fromJSON(temp_file)
  unlink(temp_file)
  
  # Convert to data frame if needed
  if (!is.data.frame(json_data)) {
    if (is.list(json_data) && length(json_data) > 0) {
      if (all(sapply(json_data, is.list))) {
        json_data <- do.call(rbind.data.frame, lapply(json_data, function(x) {
          as.data.frame(x, stringsAsFactors = FALSE, check.names = FALSE)
        }))
      } else {
        json_data <- as.data.frame(json_data, stringsAsFactors = FALSE, check.names = FALSE)
      }
    } else {
      json_data <- as.data.frame(json_data, stringsAsFactors = FALSE, check.names = FALSE)
    }
  }
  
  if (nrow(json_data) > 0) {
    # Add source file info safely
    json_data[["source_file"]] <- file_name
    json_data[["source_folder"]] <- folder_name
    json_data[["import_date"]] <- as.character(Sys.Date())
    
    return(json_data)
  }
  
  return(NULL)
}

# Merge multiple study datasets safely
merge_study_datasets <- function(all_studies) {
  tryCatch({
    message("🔗 Combining all datasets...")
    
    # Get all unique column names
    all_columns <- unique(unlist(lapply(all_studies, names)))
    message(paste("📊 Total unique columns found:", length(all_columns)))
    
    # Standardize each dataset to have all columns
    standardized_studies <- lapply(all_studies, function(df) {
      missing_cols <- setdiff(all_columns, names(df))
      if (length(missing_cols) > 0) {
        for (col in missing_cols) {
          df[[col]] <- NA
        }
      }
      return(df[, all_columns])
    })
    
    # Combine all standardized datasets
    final_data <- do.call(rbind, standardized_studies)
    
    # Add review tracking fields
    final_data[["status"]] <- "pending"
    final_data[["reviewer"]] <- ""
    final_data[["reviewer_email"]] <- ""
    final_data[["review_date"]] <- as.character(Sys.Date())
    
    return(final_data)
    
  }, error = function(e) {
    message(paste("❌ Error merging datasets:", e$message))
    return(NULL)
  })
}

# ==================== DATA CLEANUP ====================

# Delete JSON files from a specific folder (for testing)
delete_json_from_folder <- function(folder_id) {
  tryCatch({
    message(paste("🗑️ Starting cleanup in folder ID:", folder_id))
    
    # Get the specific folder object
    target_folder <- googledrive::drive_get(googledrive::as_id(folder_id))
    message(paste("📁 Target folder:", target_folder$name))
    
    # Get all JSON files from this specific folder only
    folder_files <- googledrive::drive_ls(
      path = target_folder,
      verbose = FALSE
    )
    
    # Filter for JSON files only
    json_files <- folder_files[grepl("\\.json$", folder_files$name, ignore.case = TRUE), ]
    
    message(paste("🔍 Found", nrow(json_files), "JSON files to delete"))
    
    if (nrow(json_files) == 0) {
      return(list(success = TRUE, message = "No JSON files found to delete"))
    }
    
    # Delete each JSON file
    deleted_count <- 0
    for (i in 1:nrow(json_files)) {
      file_name <- json_files$name[i]
      file_obj <- json_files[i, ]
      
      tryCatch({
        googledrive::drive_trash(file_obj)
        message(paste("🗑️ Deleted:", file_name))
        deleted_count <- deleted_count + 1
      }, error = function(e) {
        message(paste("❌ Failed to delete", file_name, ":", e$message))
      })
    }
    
    message(paste("✅ Cleanup complete:", deleted_count, "files deleted"))
    
    return(list(
      success = TRUE,
      message = paste("✅ Deleted", deleted_count, "JSON files from folder:", target_folder$name)
    ))
    
  }, error = function(e) {
    message(paste("❌ Cleanup error:", e$message))
    return(list(success = FALSE, message = paste("Cleanup error:", e$message)))
  })
}

# Empty trash (permanently delete files)
empty_drive_trash <- function() {
  tryCatch({
    message("🗑️ Emptying Google Drive trash...")
    googledrive::drive_empty_trash()
    
    return(list(success = TRUE, message = "✅ Google Drive trash emptied"))
    
  }, error = function(e) {
    message(paste("❌ Error emptying trash:", e$message))
    return(list(success = FALSE, message = paste("Error emptying trash:", e$message)))
  })
}

# Save results back to Google Drive
save_results_to_gdrive <- function(data, folder_id) {
  tryCatch({
    message(paste("💾 Saving results to folder ID:", folder_id))
    
    # Get the specific folder object
    target_folder <- googledrive::drive_get(googledrive::as_id(folder_id))
    message(paste("📁 Target folder:", target_folder$name))
    
    # Create temporary file
    temp_file <- tempfile(fileext = ".rds")
    saveRDS(data, temp_file)
    
    # Create timestamped filename
    result_file_name <- paste0("reviewed_studies_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".rds")
    
    message(paste("📤 Uploading as:", result_file_name))
    
    # Upload to the specific folder
    googledrive::drive_upload(
      media = temp_file,
      path = target_folder,
      name = result_file_name,
      overwrite = FALSE
    )
    
    unlink(temp_file)
    message("✅ Save complete")
    
    return(list(
      success = TRUE, 
      message = paste("✅ Results saved as:", result_file_name, "in folder:", target_folder$name)
    ))
    
  }, error = function(e) {
    message(paste("❌ Save error:", e$message))
    return(list(success = FALSE, message = paste("Save error:", e$message)))
  })
}