# =============================================================================
# CSV export and universal text CSS helpers
# =============================================================================

# =============================================================================
# CSV EXPORT HELPER FUNCTIONS
# =============================================================================

#' Clean Data for CSV Export
#' 
#' This function cleans data to prevent CSV formatting issues by handling
#' line breaks, quotes, and other problematic characters in text fields.
#' 
#' @param data Data frame to clean
#' @return Cleaned data frame safe for CSV export
#' @export
clean_data_for_csv <- function(data) {
  if (is.null(data) || nrow(data) == 0) {
    return(data)
  }
  
  # Process each character column
  for (col in names(data)) {
    if (is.character(data[[col]])) {
      # Replace newlines, tabs, and carriage returns with spaces
      data[[col]] <- gsub("[\r\n\t]+", " ", data[[col]])
      # Replace multiple spaces with single space
      data[[col]] <- gsub(" +", " ", data[[col]])
      # Trim leading/trailing whitespace
      data[[col]] <- trimws(data[[col]])
    }
  }
  
  return(data)
}

#' Export Data to CSV with Error Handling
#' 
#' This function provides a robust way to export data to CSV with proper
#' error handling, data cleaning, and informative error messages.
#' 
#' @param data Data frame to export
#' @param file File path where CSV should be saved
#' @param clean_data Logical. If TRUE, cleans data before export using clean_data_for_csv()
#' @param row_names Logical. Include row names in CSV? (default: FALSE)
#' @param na_string String to use for NA values (default: empty string)
#' 
#' @return List with success status and message
#' @export
export_csv_safe <- function(data,
                            file,
                            clean_data = TRUE,
                            row_names = FALSE,
                            na_string = "") {
  
  tryCatch({
    # Validate inputs
    if (is.null(data)) {
      return(list(
        success = FALSE,
        message = "No data provided for export",
        rows_exported = 0
      ))
    }
    
    if (nrow(data) == 0) {
      # Create empty CSV with headers
      write.csv(data, file, row.names = row_names, na = na_string)
      return(list(
        success = TRUE,
        message = "Empty CSV file created with headers",
        rows_exported = 0
      ))
    }
    
    # Clean data if requested
    if (clean_data) {
      data <- clean_data_for_csv(data)
    }
    
    # Export to CSV
    write.csv(data, file, row.names = row_names, na = na_string)
    
    return(list(
      success = TRUE,
      message = paste("Successfully exported", nrow(data), "rows to", file),
      rows_exported = nrow(data),
      file_path = file
    ))
    
  }, error = function(e) {
    return(list(
      success = FALSE,
      message = paste("CSV export failed:", e$message),
      rows_exported = 0,
      error_details = e$message
    ))
  })
}

# =============================================================================
# UNIVERSAL CSS HELPER FOR SHINY DASHBOARDS
# =============================================================================

#' Get Universal CSS for Text Size Increase
#' 
#' Returns HTML tags with CSS styling to increase all text sizes by 4px
#' across a Shiny dashboard. This provides consistent text sizing across
#' all MMCD dashboard applications.
#' 
#' Usage:
#' ```r
#' # In your Shiny UI:
#' ui <- dashboardPage(
#'   dashboardHeader(...),
#'   dashboardSidebar(...),
#'   dashboardBody(
#'     get_universal_text_css(),  # Add this line
#'     tabItems(...)
#'   )
#' )
#' ```
#' 
#' @param base_increase Numeric. Base font size increase in pixels (default: 4)
#' @return HTML tags containing CSS styles
#' @export
get_universal_text_css <- function(base_increase = 4) {
  
  # Calculate all font sizes based on standard defaults + increase
  base_size <- 14 + base_increase      # 18px
  label_size <- 14 + base_increase     # 18px
  box_title_size <- 18 + base_increase # 22px
  header_size <- 16 + base_increase    # 20px
  table_size <- 14 + base_increase     # 18px
  table_header_size <- 14 + base_increase # 18px
  valuebox_h3 <- 18 + base_increase    # 22px
  valuebox_p <- 14 + base_increase     # 18px
  infobox_size <- 14 + base_increase   # 18px
  
  shiny::tags$head(
    shiny::tags$style(shiny::HTML(paste0("
      /* Universal MMCD Dashboard Text Size Increase - Base +", base_increase, "px */
      
      /* Increase base font size */
      body, .content-wrapper, .main-sidebar, .sidebar {
        font-size: ", base_size, "px !important;
      }
      
      /* Increase input labels and text */
      label, .control-label {
        font-size: ", label_size, "px !important;
      }
      
      /* Increase select input text */
      .selectize-input, .selectize-dropdown {
        font-size: ", label_size, "px !important;
      }
      
      /* Increase radio button and checkbox text */
      .radio label, .checkbox label {
        font-size: ", label_size, "px !important;
      }
      
      /* Increase box titles */
      .box-title {
        font-size: ", box_title_size, "px !important;
      }
      
      /* Increase button text */
      .btn {
        font-size: ", label_size, "px !important;
      }
      
      /* Increase input field text */
      input[type='text'], input[type='number'], input[type='date'], textarea, select {
        font-size: ", label_size, "px !important;
      }
      
      /* Increase tab text */
      .nav-tabs > li > a {
        font-size: ", label_size, "px !important;
      }
      
      /* Increase sidebar menu text */
      .sidebar-menu > li > a {
        font-size: ", label_size, "px !important;
      }
      
      /* Increase value box text */
      .small-box h3 {
        font-size: ", valuebox_h3, "px !important;
      }
      
      .small-box p {
        font-size: ", valuebox_p, "px !important;
      }
      
      /* Increase info box text */
      .info-box-text, .info-box-number {
        font-size: ", infobox_size, "px !important;
      }
      
      /* Increase DT table text */
      table.dataTable {
        font-size: ", table_size, "px !important;
      }
      
      table.dataTable thead th {
        font-size: ", table_header_size, "px !important;
      }
      
      /* Increase dashboard header text */
      .main-header .logo, .main-header .navbar {
        font-size: ", header_size, "px !important;
      }
      
      /* Increase help text and small text */
      .text-muted, small, .small {
        font-size: ", base_size - 2, "px !important;
      }
      
      /* Increase modal text */
      .modal-body, .modal-title {
        font-size: ", label_size, "px !important;
      }
      
      /* Reset datepicker calendar to normal size to prevent overflow */
      .datepicker, .datepicker table {
        font-size: 14px !important;
      }
      
      .datepicker td, .datepicker th {
        padding: 4px 5px !important;
        font-size: 14px !important;
      }
      
      .datepicker-dropdown {
        font-size: 14px !important;
      }
    ")))
  )
}

#' Apply historical data grouping labels
#'
#' Adds group_label column to data based on grouping type and zone separation
#' @param data Data frame with facility, foreman/fosarea, and zone columns
#' @param group_by Grouping type: "facility", "foreman", or "mmcd_all"
#' @param show_zones_separately Whether to add zone suffix to labels
#' @param foreman_col Name of the foreman column (default "foreman", some apps use "fosarea")
