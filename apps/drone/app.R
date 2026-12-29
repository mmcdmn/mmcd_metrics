# drone site Status App

# Load shared libraries and utilities
source("../../shared/app_libraries.R")
source("../../shared/server_utilities.R")
source("../../shared/db_helpers.R")
source("../../shared/accessibility_helpers.R")
source("../../shared/stat_box_helpers.R")
source("../../shared/historical_helpers.R")

# Source external function files
source("../../shared/url_state_helpers.R")  # deep-linking + auto-refresh engine
source("ui_helper.R")
source("data_functions.R")
source("display_functions.R")
source("historical_functions.R")

# Set application name for AWS RDS monitoring
set_app_name("drone")

# Load environment variables
load_env_vars()

# =============================================================================
# STARTUP OPTIMIZATION: Preload lookup tables into cache
# =============================================================================
# This ensures the first user doesn't experience slow load times
# Lookups are cached in-memory for 5 minutes, shared across all sessions
message("[drone] Preloading lookup tables...")
tryCatch({
  get_facility_lookup()
  get_foremen_lookup()
  message("[drone] Lookup tables preloaded")
}, error = function(e) {
  message("[drone] Preload warning: ", e$message)
})

# =============================================================================
# USER INTERFACE
# =============================================================================

ui <- tagList(url_state_js(), drone_ui())

# =============================================================================
# SERVER LOGIC
# =============================================================================

server <- function(input, output, session) {

  # Deep-linking + auto-refresh (shared/url_state_helpers.R). Single Refresh
  # button gates every view.
  wire_deep_links(input, output, session, spec = list(
    tabs                = list(input = "tabs",                   type = "tab"),
    facility            = list(input = "facility_filter",        type = "select"),
    zone                = list(input = "zone_option",            type = "select"),
    fos                 = list(input = "foreman_filter",         type = "selectize"),
    group_by            = list(input = "group_by",               type = "select"),
    display_metric      = list(input = "current_display_metric", type = "radio"),
    time_period         = list(input = "hist_time_period",       type = "radio"),
    hist_display_metric = list(input = "hist_display_metric",    type = "radio"),
    hist_chart_type     = list(input = "hist_chart_type",        type = "select"),
    prehatch_only       = list(input = "prehatch_only",          type = "checkbox"),
    site_stat_type      = list(input = "site_stat_type",         type = "radio"),
    year_range          = list(input = "hist_year_range",        type = "slider_range"),
    site_year_range     = list(input = "site_year_range",        type = "slider_range"),
    expiring_days       = list(input = "expiring_days",          type = "slider"),
    analysis_date       = list(input = "analysis_date",          type = "date"),
    map_basemap         = list(input = "map_basemap",            type = "select"),
    color_theme         = list(input = "color_theme",            type = "select")
  ))

  # Theme handling
  current_theme <- reactive({
    input$color_theme
  })
  
  observeEvent(input$color_theme, {
    options(mmcd.color.theme = input$color_theme)
  })
  
  # Initialize UI options (facility and FOS choices) on app startup - NO DATA QUERIES
  observe({
    # Load facility choices from db_helpers
    facility_choices <- get_facility_choices()
    updateSelectInput(session, "facility_filter", choices = facility_choices, selected = "all")
    
    # Load foreman/FOS choices from db_helpers
    foreman_choices <- get_foreman_choices()
    updateSelectizeInput(session, "foreman_filter", choices = foreman_choices, selected = "all")
  })
  
  # Update FOS choices when facility changes
  observeEvent(input$facility_filter, {
    foremen_lookup <- get_foremen_lookup()
    
    if (input$facility_filter == "all") {
      # Show all FOS when "All Facilities" is selected
      foreman_choices <- get_foreman_choices()
    } else {
      # Filter FOS by selected facility
      filtered_foremen <- foremen_lookup[foremen_lookup$facility == input$facility_filter, ]
      foreman_choices <- c("All FOS" = "all")
      if (nrow(filtered_foremen) > 0) {
        display_names <- paste0(filtered_foremen$shortname, " (", filtered_foremen$facility, ")")
        foreman_choices <- c(
          foreman_choices,
          setNames(filtered_foremen$shortname, display_names)
        )
      }
    }
    
    updateSelectizeInput(session, "foreman_filter", choices = foreman_choices, selected = "all")
  })
  
  # Update group by options when switching to historical tabs
  observeEvent(input$tabs, {
    if (input$tabs %in% c("historical", "site_stats")) {
      if (input$group_by %in% c("sectcode", "mmcd_all")) {
        updateSelectInput(session, "group_by",
                         choices = c("Facility" = "facility", 
                                    "FOS" = "foreman",
                                    "All MMCD" = "mmcd_all"),
                         selected = "facility")
      } else {
        updateSelectInput(session, "group_by",
                         choices = c("Facility" = "facility", 
                                    "FOS" = "foreman",
                                    "All MMCD" = "mmcd_all"),
                         selected = input$group_by)
      }
    }
  })
  
  # Update hist_display_metric when hist_time_period changes
  observeEvent(input$hist_time_period, {
    if (input$hist_time_period == "yearly") {
      updateRadioButtons(session, "hist_display_metric", selected = "sites")
    } else if (input$hist_time_period == "weekly") {
      updateRadioButtons(session, "hist_display_metric", selected = "active_count")
    }
  })
  
  # =============================================================================
  # DATA LOADING AND PROCESSING
  # =============================================================================
  
  # Capture all input values when refresh button is clicked
  refresh_inputs <- eventReactive(input$refresh, {
    # Convert zone_option to zone_filter
    zone_filter <- switch(isolate(input$zone_option),
                          "p1_only" = "1",
                          "p2_only" = "2", 
                          "p1_p2_separate" = c("1", "2"),
                          "p1_p2_combined" = c("1", "2"))
    
    # Determine if we're combining P1 and P2
    combine_zones <- isolate(input$zone_option) == "p1_p2_combined"
    
    list(
      analysis_date = isolate(input$analysis_date),
      zone_filter = zone_filter,
      combine_zones = combine_zones,
      zone_option = isolate(input$zone_option),
      facility_filter = isolate(input$facility_filter),
      foreman_filter = isolate(input$foreman_filter),
      prehatch_only = isolate(input$prehatch_only),
      group_by = isolate(input$group_by),
      expiring_days = isolate(input$expiring_days),
      current_display_metric = isolate(input$current_display_metric),
      hist_time_period = isolate(input$hist_time_period),
      hist_chart_type = isolate(input$hist_chart_type),
      hist_display_metric = isolate(input$hist_display_metric),
      hist_start_year = isolate(input$hist_year_range[1]),
      hist_end_year = isolate(input$hist_year_range[2]),
      site_stat_type = isolate(input$site_stat_type),
      site_start_year = isolate(input$site_year_range[1]),
      site_end_year = isolate(input$site_year_range[2])
    )
  })
  
  # Raw data reactive - loads base data from database ONLY when refresh button is clicked
  # All inputs are captured at the moment of refresh button click
  raw_data <- eventReactive(input$refresh, {
    inputs <- refresh_inputs()
    drone_types <- c("Y", "M", "C")  # Default drone types
    
    withProgress(message = "Loading drone data...", value = 0.5, {
      # Load raw data
      data <- cached_load_raw_data("drone", drone_types, analysis_date = inputs$analysis_date)
    })
    
    # Apply filters immediately using captured input values
    filtered <- apply_data_filters(
      data = data,
      facility_filter = inputs$facility_filter,
      foreman_filter = inputs$foreman_filter,
      prehatch_only = inputs$prehatch_only
    )
    
    # Process current progress data using captured input values
    processed <- process_current_data(
      drone_sites = filtered$sites,
      drone_treatments = filtered$treatments,
      zone_filter = inputs$zone_filter,
      combine_zones = inputs$combine_zones,
      expiring_days = inputs$expiring_days,
      group_by = inputs$group_by,
      analysis_date = inputs$analysis_date
    )
    
    # Return everything needed
    list(
      raw = data,
      filtered = filtered,
      processed = processed
    )
  })
  
  # =============================================================================
  # CURRENT PROGRESS SECTION
  # =============================================================================
  
  # Access processed data from raw_data result
  processed_data <- reactive({
    raw_data()$processed
  })
  
  # Create value boxes for current progress
  value_boxes <- reactive({
    req(input$refresh)
    result <- processed_data()
    data <- result$data
    display_metric <- isolate(input$current_display_metric)
    create_value_boxes(data, display_metric = display_metric)
  })
  
  # Render stat boxes
  output$total_drone_sites <- renderUI({
    req(input$refresh)
    data <- value_boxes()
    status_colors <- get_status_colors(theme = current_theme())
    metric_label <- if (input$current_display_metric == "treated_acres") "Total Treated Acres" else "Total Drone Sites"
    create_stat_box(
      value = data$total_value,
      title = metric_label,
      bg_color = status_colors["completed"],
      icon = icon("helicopter")
    )
  })
  
  output$active_count_box <- renderUI({
    req(input$refresh)
    data <- value_boxes()
    status_colors <- get_status_colors(theme = current_theme())
    metric_label <- if (input$current_display_metric == "treated_acres") "Active Acres" else "Active Sites"
    create_stat_box(
      value = data$active_value,
      title = metric_label,
      bg_color = status_colors["active"],
      icon = icon("check-circle")
    )
  })
  
  output$expiring_count_box <- renderUI({
    req(input$refresh)
    data <- value_boxes()
    status_colors <- get_status_colors(theme = current_theme())
    metric_label <- if (input$current_display_metric == "treated_acres") "Expiring Acres" else "Expiring Sites"
    create_stat_box(
      value = data$expiring_value,
      title = metric_label,
      bg_color = status_colors["planned"],
      icon = icon("exclamation-triangle")
    )
  })
  
  output$active_pct_box <- renderUI({
    req(input$refresh)
    data <- value_boxes()
    status_colors <- get_status_colors(theme = current_theme())
    create_stat_box(
      value = paste0(data$active_pct, "%"),
      title = "Active %",
      bg_color = status_colors["active"],
      icon = icon("percent")
    )
  })
  
  # Current progress plot
  output$currentPlot <- renderPlotly({
    req(input$refresh)  # Only render after refresh button is clicked
    inputs <- refresh_inputs()
    result <- processed_data()
    data <- result$data
    sectcode_facility_mapping <- result$sectcode_facility_mapping
    
    if (nrow(data) == 0) {
      return(ggplot() + 
             geom_text(aes(x = 0.5, y = 0.5, label = "No data available"), size = 6) +
             theme_void())
    }
    
    # Determine variables and colors
    show_zones_separately <- inputs$zone_option == "p1_p2_separate"
    combine_zones <- inputs$combine_zones
    
    # Set x-axis and fill variables
    if (inputs$group_by == "mmcd_all") {
      x_var <- "display_name"
      fill_var <- "display_name"
    } else if (show_zones_separately) {
      x_var <- "display_name"
      if (inputs$group_by == "facility") {
        fill_var <- "facility_zone_key"
      } else {
        fill_var <- "combined_group"
      }
    } else {
      x_var <- "display_name"
      fill_var <- inputs$group_by
    }
    
    # Get colors
    custom_colors <- get_visualization_colors(
      group_by = inputs$group_by,
      data = data,
      show_zones_separately = show_zones_separately,
      zone_filter = inputs$zone_filter,
      for_historical = FALSE,
      sectcode_facility_mapping = sectcode_facility_mapping,
      theme = current_theme()
    )
    
    # For zone-separated display, use modified colors to differentiate P1 vs P2
    # but keep the base colors recognizable
    if (show_zones_separately && !is.null(custom_colors)) {
      # Create zone-aware colors by adjusting brightness for P1 vs P2
      if (inputs$group_by == "facility") {
        # Get base facility colors
        base_facility_colors <- get_facility_base_colors(theme = current_theme())
        
        # Create colors for P1 (normal) and P2 (darker)
        zone_colors <- character()
        for (group_name in unique(data$combined_group)) {
          facility_code <- gsub(" \\(P[12]\\)", "", group_name)
          zone <- gsub(".*\\((P[12])\\)", "\\1", group_name)
          
          if (facility_code %in% names(base_facility_colors)) {
            base_color <- base_facility_colors[facility_code]
            # P1 = normal color, P2 = darker version (multiply RGB by 0.7)
            if (zone == "P1") {
              zone_colors[group_name] <- base_color
            } else {
              # Make P2 darker
              rgb_vals <- col2rgb(base_color)
              darker_color <- rgb(rgb_vals[1,1] * 0.7, rgb_vals[2,1] * 0.7, rgb_vals[3,1] * 0.7, maxColorValue = 255)
              zone_colors[group_name] <- darker_color
            }
          }
        }
        custom_colors <- zone_colors
      } else if (inputs$group_by == "foreman") {
        # Similar logic for foreman colors
        base_foreman_colors <- get_themed_foreman_colors(theme = current_theme())
        foremen_lookup <- get_foremen_lookup()
        
        zone_colors <- character()
        for (group_name in unique(data$combined_group)) {
          foreman_part <- gsub(" \\(P[12]\\)", "", group_name)
          zone <- gsub(".*\\((P[12])\\)", "\\1", group_name)
          
          # Find foreman shortname from lookup
          if (foreman_part %in% foremen_lookup$shortname) {
            if (foreman_part %in% names(base_foreman_colors)) {
              base_color <- base_foreman_colors[foreman_part]
              # P1 = normal color, P2 = darker version
              if (zone == "P1") {
                zone_colors[group_name] <- base_color
              } else {
                rgb_vals <- col2rgb(base_color)
                darker_color <- rgb(rgb_vals[1,1] * 0.7, rgb_vals[2,1] * 0.7, rgb_vals[3,1] * 0.7, maxColorValue = 255)
                zone_colors[group_name] <- darker_color
              }
            }
          }
        }
        custom_colors <- zone_colors
      }
    }
    
    # Get status colors
    status_colors <- get_status_colors()
    
    # Add labels and formatting (BEFORE creating plot)
    metric_label <- case_when(
      inputs$current_display_metric == "sites" ~ "Number of Sites",
      inputs$current_display_metric == "treated_acres" ~ "Treated Acres",
      TRUE ~ "Count"
    )
    zone_text <- switch(inputs$zone_option,
                        "p1_only" = " (P1 Only)",
                        "p2_only" = " (P2 Only)",
                        "p1_p2_separate" = "",
                        "p1_p2_combined" = " (P1+P2 Combined)")
    prehatch_text <- ifelse(inputs$prehatch_only, " - Prehatch Only", "")
    
    group_label <- case_when(
      inputs$group_by == "facility" ~ "Facility",
      inputs$group_by == "foreman" ~ "FOS", 
      inputs$group_by == "sectcode" ~ "Section",
      inputs$group_by == "mmcd_all" ~ "All MMCD",
      TRUE ~ "Group"
    )
    
    # Add y variables based on metric
    if (inputs$current_display_metric == "sites") {
      data$y_total <- data$total_count
      data$y_active <- data$active_count
      data$y_expiring <- data$expiring_count
    } else {  # treated_acres
      data$y_total <- data$total_acres
      data$y_active <- data$active_acres
      data$y_expiring <- data$expiring_acres
    }
    # Calculate expired values for tooltips
    # NOTE: expiring is a SUBSET of active, NOT separate
    # So expired = total - active (not total - active - expiring)
    data$y_expired <- data$y_total - data$y_active
    
    # Create tooltip text
    if (inputs$current_display_metric == "sites") {
      data$tooltip <- paste0(
        "<b>", data[[x_var]], "</b><br>",
        "Total Sites: ", data$y_total, "<br>",
        "Active: ", data$y_active, "<br>", 
        "Expiring: ", data$y_expiring, "<br>",
        "Expired/Untreated: ", data$y_expired
      )
    } else {
      data$tooltip <- paste0(
        "<b>", data[[x_var]], "</b><br>",
        "Total Acres: ", data$y_total, "<br>",
        "Active: ", data$y_active, "<br>",
        "Expiring: ", data$y_expiring, "<br>", 
        "Expired/Untreated: ", data$y_expired
      )
    }
    
    # NOTE: expiring is a SUBSET of active, not separate
    # Visual stacking: gray (total) > green (active) > orange (expiring)

    # Create plot - USE STATUS COLORS FOR ALL BARS
    # Create dummy data for legend (ensures all statuses appear)
    legend_data <- data.frame(
      category = factor(c("Expired/Untreated", "Active Treatment", "Expiring Soon"),
                        levels = c("Expired/Untreated", "Active Treatment", "Expiring Soon")),
      value = c(1, 1, 1),
      x_pos = rep(Inf, 3),
      y_pos = rep(Inf, 3)
    )

    p <- ggplot(data, aes(x = .data[[x_var]], text = tooltip)) +
      # Slightly transparent gray background for total
      geom_bar(aes(y = y_total), stat = "identity", fill = "gray70", alpha = 0.4, position = "identity") +
      # Green bar for active (which INCLUDES expiring)
      geom_bar(aes(y = y_active), stat = "identity", fill = status_colors["active"], alpha = 1, position = "identity") +
      # Orange bar for expiring (overlays on green - it's a subset of active)
      geom_bar(aes(y = y_expiring), stat = "identity", fill = status_colors["planned"], alpha = 1, position = "identity") +
      # Add legend items (outside plot area) using FILL mapping to force correct colors
      geom_point(
        data = legend_data,
        aes(x = x_pos, y = y_pos, fill = category),
        size = 10, alpha = 1, shape = 21, stroke = 0, inherit.aes = FALSE
      ) +
      scale_fill_manual(
        name = "Status",
        values = c(
          "Expired/Untreated" = "gray70",
          "Active Treatment" = unname(status_colors["active"]),
          "Expiring Soon" = unname(status_colors["planned"]) 
        ),
        breaks = c("Expired/Untreated", "Active Treatment", "Expiring Soon"),
        limits = c("Expired/Untreated", "Active Treatment", "Expiring Soon"),
        drop = FALSE
      ) +
      guides(fill = guide_legend(override.aes = list(size = 10, alpha = 1, shape = 21))) +
      labs(
        title = paste0("Drone Sites Progress by ", group_label, zone_text, prehatch_text),
        x = group_label,
        y = metric_label
      ) +
      theme_minimal() +
      theme(
        axis.text.x = element_text(angle = 45, hjust = 1, size = 16, face = "bold"),
        plot.title = element_text(face = "bold", size = 18),
        axis.title = element_text(face = "bold", size = 18),
        axis.text = element_text(size = 13),
        legend.title = element_text(face = "bold", size = 16),
        legend.text = element_text(size = 16),
          legend.position = "bottom",
          legend.key.size = unit(1.5, "cm")
      )
    
    # Convert to plotly for interactive tooltips  
    ggplotly(p, tooltip = "text") %>%
      layout(height = 800)
  })
  
  # Current progress data table - show sitecode details
  # Current progress data table with dynamic sizing
  output$currentDataTable <- DT::renderDataTable({
    req(input$refresh)  # Only render after refresh button is clicked
    inputs <- refresh_inputs()
    
    # Load and process data like the plot does
    data <- cached_load_raw_data("drone", c("Y", "M", "C"), analysis_date = inputs$analysis_date)
    filtered <- apply_data_filters(
      data = data,
      facility_filter = inputs$facility_filter,
      foreman_filter = inputs$foreman_filter,
      prehatch_only = inputs$prehatch_only
    )
    
    if (is.null(filtered$treatments) || nrow(filtered$treatments) == 0) {
      return(DT::datatable(
        data.frame("No data available" = character(0)),
        options = list(pageLength = 15, scrollX = TRUE),
        rownames = FALSE
      ))
    }
    
    # Get current date for active/expiring calculations
    current_date <- as.Date(inputs$analysis_date)
    expiring_start_date <- current_date
    expiring_end_date <- current_date + inputs$expiring_days
    
    # Calculate treatment status
    treatments_with_status <- filtered$treatments %>%
      mutate(
        treatment_end_date = as.Date(inspdate) + ifelse(is.na(effect_days), 0, effect_days),
        is_active = treatment_end_date >= current_date,
        is_expiring = is_active & treatment_end_date >= expiring_start_date & treatment_end_date <= expiring_end_date,
        status = case_when(
          is_expiring ~ "Expiring",
          is_active ~ "Active", 
          TRUE ~ "Expired"
        )
      )
    
    # Create sitecode summary table - include ALL sites (active, expiring, AND expired)
    all_sites <- filtered$sites
    
    # Get latest treatment for each site
    latest_treatments <- filtered$treatments %>%
      group_by(sitecode) %>%
      arrange(desc(inspdate)) %>%
      slice(1) %>%
      ungroup() %>%
      mutate(
        treatment_end_date = as.Date(inspdate) + ifelse(is.na(effect_days), 0, effect_days),
        is_active = treatment_end_date >= current_date,
        is_expiring = is_active & treatment_end_date >= expiring_start_date & treatment_end_date <= expiring_end_date,
        status = case_when(
          is_expiring ~ "Expiring",
          is_active ~ "Active", 
          TRUE ~ "Expired"
        )
      ) %>%
      select(sitecode, inspdate, effect_days, status)
    
    # Join sites with their treatment status (include sites without treatments as expired)
    sitecode_table <- all_sites %>%
      left_join(latest_treatments, by = "sitecode") %>%
      mutate(
        status = ifelse(is.na(status), "No Treatment", status),
        last_treatment = ifelse(is.na(inspdate), "Never", as.character(as.Date(inspdate)))
      ) %>%
      # Count treatments per site
      left_join(
        filtered$treatments %>% 
          group_by(sitecode) %>% 
          summarise(
            treatments = n(),
            treated_acres = sum(treated_acres, na.rm = TRUE),
            .groups = "drop"
          ), 
        by = "sitecode"
      ) %>%
      mutate(
        treatments = ifelse(is.na(treatments), 0, treatments),
        treated_acres = ifelse(is.na(treated_acres), 0, treated_acres)
      ) %>%
      arrange(desc(treated_acres), facility, sitecode) %>%
      head(100) %>%  # Increase limit to show more sites including expired ones
      rename(
        "Sitecode" = sitecode,
        "Facility" = facility,
        "Zone" = zone,
        "Treatments" = treatments,
        "Treated Acres" = treated_acres,
        "Last Treatment" = last_treatment,
        "Status" = status
      )
    
    # Link sitecodes to data.mmcd.org map
    sitecode_table$Sitecode <- make_sitecode_link(sitecode_table$Sitecode)
    
    DT::datatable(
      sitecode_table,
      escape = FALSE,
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        columnDefs = list(
          list(className = 'dt-center', targets = 1:5)
        )
      ),
      rownames = FALSE
    )
  })
  
  # =============================================================================
  # HISTORICAL TRENDS SECTION  
  # =============================================================================
  
  # Historical description
  output$historicalDescription <- renderText({
    req(input$refresh)
    inputs <- refresh_inputs()
    
    # Determine what's being shown
    metric_text <- case_when(
      inputs$hist_display_metric == "sites" ~ "sites",
      inputs$hist_display_metric == "treatments" ~ "treatments", 
      inputs$hist_display_metric == "acres" ~ "acres"
    )
    
    time_text <- if(inputs$hist_time_period == "weekly") "weekly" else "yearly"
    
    group_text <- case_when(
      inputs$group_by == "facility" ~ "by facility",
      inputs$group_by == "foreman" ~ "by Field Operations Supervisor (FOS)",
      inputs$group_by == "mmcd_all" ~ "district-wide"
    )
    
    chart_text <- case_when(
      inputs$hist_chart_type == "stacked_bar" ~ "as a stacked bar chart",
      inputs$hist_chart_type == "grouped_bar" ~ "as a grouped bar chart",
      inputs$hist_chart_type == "line" ~ "as a line chart",
      inputs$hist_chart_type == "area" ~ "as an area chart", 
      inputs$hist_chart_type == "step" ~ "as a step chart",
      TRUE ~ "as a chart"
    )
    
    # Filter information using shared helper
    filter_parts <- c()
    if (is_valid_filter(inputs$facility_filter)) {
      filter_parts <- c(filter_parts, paste("facilities:", paste(inputs$facility_filter, collapse = ", ")))
    }
    if (is_valid_filter(inputs$foreman_filter)) {
      filter_parts <- c(filter_parts, paste("FOS:", paste(inputs$foreman_filter, collapse = ", ")))
    }
    if (inputs$prehatch_only) {
      filter_parts <- c(filter_parts, "prehatch sites only")
    }
    
    filter_text <- if (length(filter_parts) > 0) {
      paste0(" (filtered by ", paste(filter_parts, collapse = "; "), ")")
    } else {
      ""
    }
    
    # Special description for weekly active treatments
    if (inputs$hist_time_period == "weekly" && inputs$hist_display_metric != "treatments") {
      paste0("Showing ", time_text, " drone ", metric_text, " with active treatments ", group_text, 
             " from ", inputs$hist_start_year, "-", inputs$hist_end_year, " ", chart_text,
             " (active on Fridays of each week)", filter_text, ".")
    } else {
      paste0("Showing ", time_text, " drone ", metric_text, " ", group_text, 
             " from ", inputs$hist_start_year, "-", inputs$hist_end_year, " ", chart_text, 
             filter_text, ".")
    }
  })
  
  # Historical plot output - uses shared create_trend_chart
  output$historicalPlot <- renderPlotly({
    req(input$refresh)  # Only render after refresh button is clicked
    inputs <- refresh_inputs()
    
    create_historical_plot(
      zone_filter = inputs$zone_filter,
      combine_zones = inputs$combine_zones,
      zone_option = inputs$zone_option,
      group_by = inputs$group_by,
      hist_time_period = inputs$hist_time_period,
      hist_chart_type = inputs$hist_chart_type,
      hist_display_metric = inputs$hist_display_metric,
      prehatch_only = inputs$prehatch_only,
      hist_start_year = inputs$hist_start_year,
      hist_end_year = inputs$hist_end_year,
      drone_types = c("Y", "M", "C"),
      facility_filter = inputs$facility_filter,
      foreman_filter = inputs$foreman_filter,
      analysis_date = inputs$analysis_date,
      theme = current_theme()
    )
  })
  
  # Historical data table
  output$historicalDataTable <- DT::renderDataTable({
    req(input$refresh)  # Only render after refresh button is clicked
    inputs <- refresh_inputs()
    
    historical_data <- get_historical_processed_data(
      hist_start_year = inputs$hist_start_year,
      hist_end_year = inputs$hist_end_year,
      drone_types = c("Y", "M", "C"),
      zone_filter = inputs$zone_filter,
      facility_filter = inputs$facility_filter,
      foreman_filter = inputs$foreman_filter,
      prehatch_only = inputs$prehatch_only,
      group_by = inputs$group_by,
      hist_time_period = inputs$hist_time_period,
      hist_display_metric = inputs$hist_display_metric,
      combine_zones = inputs$combine_zones,
      analysis_date = inputs$analysis_date
    )
    
    if (is.null(historical_data) || nrow(historical_data) == 0) {
      return(DT::datatable(
        data.frame("No data available" = character(0)),
        options = list(pageLength = 15, scrollX = TRUE),
        rownames = FALSE
      ))
    }
    
    # Create a clean summary table
    table_data <- historical_data %>%
      rename(
        "Group" = display_name,
        "Time Period" = time_period,
        "Count" = count
      )
      
    DT::datatable(
      table_data,
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        columnDefs = list(
          list(className = 'dt-center', targets = 1:2)
        )
      ),
      rownames = FALSE
    )
  })
  
  # =============================================================================
  # SITE STATISTICS SECTION
  # =============================================================================
  
  # Individual sitecode data for tables and stats - ONLY loads when refresh button is clicked
  # Capture all input values at moment of refresh
  sitecode_data <- eventReactive(input$refresh, {
    inputs <- refresh_inputs()
    
    # Get input values with defaults
    start_year <- if(is.null(inputs$site_start_year)) 2018 else as.integer(inputs$site_start_year)
    end_year <- if(is.null(inputs$site_end_year)) as.integer(format(Sys.Date(), "%Y")) else as.integer(inputs$site_end_year)
    
    # Get sitecode data
    sitecode_raw <- get_sitecode_data(
      start_year = start_year,
      end_year = end_year,
      zone_filter = inputs$zone_filter,
      facility_filter = inputs$facility_filter,
      foreman_filter = inputs$foreman_filter,
      prehatch_only = inputs$prehatch_only,
      analysis_date = inputs$analysis_date
    )
    
    # Get aggregated stats data immediately
    stats_data <- get_site_stats_data(
      sitecode_data_raw = sitecode_raw,
      zone_filter = inputs$zone_filter,
      combine_zones = inputs$combine_zones,
      group_by = inputs$group_by
    )
    
    # Return both
    list(
      raw = sitecode_raw,
      stats = stats_data
    )
  })
  
  # Site statistics data for plotting
  site_stats_data <- reactive({
    sitecode_data()$stats
  })
  
  # Site statistics plot
  output$siteStatsPlot <- renderPlot({
    req(input$refresh)  # Only render after refresh button is clicked
    inputs <- refresh_inputs()
    data <- site_stats_data()
    
    if (nrow(data) == 0) {
      return(ggplot() + 
             geom_text(aes(x = 0.5, y = 0.5, label = "No data available"), size = 6) +
             theme_void())
    }
    
    # Determine which metric to show and filter appropriately
    if (inputs$site_stat_type == "smallest") {
      # For smallest, filter out groups with zero minimum values
      data <- data %>% filter(min_site_acres > 0)
      y_var <- "min_site_acres"
      y_label <- "Minimum Treated Acres per Site"
      title_text <- "Smallest Drone Sites by Treated Acres"
    } else if (inputs$site_stat_type == "largest") {
      y_var <- "max_site_acres"
      y_label <- "Maximum Treated Acres per Site"
      title_text <- "Largest Drone Sites by Treated Acres"
    } else {
      y_var <- "avg_site_acres"
      y_label <- "Average Treated Acres per Site"
      title_text <- "Average Drone Site Size by Treated Acres"
    }
    
    # Check if we still have data after filtering
    if (nrow(data) == 0) {
      return(ggplot() + 
             geom_text(aes(x = 0.5, y = 0.5, label = "No data available"), size = 6) +
             theme_void())
    }
    
    # Get colors
    if (inputs$group_by == "mmcd_all") {
      # No special colors for MMCD grouping
      custom_colors <- NULL
    } else {
      group_col <- if(!inputs$combine_zones && length(inputs$zone_filter) > 1) "combined_group" else inputs$group_by
      custom_colors <- get_visualization_colors(
        group_by = inputs$group_by,
        data = data,
        show_zones_separately = !inputs$combine_zones && length(inputs$zone_filter) > 1,
        zone_filter = inputs$zone_filter,
        for_historical = FALSE,
        sectcode_facility_mapping = NULL,
        theme = current_theme()
      )
    }
    
    # Create plot
    p <- ggplot(data, aes(x = reorder(display_name, !!sym(y_var)), y = !!sym(y_var))) +
      geom_bar(stat = "identity", aes(fill = display_name), show.legend = FALSE) +
      coord_flip() +
      labs(
        title = title_text,
        x = case_when(
          inputs$group_by == "facility" ~ "Facility",
          inputs$group_by == "foreman" ~ "FOS",
          inputs$group_by == "mmcd_all" ~ "All MMCD",
          TRUE ~ "Group"
        ),
        y = y_label
      ) +
      theme_minimal() +
      theme(
        axis.text.y = element_text(size = 12),
        plot.title = element_text(face = "bold", size = 14)
      )
    
    # Add colors if available
    if (!is.null(custom_colors) && length(custom_colors) > 0) {
      p <- p + scale_fill_manual(values = custom_colors)
    }
    
    print(p)
  })
  
  # Largest sites table (individual treatments)
  output$largestSitesTable <- renderTable({
    req(input$refresh)  # Only render after refresh button is clicked
    data <- sitecode_data()$raw  # Use raw data from the list
    
    if (nrow(data) == 0) {
      return(data.frame("No data available" = character(0)))
    }
    
    # Add facility display names
    facilities <- get_facility_lookup()
    facility_map <- setNames(facilities$full_name, facilities$short_name)
    
    data %>%
      arrange(desc(acres)) %>%
      head(10) %>%
      mutate(
        facility_display = ifelse(
          facility %in% names(facility_map),
          facility_map[facility],
          facility
        ),
        zone_display = paste0("P", zone)
      ) %>%
      select(sitecode, acres, facility_display, zone_display, matcode, year) %>%
      rename("Sitecode" = sitecode, "Treated Acres" = acres, "Facility" = facility_display, "Zone" = zone_display, "Material" = matcode, "Year" = year)
  }, striped = TRUE, spacing = "xs")
  
  # Smallest sites table (individual treatments)
  output$smallestSitesTable <- renderTable({
    req(input$refresh)  # Only render after refresh button is clicked
    data <- sitecode_data()$raw  # Use raw data from the list
    
    if (nrow(data) == 0) {
      return(data.frame("No data available" = character(0)))
    }
    
    # Add facility display names
    facilities <- get_facility_lookup()
    facility_map <- setNames(facilities$full_name, facilities$short_name)
    
    data %>%
      arrange(acres) %>%
      head(10) %>%
      mutate(
        facility_display = ifelse(
          facility %in% names(facility_map),
          facility_map[facility],
          facility
        ),
        zone_display = paste0("P", zone)
      ) %>%
      select(sitecode, acres, facility_display, zone_display, matcode, year) %>%
      rename("Sitecode" = sitecode, "Treated Acres" = acres, "Facility" = facility_display, "Zone" = zone_display, "Material" = matcode, "Year" = year)
  }, striped = TRUE, spacing = "xs")
  
  # =============================================================================
  # MAP SECTION
  # =============================================================================
  
  # Map spatial data - loads when refresh button is clicked
  map_spatial_data <- eventReactive(input$refresh, {
    inputs <- refresh_inputs()
    
    withProgress(message = "Loading map data...", value = 0.5, {
      load_spatial_data(
        analysis_date = inputs$analysis_date,
        zone_filter = inputs$zone_filter,
        facility_filter = inputs$facility_filter,
        foreman_filter = inputs$foreman_filter,
        prehatch_only = inputs$prehatch_only,
        expiring_days = inputs$expiring_days
      )
    })
  })
  
  # Map description
  output$mapDescription <- renderText({
    req(input$refresh)
    inputs <- refresh_inputs()
    
    # Filter information using shared helper
    filter_parts <- c()
    if (is_valid_filter(inputs$facility_filter)) {
      filter_parts <- c(filter_parts, paste("facilities:", paste(inputs$facility_filter, collapse = ", ")))
    }
    if (is_valid_filter(inputs$foreman_filter)) {
      filter_parts <- c(filter_parts, paste("FOS:", paste(inputs$foreman_filter, collapse = ", ")))
    }
    if (inputs$prehatch_only) {
      filter_parts <- c(filter_parts, "prehatch sites only")
    }
    
    filter_text <- if (length(filter_parts) > 0) {
      paste0(" (filtered by ", paste(filter_parts, collapse = "; "), ")")
    } else {
      ""
    }
    
    zone_text <- switch(inputs$zone_option,
                        "p1_only" = " in P1 zones",
                        "p2_only" = " in P2 zones", 
                        "p1_p2_separate" = " in P1 and P2 zones",
                        "p1_p2_combined" = " in P1 and P2 zones")
    
    paste0("Interactive map showing drone sites", zone_text, 
           ". Markers are colored by treatment status: Active (green), Expiring within ", 
           inputs$expiring_days, " days (orange), Expired (gray), No Treatment (gray)", 
           filter_text, ".")
  })
  
  # Leaflet map rendering for the drone sites
  # Leaflet map output
  output$droneMap <- renderLeaflet({
    req(input$refresh)
    spatial_data <- map_spatial_data()
    
    if (is.null(spatial_data) || nrow(spatial_data) == 0) {
      # Return empty map
      return(leaflet() %>%
        addTiles() %>%
        setView(lng = -93.2, lat = 44.9, zoom = 8))
    }
    
    # Get status colors from db_helpers to match current progress chart
    db_status_colors <- get_status_colors()
    
    # Define colors for treatment status using db_helpers
    # Note: data labels are Expired/Expiring/Active based on treatment_end_date
    status_colors <- c(
      "Active" = unname(db_status_colors["active"]),        # Green - active treatment
      "Expiring" = unname(db_status_colors["planned"]),     # Orange - expiring soon
      "Expired" = "gray70",                                  # Gray - expired treatment
      "No Treatment" = "gray70"                              # Gray - never treated
    )
    
    # Create color palette function with explicit levels to control legend order
    pal <- colorFactor(
      palette = status_colors,
      levels = c("Active", "Expiring", "Expired", "No Treatment"),
      domain = spatial_data$treatment_status
    )
    
    # Get coordinates for map bounds
    coords <- st_coordinates(spatial_data)
    
    # Create popup content
    spatial_data$popup_text <- sprintf(
      "<strong>%s</strong><br/>
      Facility: %s<br/>
      Zone: P%s<br/>
      Acres: %.1f<br/>
      Status: %s<br/>
      %s",
      spatial_data$sitecode,
      spatial_data$facility,
      spatial_data$zone,
      spatial_data$acres,
      spatial_data$treatment_status,
      ifelse(is.na(spatial_data$last_treatment_date), 
             "No treatments recorded",
             sprintf("Last treated: %s<br/>Material: %s<br/>Treated acres: %.1f", 
                    spatial_data$last_treatment_date, 
                    spatial_data$last_material,
                    spatial_data$treated_acres))
    )
    
    # Create map
    leaflet(spatial_data) %>%
      addProviderTiles("OpenStreetMap") %>%
      addCircleMarkers(
        radius = 8,
        color = "#000000",
        weight = 1,
        opacity = 0.8,
        fillColor = ~pal(treatment_status),
        fillOpacity = 0.8,
        popup = ~popup_text
      ) %>%
      addLegend(
        position = "bottomright",
        pal = pal,
        values = ~treatment_status,
        title = "Treatment Status",
        opacity = 0.8
      ) %>%
      fitBounds(
        lng1 = min(coords[,1]) - 0.01, lat1 = min(coords[,2]) - 0.01,
        lng2 = max(coords[,1]) + 0.01, lat2 = max(coords[,2]) + 0.01
      )
  })
  
  # Map data table
  output$mapDataTable <- DT::renderDataTable({
    req(input$refresh)
    spatial_data <- map_spatial_data()
    
    if (is.null(spatial_data) || nrow(spatial_data) == 0) {
      return(DT::datatable(
        data.frame("No data available" = character(0)),
        options = list(pageLength = 15, scrollX = TRUE),
        rownames = FALSE
      ))
    }
    
    # Create clean table without geometry
    table_data <- spatial_data %>%
      st_drop_geometry() %>%
      arrange(desc(acres)) %>%
      select(sitecode, facility, zone, acres, treatment_status, last_treatment_date, last_material, treated_acres) %>%
      rename(
        "Sitecode" = sitecode,
        "Facility" = facility,
        "Zone" = zone,
        "Site Acres" = acres,
        "Status" = treatment_status,
        "Last Treatment" = last_treatment_date,
        "Material" = last_material,
        "Treated Acres" = treated_acres
      ) %>%
      mutate(
        Zone = paste0("P", Zone),
        `Last Treatment` = ifelse(is.na(`Last Treatment`), "Never", as.character(`Last Treatment`)),
        Material = ifelse(is.na(Material), "None", Material),
        `Treated Acres` = ifelse(is.na(`Treated Acres`), 0, `Treated Acres`)
      )
    
    # Link sitecodes to data.mmcd.org map
    table_data$Sitecode <- make_sitecode_link(table_data$Sitecode)
    
    DT::datatable(
      table_data,
      escape = FALSE,
      options = list(
        pageLength = 15,
        scrollX = TRUE,
        columnDefs = list(
          list(className = 'dt-center', targets = 1:7)
        )
      ),
      rownames = FALSE
    )
  })
  
  # Download handlers for CSV exports
  output$download_current_data <- downloadHandler(
    filename = function() {
      paste0("drone_current_sites_", Sys.Date(), ".csv")
    },
    content = function(file) {
      # Get the same data used for the current data table
      inputs <- refresh_inputs()
      data <- cached_load_raw_data("drone", c("Y", "M", "C"), analysis_date = inputs$analysis_date)
      filtered <- apply_data_filters(
        data = data,
        facility_filter = inputs$facility_filter,
        foreman_filter = inputs$foreman_filter,
        prehatch_only = inputs$prehatch_only
      )
      
      if (!is.null(filtered$treatments) && nrow(filtered$treatments) > 0) {
        # Get current date for active/expiring calculations
        current_date <- as.Date(inputs$analysis_date)
        expiring_start_date <- current_date
        expiring_end_date <- current_date + inputs$expiring_days
        
        # Calculate treatment status
        treatments_with_status <- filtered$treatments %>%
          mutate(
            treatment_end_date = as.Date(inspdate) + ifelse(is.na(effect_days), 0, effect_days),
            is_active = treatment_end_date >= current_date,
            is_expiring = is_active & treatment_end_date >= expiring_start_date & treatment_end_date <= expiring_end_date,
            status = case_when(
              is_expiring ~ "Expiring",
              is_active ~ "Active", 
              TRUE ~ "Expired"
            )
          )
        
        # Create sitecode summary table
        all_sites <- filtered$sites
        latest_treatments <- treatments_with_status %>%
          group_by(sitecode) %>%
          slice_max(inspdate, with_ties = FALSE) %>%
          ungroup()
        
        # Combine sites with treatments
        combined_data <- all_sites %>%
          left_join(latest_treatments %>%
                      select(sitecode, material, inspdate, status, treatment_end_date, treated_acres),
                    by = "sitecode") %>%
          mutate(
            status = ifelse(is.na(status), "Never Treated", status),
            material = ifelse(is.na(material), "None", material),
            inspdate = ifelse(is.na(inspdate), "Never", as.character(inspdate)),
            treatment_end_date = ifelse(is.na(treatment_end_date), "N/A", as.character(treatment_end_date)),
            treated_acres = ifelse(is.na(treated_acres), 0, treated_acres)
          )
        
        export_csv_safe(combined_data, file)
      } else {
        export_csv_safe(data.frame("No data available" = character(0)), file)
      }
    }
  )
  
  output$download_map_data <- downloadHandler(
    filename = function() {
      paste0("drone_map_data_", Sys.Date(), ".csv")
    },
    content = function(file) {
      # Get the same spatial data used for the map
      spatial_data <- map_spatial_data()
      
      if (!is.null(spatial_data) && nrow(spatial_data) > 0) {
        # Create clean table without geometry
        table_data <- spatial_data %>%
          st_drop_geometry() %>%
          arrange(desc(acres)) %>%
          select(sitecode, facility, zone, acres, treatment_status, last_treatment_date, last_material, treated_acres) %>%
          mutate(
            zone = paste0("P", zone),
            last_treatment_date = ifelse(is.na(last_treatment_date), "Never", as.character(last_treatment_date)),
            last_material = ifelse(is.na(last_material), "None", last_material),
            treated_acres = ifelse(is.na(treated_acres), 0, treated_acres)
          )
        
        export_csv_safe(table_data, file)
      } else {
        export_csv_safe(data.frame("No data available" = character(0)), file)
      }
    }
  )
  
  output$download_historical_data <- downloadHandler(
    filename = function() {
      paste0("drone_historical_data_", Sys.Date(), ".csv")
    },
    content = function(file) {
      # Get the same historical data used for the historical table
      inputs <- refresh_inputs()
      
      historical_data <- get_historical_processed_data(
        hist_start_year = inputs$hist_start_year,
        hist_end_year = inputs$hist_end_year,
        drone_types = c("Y", "M", "C"),
        zone_filter = inputs$zone_filter,
        facility_filter = inputs$facility_filter,
        foreman_filter = inputs$foreman_filter,
        prehatch_only = inputs$prehatch_only,
        group_by = inputs$group_by,
        hist_time_period = inputs$hist_time_period,
        hist_display_metric = inputs$hist_display_metric,
        combine_zones = inputs$combine_zones,
        analysis_date = inputs$analysis_date
      )
      
      if (!is.null(historical_data) && nrow(historical_data) > 0) {
        export_csv_safe(historical_data, file)
      } else {
        export_csv_safe(data.frame("No data available" = character(0)), file)
      }
    }
  )
}

# =============================================================================
# APPLICATION LAUNCH
# =============================================================================

# Run the application
shinyApp(ui = ui, server = server)
