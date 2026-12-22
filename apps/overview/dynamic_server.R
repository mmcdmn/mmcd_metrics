# Dynamic Server Logic for Overview Apps
# =============================================================================
# Generates all server logic dynamically from the metric registry.
# NO hardcoding of specific metrics - everything driven by get_metric_registry()
# =============================================================================
# This file sources supporting modules then defines the main server builder.

.ds_dir <- local({
  for (i in seq_len(sys.nframe())) {
    f <- tryCatch(sys.frame(i)$ofile, error = function(e) NULL)
    if (!is.null(f) && grepl("dynamic_server\\.R$", f)) return(dirname(f))
  }
  for (p in c("apps/overview", "../../apps/overview", "../apps/overview",
              "../overview", ".", "/srv/shiny-server/apps/overview")) {
    if (file.exists(file.path(p, "overview_cache.R"))) return(p)
  }
  "."
})
source(file.path(.ds_dir, "overview_cache.R"))
source(file.path(.ds_dir, "overview_stat_boxes.R"))

# =============================================================================
# COMPLETE SERVER BUILDER
# =============================================================================

#' Build a complete overview dashboard server
#' Call this function inside your server function to set up all outputs
#' @param input Shiny input object
#' @param output Shiny output object
#' @param session Shiny session object
#' @param overview_type One of: "district", "facilities", "fos"
#' @param include_historical Whether to include historical charts (visual only).
#'   NOTE: Historical data is ALWAYS loaded regardless of this flag, because
#'   value box coloring depends on weekly historical comparisons.
#'   This flag controls whether historical chart panels are rendered.
#' @export
build_overview_server <- function(input, output, session, 
                                   overview_type = "district",
                                   include_historical = TRUE,
                                   metrics_filter = NULL,
                                   facility_filter = NULL,
                                   fos_filter = NULL) {
  
  overview_config <- get_overview_config(overview_type)
  # Use filtered metrics if provided, otherwise get all active metrics
  metrics <- if (!is.null(metrics_filter)) metrics_filter else get_active_metrics()
  registry <- get_metric_registry()
  
  # =========================================================================
  # THEME SUPPORT
  # =========================================================================
  
  current_theme <- reactive({
    input$color_theme
  })
  
  observeEvent(input$color_theme, {
    options(mmcd.color.theme = input$color_theme)
  })

  # =========================================================================
  # CREW INSTRUCTIONS BUILDER (FOS detail view only)
  # =========================================================================
  # The "Make Crew Instructions" button on the FOS detail dashboard opens a
  # builder: the supervisor's crew is auto-loaded, tasks are typed per person
  # per day, plus a crew-wide notes box, and the FOS's live status data is
  # embedded. Output is the printable crew-note HTML (preview + download).
  # Session-only: nothing is persisted.
  if (overview_type == "fos" && !is.null(fos_filter) && fos_filter != "all") {

    # Resolve fos_filter (shortname or emp_num) -> emp_num + display + facility.
    # FOS is fixed for the page (URL-driven), so resolve once here.
    .cn_ctx <- local({
      emp_num <- fos_filter
      display <- fos_filter
      facility <- facility_filter
      tryCatch({
        foremen <- get_foremen_lookup()
        m <- foremen[foremen$shortname == fos_filter, ]
        if (nrow(m) > 0) {
          emp_num <- as.character(m$emp_num[1]); display <- m$shortname[1]
        } else {
          m2 <- foremen[as.character(foremen$emp_num) == fos_filter, ]
          if (nrow(m2) > 0) display <- m2$shortname[1]
        }
        frow <- foremen[as.character(foremen$emp_num) == emp_num, ]
        if (nrow(frow) > 0 && (is.null(facility) || facility %in% c("", "all"))) {
          facility <- frow$facility[1]
        }
      }, error = function(e) {})
      list(emp_num = as.character(emp_num), display = display, facility = facility)
    })

    # Crew roster — depends only on the (constant) FOS, so loads once & caches.
    crew_data <- reactive({ load_fos_crew(.cn_ctx$emp_num) })

    # Ordered day labels from the selected date range (capped at 7 days).
    crew_days <- reactive({
      rng <- input$crew_date_range
      if (is.null(rng) || length(rng) < 2 || any(is.na(rng))) return(character(0))
      start <- as.Date(rng[1]); end <- as.Date(rng[2])
      if (end < start) { tmp <- start; start <- end; end <- tmp }
      seq_dates <- seq(start, end, by = "day")
      # Skip weekends: %u gives 1=Mon .. 7=Sun, so keep 1..5.
      seq_dates <- seq_dates[as.integer(format(seq_dates, "%u")) <= 5]
      if (length(seq_dates) > 6) seq_dates <- seq_dates[1:6]
      stats::setNames(format(seq_dates, "%A %b %d"), as.character(seq_dates))
    })

    holds_note <- reactiveVal(NULL)   # generated HTML string

    # Open the builder modal
    observeEvent(input$open_crew_note, {
      holds_note(NULL)
      # Default the range to the next two weekdays (skip Sat/Sun).
      d0 <- Sys.Date()
      while (as.integer(format(d0, "%u")) > 5) d0 <- d0 + 1
      d1 <- d0 + 1
      while (as.integer(format(d1, "%u")) > 5) d1 <- d1 + 1
      showModal(modalDialog(
        title = sprintf("Crew Instructions — %s (%s)", .cn_ctx$display,
                        .cn_ctx$facility),
        size = "l", easyClose = FALSE,
        # dateRangeInput has no daysofweekdisabled arg (that's dateInput only);
        # weekends are dropped downstream in crew_days(), so any range is safe.
        dateRangeInput("crew_date_range", "Work days (Sat/Sun auto-skipped)",
                       start = d0, end = d1, weekstart = 1),
        tags$p(style = "color:#666;font-size:0.9em;margin-top:-6px;",
               "One task box per person per day. Check “Day off” to mark ",
               "someone out. Status data for this FOS is added automatically."),
        uiOutput("crew_task_inputs"),
        tags$hr(),
        textAreaInput("crew_notes", "Crew notes (applies to everyone)",
                      rows = 4, width = "100%",
                      placeholder = "Detailed notes for the whole crew…"),
        tags$details(open = NA,
          tags$summary(style = "cursor:pointer;font-weight:600;",
                       "Priority order — rank up to 5 (type a new one + Enter to add your own)"),
          div(style = paste0("display:grid;grid-template-columns:",
                             "repeat(auto-fit,minmax(170px,1fr));gap:8px;margin-top:8px;"),
            lapply(1:5, function(i) {
              selectizeInput(
                paste0("crew_pri_", i), paste("Priority", i),
                choices = c("—" = "", "Structures", "SUCO", "Adulticide",
                            "Ground Prehatch", "Inspections", "Air Work",
                            "Catch Basins"),
                selected = switch(as.character(i),
                                  "1" = "Ground Prehatch", "2" = "Structures", ""),
                options = list(create = TRUE, placeholder = "type or pick…")
              )
            })
          )
        ),
        tags$div(style = "margin-top:10px;",
          actionButton("generate_crew_note", "Generate Report",
                       icon = icon("file-lines"),
                       style = "background:#1f5a49;color:#fff;border:none;font-weight:600;"),
          downloadButton("download_crew_note", "Download HTML",
                         style = "margin-left:8px;")
        ),
        uiOutput("crew_note_preview"),
        footer = modalButton("Close")
      ))
    })

    # Per-employee, per-day task inputs (react to crew + chosen day range)
    output$crew_task_inputs <- renderUI({
      crew <- crew_data()
      days <- crew_days()
      if (is.null(crew) || nrow(crew) == 0) {
        return(div(style = "color:#a63a2c;padding:8px 0;",
          "No crew found under this supervisor. You can still write crew notes ",
          "and generate a report with the status sections."))
      }
      if (length(days) == 0) {
        return(div(style = "color:#a63a2c;", "Pick a valid work-day range above."))
      }
      day_th <- lapply(unname(days), function(d) tags$th(style = "text-align:left;", d))
      rows <- lapply(seq_len(nrow(crew)), function(i) {
        emp <- as.character(crew$emp_num[i])
        cells <- lapply(seq_along(days), function(d) {
          tags$td(style = "padding:2px 6px;vertical-align:top;",
            textAreaInput(paste0("task_", emp, "_", d),
                          # Visually hidden label: the grid conveys employee/day
                          # position visually, but assistive tech needs each
                          # textarea to carry its own accessible name.
                          label = tags$span(class = "sr-only",
                                            paste0("Task for ", crew$shortname[i],
                                                   " on ", days[[d]])),
                          rows = 2, width = "220px", resize = "vertical"))
        })
        tags$tr(
          tags$td(style = "padding:2px 6px;vertical-align:top;white-space:nowrap;",
            tags$strong(crew$shortname[i]),
            checkboxInput(paste0("off_", emp), "Day off", value = FALSE)),
          cells
        )
      })
      div(style = "overflow-x:auto;",
        tags$table(style = "border-collapse:collapse;",
          tags$thead(tags$tr(tags$th(style = "text-align:left;", "Crew"), day_th)),
          tags$tbody(rows)))
    })

    # Gather form + live status data, build the crew-note HTML
    observeEvent(input$generate_crew_note, {
      crew <- crew_data()
      days <- crew_days()
      if (length(days) == 0) {
        showNotification("Pick a valid work-day range first.", type = "warning")
        return()
      }

      # Collect typed tasks + day-off flags
      tasks <- list()
      if (!is.null(crew) && nrow(crew) > 0) {
        for (i in seq_len(nrow(crew))) {
          emp <- as.character(crew$emp_num[i])
          for (d in seq_along(days)) {
            tasks[[paste0(emp, "_", d)]] <- input[[paste0("task_", emp, "_", d)]]
          }
          tasks[[paste0(emp, "_off")]] <- isTRUE(input[[paste0("off_", emp)]])
        }
      }

      analysis_date <- tryCatch({
        ad <- input$custom_today
        if (is.null(ad) || is.na(as.Date(ad))) Sys.Date() else as.Date(ad)
      }, error = function(e) Sys.Date())

      zv <- input$zone_filter
      zone_filter <- if (is.null(zv) || zv %in% c("1,2", "separate")) c("1","2") else zv

      suco_goal <- tryCatch({
        cfg <- get_config_threshold("goal", "suco")
        g <- if (is.list(cfg)) cfg$goal_per_facility else cfg
        as.integer(g)[1]
      }, error = function(e) 12L)
      if (length(suco_goal) == 0 || is.na(suco_goal)) suco_goal <- 12L

      withProgress(message = "Building crew report…", value = 0.2, {
        status <- list(fos_emp_num = .cn_ctx$emp_num)
        status$prehatch <- tryCatch(
          load_fos_prehatch_township(.cn_ctx$emp_num, analysis_date, zone_filter),
          error = function(e) list(summary = data.frame()))
        setProgress(0.45)
        status$structures <- tryCatch(
          load_fos_structures_township(.cn_ctx$emp_num, analysis_date, zone_filter),
          error = function(e) list(summary = data.frame()))
        setProgress(0.65)
        status$catch_basin <- tryCatch(
          load_fos_catch_basin(.cn_ctx$emp_num, .cn_ctx$facility, analysis_date, zone_filter),
          error = function(e) data.frame())
        setProgress(0.8)
        status$suco <- tryCatch(
          load_fos_suco(.cn_ctx$facility, analysis_date, zone_filter),
          error = function(e) data.frame())
        setProgress(0.9)

        priority <- c(input$crew_pri_1, input$crew_pri_2, input$crew_pri_3,
                      input$crew_pri_4, input$crew_pri_5)
        priority <- priority[!is.na(priority) & nzchar(trimws(priority))]

        days_labels <- unname(crew_days())
        week_label <- {
          dl <- as.Date(names(crew_days()))
          if (length(dl) >= 1) {
            if (length(dl) == 1) format(dl[1], "%b %d, %Y")
            else paste(format(min(dl), "%b %d"), "to", format(max(dl), "%b %d, %Y"))
          } else ""
        }

        html <- build_crew_note_html(
          fos_display = .cn_ctx$display, facility = .cn_ctx$facility,
          days = days_labels, crew = crew, tasks = tasks,
          crew_notes = input$crew_notes, priority_ladder = priority,
          status = status, week_label = week_label, suco_goal = suco_goal)
        holds_note(html)
      })
      showNotification("Report generated. Preview below; use Download HTML to save.",
                       type = "message", duration = 4)
    })

    # Live preview in an isolated iframe (so the report's own CSS is exact)
    output$crew_note_preview <- renderUI({
      html <- holds_note()
      if (is.null(html)) return(NULL)
      tagList(
        tags$h4(style = "margin-top:16px;", "Preview"),
        tags$iframe(srcdoc = html, title = "Crew note preview",
          style = "width:100%;height:60vh;border:1px solid #ccc;border-radius:6px;")
      )
    })

    output$download_crew_note <- downloadHandler(
      filename = function() {
        sprintf("crew-note-%s-%s.html",
                gsub("[^A-Za-z0-9]+", "-", .cn_ctx$display),
                format(Sys.Date(), "%Y%m%d"))
      },
      content = function(file) {
        html <- holds_note()
        if (is.null(html)) {
          html <- "<!DOCTYPE html><html><body><p>Generate the report first.</p></body></html>"
        }
        writeLines(html, file, useBytes = TRUE)
      }
    )
  }

  # =========================================================================
  # REFRESH INPUTS - Capture all inputs when refresh clicked
  # =========================================================================
  
  refresh_inputs <- eventReactive(input$refresh, {
    zone_value <- isolate(input$zone_filter)
    
    separate_zones <- (zone_value == "separate")
    parsed_zones <- if (zone_value == "1,2" || zone_value == "separate") {
      c("1", "2")
    } else {
      zone_value
    }
    
    list(
      zone_filter_raw = zone_value,
      zone_filter = parsed_zones,
      combine_zones = (zone_value == "1,2"),
      separate_zones = separate_zones,
      custom_today = isolate(input$custom_today),
      expiring_days = isolate(input$expiring_days)
    )
  })

  # Cache last refresh inputs so downstream UI can reuse without reloading
  last_refresh_inputs <- reactiveVal(NULL)
  observeEvent(input$refresh, {
    last_refresh_inputs(refresh_inputs())
  })
  
  # =========================================================================
  # DATA LOADING WITH PROGRESS INDICATORS
  # =========================================================================
  
  # Current data loading with progress bar
  current_data <- eventReactive(input$refresh, {
    inputs <- refresh_inputs()
    n_metrics <- length(metrics)
    
    # Total steps = current metrics + historical metrics (for unified progress)
    # Historical data is ALWAYS loaded (needed for value box coloring),
    # regardless of whether historical charts are shown.
    all_historical <- get_historical_metrics()
    hist_metrics <- if (!is.null(metrics_filter)) {
      intersect(metrics_filter, all_historical)
    } else {
      all_historical
    }
    total_steps <- n_metrics + length(hist_metrics)
    
    withProgress(message = "Loading data...", value = 0, {
      results <- list()
      for (i in seq_along(metrics)) {
        metric_id <- metrics[i]
        config <- registry[[metric_id]]
        
        setProgress(
          value = i / total_steps,
          detail = paste0("Current: ", config$display_name, " (", i, "/", n_metrics, ")")
        )
        
        # Use the correct load function based on overview type
        load_function <- overview_config$load_function
        
        results[[metric_id]] <- tryCatch({
          if (load_function == "load_data_by_zone") {
            load_data_by_zone(
              metric = metric_id,
              analysis_date = inputs$custom_today,
              expiring_days = inputs$expiring_days,
              zone_filter = inputs$zone_filter,
              separate_zones = inputs$separate_zones
            )
          } else if (load_function == "load_data_by_facility") {
            load_data_by_facility(
              metric = metric_id,
              analysis_date = inputs$custom_today,
              expiring_days = inputs$expiring_days,
              zone_filter = inputs$zone_filter,
              separate_zones = inputs$separate_zones
            )
          } else if (load_function == "load_data_by_fos") {
            load_data_by_fos(
              metric = metric_id,
              analysis_date = inputs$custom_today,
              expiring_days = inputs$expiring_days,
              zone_filter = inputs$zone_filter,
              separate_zones = inputs$separate_zones,
              facility_filter = facility_filter,
              fos_filter = fos_filter
            )
          } else {
            load_data_by_zone(
              metric = metric_id,
              analysis_date = inputs$custom_today,
              expiring_days = inputs$expiring_days,
              zone_filter = inputs$zone_filter,
              separate_zones = inputs$separate_zones
            )
          }
        }, error = function(e) {
          cat("ERROR loading current", metric_id, ":", e$message, "\n")
          data.frame()
        })
      }
      
      # Store total_steps and n_metrics in attribute so historical_data can continue the bar
      attr(results, "progress_offset") <- n_metrics
      attr(results, "total_steps") <- total_steps
      
      results
    })
  })
  
  # Historical data loading with progress bar (continues the same progress bar)
  # Loaded on demand for chart rendering. Value box coloring no longer blocks on this —
  # it uses get_cached_current_week_value() (Redis-cached) as a fast fallback.
  # The `include_historical` flag only controls whether chart outputs are created.
  historical_data <- {
    eventReactive(input$refresh, {
      inputs <- refresh_inputs()
      years <- get_historical_year_range(10, inputs$custom_today)
      
      # Use filtered metrics if provided, otherwise get all historical metrics
      all_historical <- get_historical_metrics()
      hist_metrics <- if (!is.null(metrics_filter)) {
        intersect(metrics_filter, all_historical)
      } else {
        all_historical
      }
      
      # If no historical metrics to load, return empty list
      if (length(hist_metrics) == 0) {
        return(list())
      }
      
      n_hist <- length(hist_metrics)
      n_current <- length(metrics)
      total_steps <- n_current + n_hist
      
      withProgress(message = "Loading historical data...", value = n_current / total_steps, {
        results <- list()
        for (i in seq_along(hist_metrics)) {
          metric_id <- hist_metrics[i]
          config <- registry[[metric_id]]
          
          setProgress(
            value = (n_current + i) / total_steps,
            detail = paste0("Historical: ", config$display_name, " (", i, "/", n_hist, ")")
          )
          
          results[[metric_id]] <- tryCatch({
            load_historical_comparison_data(
              metric = metric_id,
              start_year = years$start_year,
              end_year = years$end_year,
              display_metric = config$display_metric,
              zone_filter = inputs$zone_filter,
              analysis_date = inputs$custom_today,
              overview_type = overview_type,
              facility_filter = facility_filter
            )
          }, error = function(e) {
            cat("ERROR loading historical", metric_id, ":", e$message, "\n")
            list(average = data.frame(), current = data.frame(), yearly_data = data.frame())
          })
        }
        setProgress(value = 1, detail = "All data loaded!")
        results
      })
    })
  }
  
  # =========================================================================
  # SETUP ALL CHART OUTPUTS
  # =========================================================================
  
  # Determine chart function based on overview type
  # District and facilities views need clickable charts for drill-down
  chart_function <- if (overview_type == "district") {
    create_zone_chart  # always clickable
  } else if (overview_type == "facilities" && overview_config$enable_drill_down) {
    # Facilities view with drill-down: make bars clickable for FOS navigation
    function(data, title, y_label, theme, metric_type, metric_config = NULL, ...) {
      create_overview_chart(data, title, y_label, theme, metric_type, metric_config, clickable = TRUE)
    }
  } else {
    create_overview_chart
  }
  
  # Dashboard-level status color key (one per screen, not per chart)
  output$status_legend <- renderUI({
    create_status_legend(theme = current_theme())
  })
  outputOptions(output, "status_legend", suspendWhenHidden = FALSE)

  # Setup legend outputs for all current metrics
  lapply(metrics, function(metric_id) {
    local({
      local_metric_id <- metric_id
      legend_id <- paste0(local_metric_id, "_legend")
      
      output[[legend_id]] <- renderUI({
        create_overview_legend(theme = current_theme(), metric_id = local_metric_id)
      })
    })
  })
  
  # Enable legend rendering even when hidden (charts start hidden)
  lapply(metrics, function(metric_id) {
    legend_id <- paste0(metric_id, "_legend")
    outputOptions(output, legend_id, suspendWhenHidden = FALSE)
  })
  
  # Setup current charts - each watches the current_data reactive
  lapply(metrics, function(metric_id) {
    local({
      local_metric_id <- metric_id
      local_config <- registry[[metric_id]]
      output_id <- paste0(local_metric_id, "_chart")
      
      output[[output_id]] <- renderPlotly({
        req(current_data())
        data <- current_data()[[local_metric_id]]
        
        if (is.null(data) || nrow(data) == 0) {
          return(create_empty_chart(local_config$display_name, "No data available"))
        }
        
        # Check if this metric supports chart type selection
        chart_type <- "bar"  # default
        if (!is.null(local_config$chart_types) && length(local_config$chart_types) > 1) {
          chart_type_input <- input[[paste0(local_metric_id, "_chart_type")]]
          if (!is.null(chart_type_input)) {
            chart_type <- chart_type_input
          }
        }
        
        # Choose chart function based on chart type
        if (chart_type == "pie" && "pie" %in% local_config$chart_types) {
          create_overview_pie_chart(
            data = data,
            title = paste(local_config$display_name, "Progress"),
            theme = current_theme(),
            metric_type = local_metric_id
          )
        } else {
          chart_function(
            data = data,
            title = paste(local_config$display_name, "Progress"),
            y_label = local_config$y_label,
            theme = current_theme(),
            metric_type = local_metric_id,
            metric_config = local_config
          )
        }
      })
      
      # CRITICAL: Don't suspend rendering when chart is hidden
      # This ensures charts in hidden category sections still render
      outputOptions(output, output_id, suspendWhenHidden = FALSE)
    })
  })
  
  # Setup historical charts
  if (include_historical) {
    lapply(metrics, function(metric_id) {
      local({
        local_metric_id <- metric_id
        local_config <- registry[[metric_id]]
        local_overview_type <- overview_type
        output_id <- paste0(local_metric_id, "_historical_chart")
        
        output[[output_id]] <- renderPlotly({
          req(historical_data())
          hist_data <- historical_data()[[local_metric_id]]
          
          # Fires once per metric on every historical render - gated so it
          # costs nothing unless options(mmcd.debug = TRUE) is set.
          mmcd_debug("DEBUG Historical", local_metric_id, ":\n")
          mmcd_debug("  - Average rows:", if (!is.null(hist_data$average)) nrow(hist_data$average) else "NULL", "\n")
          mmcd_debug("  - Current rows:", if (!is.null(hist_data$current)) nrow(hist_data$current) else "NULL", "\n")
          mmcd_debug("  - Yearly data rows:", if (!is.null(hist_data$yearly_data)) nrow(hist_data$yearly_data) else "NULL", "\n")
          
          # Check if this metric uses yearly grouped chart
          if (isTRUE(local_config$historical_type == "yearly_grouped")) {
            if (is.null(hist_data$yearly_data) || nrow(hist_data$yearly_data) == 0) {
              return(create_empty_chart(
                paste(local_config$display_name, "Historical"),
                "No historical data available"
              ))
            }
            
            y_label <- if (local_config$has_acres) {
              paste(local_config$short_name, "Acres")
            } else {
              local_config$y_label
            }
            
            return(create_yearly_grouped_chart(
              data = hist_data$yearly_data,
              title = paste(local_config$display_name, "- Yearly Totals"),
              y_label = y_label,
              theme = current_theme(),
              overview_type = local_overview_type
            ))
          }
          
          # Standard comparison chart
          if (is.null(hist_data) || 
              (is.null(hist_data$average) || nrow(hist_data$average) == 0) &&
              (is.null(hist_data$current) || nrow(hist_data$current) == 0)) {
            return(create_empty_chart(
              paste(local_config$display_name, "Historical"),
              "Loading..."
            ))
          }
          
          y_label <- if (local_config$has_acres) {
            paste(local_config$short_name, "Acres")
          } else {
            local_config$y_label
          }
          
          create_comparison_chart(
            avg_data = hist_data$average,
            current_data = hist_data$current,
            title = paste(local_config$display_name, "- Historical"),
            y_label = y_label,
            bar_color = get_metric_bg_color(local_config, current_theme()),
            theme = current_theme(),
            ten_year_avg_data = hist_data$ten_year_average
          )
        })
        
        # CRITICAL: Don't suspend rendering when chart is hidden
        outputOptions(output, output_id, suspendWhenHidden = FALSE)
      })
    })
  }
  
  # =========================================================================
  # DRILL-DOWN CLICK HANDLERS
  # =========================================================================
  
  # District view: bar chart clicks drill down to facilities
  if (overview_config$enable_drill_down && overview_type == "district") {
    lapply(metrics, function(metric_id) {
      observeEvent(event_data("plotly_click", source = metric_id), {
        click_data <- event_data("plotly_click", source = metric_id)
        if (!is.null(click_data)) {
          # Debug the click data (use paste to safely handle list-type fields)
          cat("DEBUG: Click event for", metric_id, "- x:", paste(click_data$x, collapse=","), "y:", paste(click_data$y, collapse=","), "key:", paste(click_data$key, collapse=","), "pointNumber:", paste(click_data$pointNumber, collapse=","), "\n")
          
          # Get current zone filter to understand data structure
          current_zone_filter <- input$zone_filter
          cat("DEBUG: Current zone filter:", current_zone_filter, "\n")
          
          # Zone determination logic based on current filter and click position
          zone_clicked <- NULL
          
          # Use key aesthetic for reliable label (y returns factor level after coord_flip)
          display_name <- as.character(click_data$key)
          # Guard against missing key (happens if click lands on a bar trace without key aesthetic)
          if (length(display_name) == 0 || is.na(display_name) || display_name == "NULL") {
            display_name <- NULL
          }
          # Additional fallback: derive label from x/y/text payload when key is absent
          if (is.null(display_name)) {
            if (!is.null(click_data$y) && length(click_data$y) > 0) {
              display_name <- as.character(click_data$y)
            }
            if ((is.null(display_name) || display_name == "NULL") &&
                !is.null(click_data$x) && length(click_data$x) > 0) {
              display_name <- as.character(click_data$x)
            }
            if ((is.null(display_name) || display_name == "NULL") &&
                !is.null(click_data$text) && length(click_data$text) > 0) {
              text_val <- as.character(click_data$text)
              if (grepl("P1", text_val, ignore.case = TRUE)) {
                display_name <- "P1"
              } else if (grepl("P2", text_val, ignore.case = TRUE)) {
                display_name <- "P2"
              }
            }
          }
          
          if (current_zone_filter == "1,2") {
            if (!is.null(display_name) && display_name != "NULL") {
              if (grepl("P1", display_name, ignore.case = TRUE)) {
                zone_clicked <- "P1"
              } else if (grepl("P2", display_name, ignore.case = TRUE)) {
                zone_clicked <- "P2"  
              } else {
                # Combined bar - pass the combined filter
                zone_clicked <- "1,2"
              }
            }
          } else if (current_zone_filter %in% c("1", "2")) {
            # Single zone selected - pass through the current filter
            zone_clicked <- if (current_zone_filter == "1") "P1" else "P2"
          } else if (current_zone_filter == "separate") {
            # Separate zones - use key to determine which zone was clicked
            if (!is.null(display_name) && display_name != "NULL") {
              if (grepl("P1", display_name, ignore.case = TRUE)) {
                zone_clicked <- "P1"
              } else if (grepl("P2", display_name, ignore.case = TRUE)) {
                zone_clicked <- "P2"
              }
            }
            # Fallback to pointNumber if key didn't help
            if (is.null(zone_clicked) && !is.null(click_data$pointNumber)) {
              zone_clicked <- if (click_data$pointNumber == 0) "P1" else "P2"
            }
          }
          
          cat("DEBUG: Determined zone_clicked:", zone_clicked, "\n")

          # For district -> facilities drill-down, preserve the current zone filter mode
          # from the parent view (requested behavior):
          # - separate stays separate
          # - 1,2 stays combined
          # - 1 or 2 stays single-zone
          zone_for_drilldown <- current_zone_filter
          
          # Navigate with the determined zone and clicked metric
          # Pass zone_filter_raw to preserve 'separate' mode in the drill-down URL
          navigate_to_overview(
            session, 
            overview_config$drill_down_target,
            zone_for_drilldown,
            input$custom_today, 
            input$expiring_days,
            current_theme(),
            metric_id,  # Pass the clicked metric
            zone_filter_raw = current_zone_filter
          )
        }
      })
    })
  }
  
  # Drill-down button click handler (button revealed alongside chart on value box click)
  if (overview_config$enable_drill_down) {
    observeEvent(input$drill_down_btn, {
      metric_id <- input$drill_down_btn
      cat("DEBUG: Drill-down button clicked for metric:", metric_id, "\n")
      navigate_to_overview(
        session,
        overview_config$drill_down_target,
        NULL,
        isolate(input$custom_today),
        isolate(input$expiring_days),
        current_theme(),
        metric_id = metric_id,
        zone_filter_raw = isolate(input$zone_filter)
      )
    })
  }
  
  # Facility drill-down button click handler (button in facility detail boxes area)
  if (overview_type == "facilities" && overview_config$enable_drill_down) {
    observeEvent(input$drill_down_facility_btn, {
      facility_name <- input$drill_down_facility_btn
      cat("DEBUG: Facility drill-down button clicked for:", facility_name, "\n")
      
      # Strip zone suffix if present (e.g., "Maple Grove (P1)" -> "Maple Grove")
      zone_from_name <- NULL
      clean_facility <- facility_name
      if (grepl("\\(P[12]\\)$", facility_name)) {
        zone_from_name <- gsub(".*\\(P([12])\\)$", "\\1", facility_name)
        clean_facility <- trimws(gsub("\\s*\\(P[12]\\)$", "", facility_name))
      }
      
      zone_value <- isolate(input$zone_filter)
      zone_clicked <- if (!is.null(zone_from_name)) {
        paste0("P", zone_from_name)
      } else if (zone_value %in% c("1", "2")) {
        paste0("P", zone_value)
      } else {
        "1,2"
      }
      
      # Use the first metric in the filter (or first metric overall)
      metric_id <- if (!is.null(metrics_filter) && length(metrics_filter) > 0) {
        metrics_filter[1]
      } else {
        metrics[1]
      }
      
      navigate_to_overview(
        session,
        "fos_overview",
        zone_clicked,
        isolate(input$custom_today),
        isolate(input$expiring_days),
        current_theme(),
        metric_id = metric_id,
        facility_clicked = clean_facility,
        zone_filter_raw = zone_value
      )
    })
  }

  # Facilities view: stat box click shows hidden detail boxes (JS toggles the container)
  # Bar chart click drills down to FOS
  if (overview_type == "facilities") {
    # Stat box click just triggers detail boxes (handled by renderUI below + JS toggle)
    observeEvent(input$selected_facility, {
      facility <- input$selected_facility
      if (!is.null(facility) && facility != "") {
        cat("DEBUG: Facility stat box clicked - showing detail boxes for:", facility, "\n")
        # The detail_boxes renderUI reacts to input$selected_facility automatically
      }
    })
    
    # Bar chart click navigates to FOS drill-down
    if (overview_config$enable_drill_down) {
      lapply(metrics, function(metric_id) {
        local({
          local_metric_id <- metric_id
          observeEvent(event_data("plotly_click", source = local_metric_id), {
            click_data <- event_data("plotly_click", source = local_metric_id)
            if (!is.null(click_data)) {
              cat("DEBUG: Facilities chart bar clicked for", local_metric_id, "\n")
              cat("DEBUG: Click data - x:", paste(click_data$x, collapse=","), "y:", paste(click_data$y, collapse=","), "key:", paste(click_data$key, collapse=","), "\n")
              
              # Use key aesthetic for reliable facility name (y returns factor level after coord_flip)
              facility_clicked <- as.character(click_data$key)
              # Guard against NA key (happens if click lands on a bar trace without key aesthetic)
              if (is.na(facility_clicked)) facility_clicked <- as.character(click_data$x)
              
              # Strip zone suffix from facility name (e.g., "Maple Grove (P1)" -> "Maple Grove")
              # and extract zone info
              zone_value <- isolate(input$zone_filter)
              zone_from_name <- NULL
              if (grepl("\\(P[12]\\)$", facility_clicked)) {
                zone_from_name <- gsub(".*\\(P([12])\\)$", "\\1", facility_clicked)
                facility_clicked <- trimws(gsub("\\s*\\(P[12]\\)$", "", facility_clicked))
              }
              
              zone_clicked <- if (!is.null(zone_from_name)) {
                paste0("P", zone_from_name)
              } else if (zone_value %in% c("1", "2")) {
                paste0("P", zone_value)
              } else {
                "1,2"
              }
              
              navigate_to_overview(
                session,
                "fos_overview",
                zone_clicked,
                isolate(input$custom_today),
                isolate(input$expiring_days),
                current_theme(),
                metric_id = local_metric_id,
                facility_clicked = facility_clicked,
                zone_filter_raw = zone_value
              )
            }
          })
        })
      })
    }
  }
  
  # FOS view: FOS stat box click to show detail value boxes
  if (overview_type == "fos") {
    observeEvent(input$selected_fos, {
      fos <- input$selected_fos
      if (!is.null(fos) && fos != "") {
        cat("DEBUG: FOS clicked:", fos, "\n")
      }
    })
  }
  
  # =========================================================================
  # SUMMARY STATS OUTPUT
  # =========================================================================
  
  # When current data is ready, tell the client to swap skeleton for real content
  # NOTE: hideLoadingSkeleton is now sent from renderUI below so the swap
  # only happens AFTER value boxes are generated (prevents empty wrapper).
  
  cat("\\n=== [DEBUG] ABOUT TO DEFINE summary_stats renderUI ===\\n")
  flush.console()

  output$summary_stats <- renderUI({
    message("[RENDER-UI] === summary_stats renderUI ENTERED ===")
    
    # Try to get current_data
    data_result <- tryCatch({
      cd <- current_data()
      message("[RENDER-UI] current_data() returned ", length(cd), " items")
      cd
    }, error = function(e) {
      message("[RENDER-UI] current_data() ERROR: ", e$message)
      NULL
    })
    
    if (is.null(data_result) || length(data_result) == 0) {
      message("[RENDER-UI] No data - showing fallback")
      session$sendCustomMessage("hideLoadingSkeleton", TRUE)
      return(div(class = "alert alert-warning", "No data loaded yet. Click Refresh to load data."))
    }
    
    # Get analysis date
    inputs <- tryCatch(refresh_inputs(), error = function(e) {
      message("[RENDER-UI] refresh_inputs() ERROR: ", e$message)
      list(custom_today = Sys.Date())
    })
    analysis_date <- if (!is.null(inputs$custom_today)) inputs$custom_today else Sys.Date()
    
    # PERFORMANCE: Do NOT wait for historical_data() here.
    # Value box colors use get_cached_current_week_value() fallback when
    # historical_data is NULL, which is fast (Redis-cached).
    # Historical data is only needed for chart rendering (loaded on demand).
    
    message("[RENDER-UI] About to call generate_summary_stats")
    
    # Generate value boxes
    render_start <- proc.time()
    result <- tryCatch({
      stats <- generate_summary_stats(data_result, metrics_filter, overview_type, analysis_date, NULL, zone_filter = inputs$zone_filter, fos_filter = fos_filter, separate_zones = isTRUE(inputs$separate_zones), theme = current_theme())
      render_elapsed <- (proc.time() - render_start)[["elapsed"]]
      message(sprintf("[RENDER-UI] generate_summary_stats SUCCESS (%.2fs)", render_elapsed))
      stats
    }, error = function(e) {
      message("[RENDER-UI] generate_summary_stats ERROR: ", e$message)
      div(
        class = "alert alert-danger",
        style = "margin: 10px 0;",
        icon("exclamation-circle"),
        strong(" Dashboard rendering error: "),
        e$message
      )
    })
    
    # Hide skeleton and show content
    session$sendCustomMessage("hideLoadingSkeleton", TRUE)
    message("[RENDER-UI] hideLoadingSkeleton sent, returning result")
    
    result
  })
  
  # CRITICAL: The summary_stats_wrapper div starts with display:none,
  # which causes Shiny to suspend this output and never render it.
  # This tells Shiny to always render it regardless of visibility.
  outputOptions(output, "summary_stats", suspendWhenHidden = FALSE)
  
  # =========================================================================
  # AUTO-POPULATE HISTORICAL CACHE (runs once at startup)
  # =========================================================================
  # If historical cache is empty, auto-regenerate it so value box colors work.
  # This runs ONCE when current_data fires (data is loaded), not inside renderUI.
  .hist_populated <- reactiveVal(FALSE)
  observeEvent(current_data(), {
    if (!.hist_populated()) {
      .hist_populated(TRUE)
      cache <- load_hist_cache()
      if (is.null(cache)) {
        showNotification(
          "Historical cache is empty — computing 10-year averages for value box colors. This may take a minute on first load...",
          type = "warning", duration = NULL, id = "hist_cache_notify"
        )
        tryCatch({
          if (exists("regenerate_historical_cache", mode = "function")) {
            regen_cache <- regenerate_historical_cache()
            if (!is.null(regen_cache) && length(regen_cache$averages) > 0) {
              .hist_cache$data <- regen_cache
              showNotification(
                paste("Historical cache populated:", length(regen_cache$averages), "metrics cached. Refresh to see colored value boxes."),
                type = "message", duration = 10, id = "hist_cache_notify"
              )
            }
          }
        }, error = function(e) {
          showNotification(
            paste("Historical cache regeneration failed:", e$message),
            type = "error", duration = 10, id = "hist_cache_notify"
          )
        })
      } else {
        showNotification(
          paste("Historical averages loaded from cache (", length(cache$averages), " metrics)"),
          type = "message", duration = 5
        )
      }
    }
  }, once = FALSE, ignoreInit = TRUE)
  
  # Fallback: if summary_stats renderUI fails before sending hideLoadingSkeleton
  # (e.g., req(current_data()) throws because the reactive errored),
  # this observer ensures the skeleton is eventually hidden so the user isn't stuck.
  observeEvent(current_data(), {
    message("[FALLBACK] current_data() has fired! Data has ", length(current_data()), " metrics")
    session$sendCustomMessage("hideLoadingSkeleton", TRUE)
  })
  
  # =========================================================================
  # FACILITY DETAIL BOXES (for facilities view drill-down)
  # =========================================================================
  
  output$facility_detail_boxes <- renderUI({
    tryCatch({
      req(current_data())
      
      # Determine what was selected: FOS or facility
      selected_entity <- NULL
      entity_type <- NULL
      
      if (overview_type == "fos" && !is.null(input$selected_fos) && input$selected_fos != "") {
        selected_entity <- input$selected_fos
        entity_type <- "fos"
      } else if (!is.null(input$selected_facility) && input$selected_facility != "") {
        selected_entity <- input$selected_facility
        entity_type <- "facility"
      }
      
      req(selected_entity)

      inputs <- last_refresh_inputs()
      if (is.null(inputs)) {
        return(div(
          class = "alert alert-info",
          style = "margin: 10px 0;",
          icon("sync"), " ",
          "Press Refresh to load details."
        ))
      }
      
      if (is.null(metrics_filter) || length(metrics_filter) == 0) {
        return(div(
          class = "alert alert-info",
          "Select a metric category to see details."
        ))
      }
      
      # For now, use the first (should be only) metric in the filter
      metric_id <- metrics_filter[1]
      
      # Check if this metric supports detail boxes
      if (!has_detail_boxes(metric_id)) {
        return(div(
          class = "alert alert-info",
          style = "margin: 10px 0;",
          icon("info-circle"), " ",
          "Detail breakdown not yet available for this metric."
        ))
      }

      # Use already-loaded data (avoid reloading)
      preloaded_detail <- current_data()[[metric_id]]
      if (!is.null(preloaded_detail) && nrow(preloaded_detail) > 0) {
        entity_key <- trimws(tolower(selected_entity))
        
        if (entity_type == "fos") {
          # Match by fos column or display_name
          fos_match <- if ("fos" %in% names(preloaded_detail)) {
            trimws(tolower(as.character(preloaded_detail$fos))) == entity_key
          } else {
            rep(FALSE, nrow(preloaded_detail))
          }
          display_match <- if ("display_name" %in% names(preloaded_detail)) {
            trimws(tolower(as.character(preloaded_detail$display_name))) == entity_key
          } else {
            rep(FALSE, nrow(preloaded_detail))
          }
          preloaded_detail <- preloaded_detail[fos_match | display_match, , drop = FALSE]
        } else {
          # Match by facility
          facility_match <- if ("facility" %in% names(preloaded_detail)) {
            trimws(tolower(as.character(preloaded_detail$facility))) == entity_key
          } else {
            rep(FALSE, nrow(preloaded_detail))
          }
          display_match <- if ("display_name" %in% names(preloaded_detail)) {
            trimws(tolower(as.character(preloaded_detail$display_name))) == entity_key
          } else {
            rep(FALSE, nrow(preloaded_detail))
          }
          preloaded_detail <- preloaded_detail[facility_match | display_match, , drop = FALSE]
        }
      }

      # Get display name for header
      header_label <- selected_entity
      if (entity_type == "fos") {
        # Try to get FOS shortname from data
        for (mid in metrics) {
          md <- current_data()[[mid]]
          if (!is.null(md) && "fos" %in% names(md) && "display_name" %in% names(md)) {
            match_row <- md[md$fos == selected_entity, ]
            if (nrow(match_row) > 0) {
              header_label <- as.character(match_row$display_name[1])
              break
            }
          }
        }
      } else if (entity_type == "facility") {
        # Map facility short code to full display name
        header_label <- get_facility_display_names(selected_entity)
      }

      # Generate the detail boxes (reuse existing generator)
      generate_facility_detail_boxes(
        metric_id = metric_id,
        facility = header_label,
        zone_filter = inputs$zone_filter,
        analysis_date = inputs$custom_today,
        expiring_days = inputs$expiring_days,
        theme = current_theme(),
        detail_data = preloaded_detail
      )
    }, error = function(e) {
      div(
        class = "alert alert-danger",
        style = "margin: 10px 0; word-break: break-word;",
        icon("exclamation-circle"), " ",
        strong("Error loading details:"), br(),
        code(e$message)
      )
    })
  })

  # Ensure detail boxes render even when container is hidden
  outputOptions(output, "facility_detail_boxes", suspendWhenHidden = FALSE)
  
  # =========================================================================
  # LAST UPDATED TIMESTAMP
  # =========================================================================
  
  output$last_updated <- renderText({
    req(current_data())
    paste("Last updated:", format(Sys.time(), "%Y-%m-%d %H:%M:%S"))
  })
  
  # Return the reactives for external use if needed
  list(
    current_data = current_data,
    historical_data = historical_data,
    refresh_inputs = refresh_inputs
  )
}

# =============================================================================
# NAVIGATION HELPER
# =============================================================================

#' Navigate to another overview view (district -> facilities -> fos)
#' Builds a URL with parameters and sends a JavaScript navigate message.
#' @param session Shiny session
#' @param target Target view: "facilities_overview", "fos_overview", or "district"
#' @param zone_clicked Zone value (various formats: "P1", "1", "separate", etc.)
#' @param analysis_date Analysis date
#' @param expiring_days Expiring days setting
#' @param color_theme Current color theme
#' @param metric_id Optional metric ID to filter
#' @param facility_clicked Optional facility name for FOS drill-down
#' @param zone_filter_raw Optional raw zone filter to preserve in URL
#' @export
navigate_to_overview <- function(session, target, zone_clicked, analysis_date, expiring_days, color_theme = "MMCD", metric_id = NULL, facility_clicked = NULL, zone_filter_raw = NULL) {
  # Sanitize inputs: convert NA to NULL, handle zero-length vectors
  if (length(zone_clicked) == 0 || (length(zone_clicked) == 1 && is.na(zone_clicked))) zone_clicked <- NULL
  if (length(facility_clicked) == 0 || (length(facility_clicked) == 1 && is.na(facility_clicked))) facility_clicked <- NULL
  if (length(zone_filter_raw) == 0 || (length(zone_filter_raw) == 1 && is.na(zone_filter_raw))) zone_filter_raw <- NULL

  # Debug the input
  cat("DEBUG navigate_to_overview: zone_clicked =", zone_clicked, "class =", class(zone_clicked), "\n")
  cat("DEBUG navigate_to_overview: target =", target, "facility_clicked =", facility_clicked, "zone_filter_raw =", zone_filter_raw, "\n")

  # Extract zone number from different possible formats.
  # zone_clicked can be:
  #   1. A filter mode value ("separate", "1", "2", "1,2") from parent filter
  #   2. A clicked zone value ("P1", "P2") from bar click
  #   3. A numeric point index (0, 1) from Plotly
  zone_num <- NA

  if (is.character(zone_clicked)) {
    # Handle filter mode values from parent (highest priority)
    if (zone_clicked == "separate") {
      zone_num <- "separate"
    } else if (zone_clicked == "1,2") {
      zone_num <- NULL  # Omit from URL - combined is the default
    } else if (zone_clicked %in% c("1", "2")) {
      zone_num <- zone_clicked
    }
    # Handle clicked zone values (backward compatibility with bar clicks)
    else if (zone_clicked == "P1") {
      zone_num <- "1"
    } else if (zone_clicked == "P2") {
      zone_num <- "2"
    }
  } else if (is.numeric(zone_clicked)) {
    # Handle Plotly point index (0 = first point = P1, 1 = second point = P2)
    if (zone_clicked == 0) {
      zone_num <- "1"
    } else if (zone_clicked == 1) {
      zone_num <- "2"
    }
  }

  # Fallback: if zone_num is still NA (couldn't parse), clear it
  if (!is.null(zone_num) && length(zone_num) == 1 && is.na(zone_num)) {
    if (!is.null(zone_clicked)) {
      cat("WARNING: Could not determine zone from clicked value:", zone_clicked, "\n")
    }
    zone_num <- NULL
  }

  cat("DEBUG: Final zone_num =", zone_num, "\n")

  # Map target to unified app view
  view_param <- switch(target,
    "facilities_overview" = "facility",
    "fos_overview" = "fos",
    "district"  # default
  )

  # Build URL with parameters for unified app
  base_url <- "/overview/"
  params <- list()
  params$view <- view_param
  if (!is.null(zone_num) && !is.na(zone_num)) {
    params$zone <- zone_num
  }
  # Add metric filter if specified
  if (!is.null(metric_id)) {
    params$metric <- metric_id
  }
  # Add facility filter if specified (for FOS drill-down)
  if (!is.null(facility_clicked) && facility_clicked != "all") {
    params$facility <- facility_clicked
  }
  params$date <- as.character(analysis_date)
  params$expiring <- expiring_days
  params$theme <- color_theme

  # Build query string
  query_parts <- paste(names(params), params, sep="=", collapse="&")
  url <- paste0(base_url, "?", query_parts)

  cat("DEBUG: Final URL =", url, "\n")

  # Navigate using JavaScript
  session$sendCustomMessage("navigate", url)
}
