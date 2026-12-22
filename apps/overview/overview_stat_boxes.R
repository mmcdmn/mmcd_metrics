# Overview Stat Boxes & Summary Stats
# =============================================================================
# Data loaders for facility detail boxes, display helpers
# (calculate_display_pct, extract_weekly_values), and the
# generate_summary_stats() UI builder.
# Extracted from dynamic_server.R for readability.
# =============================================================================

# =============================================================================
# DYNAMIC DATA LOADERS - Iterate through registry
# =============================================================================



# =============================================================================
# DETAIL VALUE BOXES GENERATOR
# =============================================================================

#' Generate detail value boxes for a specific facility drill-down
#' Shows detailed metrics (active, expiring, expired, etc.) for a single facility
#' 
#' @param metric_id The metric ID
#' @param facility The facility name to filter by
#' @param zone_filter Vector of zones to include
#' @param analysis_date Date for analysis
#' @param expiring_days Days until expiring
#' @param theme Current color theme
#' @param detail_data Optional preloaded detail data frame (avoid reloading)
#' @return UI element with detail value boxes or NULL if not supported
#' @export
generate_facility_detail_boxes <- function(metric_id, facility, zone_filter, 
                                           analysis_date, expiring_days, theme = "MMCD",
                                           detail_data = NULL) {
  # Get metric config
  config <- get_metric_config(metric_id)
  if (is.null(config)) return(NULL)
  
  # Check if this metric has detail boxes defined
  detail_boxes <- get_metric_detail_boxes(metric_id)
  if (is.null(detail_boxes)) return(NULL)
  
  # Load detailed data for this specific facility (unless provided)
  tryCatch({
    if (is.null(detail_data)) {
      # Use load_data_by_facility with the facility filter
      detail_data <- load_data_by_facility(
        metric = metric_id,
        analysis_date = analysis_date,
        expiring_days = expiring_days,
        zone_filter = zone_filter,
        separate_zones = FALSE,
        facility_filter = facility
      )
    }
    if (is.null(detail_data) || nrow(detail_data) == 0) {
      return(div(
        class = "alert alert-warning",
        style = "margin: 10px 0;",
        icon("exclamation-triangle"), " ",
        "No data available for ", facility
      ))
    }
    
    # Normalize column names if needed (fallbacks for *_count or *_acres)
    if (!"total" %in% names(detail_data)) {
      if ("total_count" %in% names(detail_data)) {
        detail_data$total <- detail_data$total_count
      } else if ("total_acres" %in% names(detail_data)) {
        detail_data$total <- detail_data$total_acres
      }
    }
    if (!"active" %in% names(detail_data)) {
      if ("active_count" %in% names(detail_data)) {
        detail_data$active <- detail_data$active_count
      } else if ("active_acres" %in% names(detail_data)) {
        detail_data$active <- detail_data$active_acres
      }
    }
    if (!"expiring" %in% names(detail_data)) {
      if ("expiring_count" %in% names(detail_data)) {
        detail_data$expiring <- detail_data$expiring_count
      } else if ("expiring_acres" %in% names(detail_data)) {
        detail_data$expiring <- detail_data$expiring_acres
      }
    }

    # For cattail_treatments and air_sites: compute 'treated' = active - expiring
    # active = treated + need_treatment, expiring = need_treatment only
    if (metric_id %in% c("cattail_treatments", "air_sites")) {
      detail_data$treated <- detail_data$active - detail_data$expiring
    }
    
    # Get status colors
    status_colors <- get_status_colors(theme = theme)
    
    # Generate detail boxes from config
    n_boxes <- length(detail_boxes)
    col_width <- max(2, floor(12 / n_boxes))  # At least 2 columns wide
    
    box_elements <- lapply(detail_boxes, function(box_def) {
      # Get value from data - column names should match (total, active, expiring)
      value <- if (box_def$column %in% names(detail_data)) {
        sum(detail_data[[box_def$column]], na.rm = TRUE)
      } else {
        NA
      }
      
      # Skip this box if no data
      if (is.na(value)) return(NULL)
      
      # Round if it's a decimal (acres)
      display_value <- if (is.numeric(value) && value %% 1 != 0) {
        format(round(value, 1), big.mark = ",")
      } else {
        format(value, big.mark = ",")
      }
      
      # Get color based on status
      bg_color <- if (!is.null(box_def$status) && box_def$status %in% names(status_colors)) {
        unname(status_colors[box_def$status])
      } else {
        get_metric_bg_color(config, theme)
      }
      
      column(col_width,
        create_stat_box(
          value = display_value,
          title = box_def$title,
          bg_color = bg_color,
          icon = icon(box_def$icon),
          icon_type = "fontawesome",
          theme = theme
        )
      )
    })
    
    # Remove NULL elements
    box_elements <- Filter(Negate(is.null), box_elements)
    
    if (length(box_elements) == 0) {
      # Log columns for debugging if detail boxes failed
      cat("Detail boxes missing columns for", metric_id, "facility", facility, "\n")
      cat("Available columns:", paste(names(detail_data), collapse = ", "), "\n")
      return(div(
        class = "alert alert-info",
        style = "margin: 10px 0;",
        icon("info-circle"), " ",
        "Detail breakdown not available for ", facility
      ))
    }
    
    # Return container with facility header, detail boxes, and drill-down button
    facility_display <- get_facility_display_names(facility)
    div(class = "facility-detail-boxes-container",
      div(class = "facility-detail-header",
        icon("building"), " ", facility_display, " - ", config$display_name, " Details",
        tags$button(
          class = "drill-down-btn",
          style = "position: relative; float: right; margin-top: -2px;",
          `data-facility` = facility,
          icon("arrow-right"), " Drill Down to FOS"
        )
      ),
      fluidRow(class = "facility-detail-boxes", box_elements)
    )
    
  }, error = function(e) {
    warning(paste("Error generating detail boxes for", metric_id, ":", e$message))
    return(div(
      class = "alert alert-danger",
      style = "margin: 10px 0;",
      icon("exclamation-circle"), " ",
      "Error loading details: ", e$message
    ))
  })
}

# =============================================================================
# SHARED HELPERS - Reduce duplication across views
# =============================================================================

#' Calculate display percentage/value for a metric
#' Used in facilities, FOS, and district views to avoid triple duplication
#' @param metric_id The metric ID
#' @param config The metric config from registry
#' @param total Total count/acres
#' @param active Active count/acres
#' @param expiring Expiring count/acres
#' @param metric_data Optional full data frame (for raw_value_column)
#' @return Named list: pct (display value), display_value (formatted string)
calculate_display_pct <- function(metric_id, config, total, active, expiring, metric_data = NULL) {
  # --- SUCO Goal: show facilities-at-goal / total-facilities (district) or completed/goal (facility) ---
  if (isTRUE(config$display_as_goal)) {
    goal_per_fac <- config$load_params$goal_per_facility  # 12
    num_facs <- config$load_params$num_facilities  # 6
    
    # Check if metric_data has facilities_at_goal (district view)
    if (!is.null(metric_data) && "facilities_at_goal" %in% names(metric_data)) {
      fac_at_goal <- sum(metric_data$facilities_at_goal, na.rm = TRUE)
      pct <- round(100 * fac_at_goal / num_facs, 0)
      return(list(pct = pct, display_value = paste0(fac_at_goal, "/", num_facs)))
    }
    
    # Facility view: active / goal_per_facility
    pct <- round(100 * active / goal_per_fac, 0)
    return(list(pct = pct, display_value = paste0(active, "/", goal_per_fac)))
  }
  
  if (metric_id %in% c("cattail_treatments", "air_sites")) {
    treated <- active - expiring
    workload <- treated + expiring
    pct <- if (workload > 0) round(100 * treated / workload, 1) else 0
  } else if (isTRUE(config$display_raw_value)) {
    raw_col <- if (!is.null(config$raw_value_column)) config$raw_value_column else "max_vector_index"
    if (!is.null(metric_data) && raw_col %in% names(metric_data)) {
      pct <- max(metric_data[[raw_col]], na.rm = TRUE)
      if (is.infinite(pct)) pct <- 0
    } else {
      pct <- if (total > 0) round(active / total * 100, 1) else 0
    }
  } else if (isTRUE(config$pct_exact)) {
    # Goal metrics (prehatch_coverage): show the true value, truncated to 1 decimal.
    # ceiling() would show 50.1% as "51%" and turn the tile green before the goal is met.
    pct <- if (total > 0) floor(1000 * active / total + 1e-9) / 10 else 0
  } else if (isTRUE(config$display_as_average)) {
    pct <- if (total > 0) round(100 * active / total, 1) else 0
  } else {
    pct <- if (total > 0) ceiling(100 * active / total) else 0
  }
  
  # Format the display value
  display_value <- if (isTRUE(config$display_raw_value)) {
    suffix <- if (!is.null(config$raw_value_suffix)) config$raw_value_suffix else ""
    paste0(round(pct, 2), suffix)
  } else {
    paste0(pct, "%")
  }
  
  list(pct = pct, display_value = display_value)
}

#' Extract weekly values from historical data for a set of metrics
#' Used in facilities and district views
#' @param metrics Vector of metric IDs
#' @param historical_data Historical data list
#' @param week_num Week number
#' @param registry Metric registry
#' @return Named list of weekly values by metric_id
extract_weekly_values <- function(metrics, historical_data, week_num, registry) {
  vals <- list()
  if (is.null(historical_data)) return(vals)
  for (metric_id in metrics) {
    hist <- historical_data[[metric_id]]
    if (!is.null(hist) && !is.null(hist$current) && nrow(hist$current) > 0) {
      week_row <- hist$current[hist$current$week_num == week_num, ]
      if (nrow(week_row) > 0) {
        config_m <- registry[[metric_id]]
        vals[[metric_id]] <- if (isTRUE(config_m$aggregate_as_average)) {
          mean(week_row$value, na.rm = TRUE)
        } else {
          sum(week_row$value, na.rm = TRUE)
        }
      }
    }
  }
  vals
}

#' Extract weekly values grouped by an identifier (e.g., facility or fos)
#' @param metrics Vector of metric IDs
#' @param historical_data Historical data list
#' @param week_num Week number
#' @param registry Metric registry
#' @param group_col Column name to group by (default: "facility")
#' @return Named list of metric_id -> named list(group -> value)
extract_weekly_values_by_group <- function(metrics, historical_data, week_num, registry, group_col = "facility") {
  vals <- list()
  if (is.null(historical_data)) return(vals)

  for (metric_id in metrics) {
    hist <- historical_data[[metric_id]]
    if (is.null(hist) || is.null(hist$current) || nrow(hist$current) == 0) next

    week_row <- hist$current[hist$current$week_num == week_num, ]
    if (nrow(week_row) == 0 || !group_col %in% names(week_row)) next

    config_m <- registry[[metric_id]]
    group_vals <- list()

    for (grp in unique(week_row[[group_col]])) {
      grp_row <- week_row[week_row[[group_col]] == grp, ]
      if (nrow(grp_row) == 0) next

      group_vals[[as.character(grp)]] <- if (isTRUE(config_m$aggregate_as_average)) {
        mean(grp_row$value, na.rm = TRUE)
      } else {
        sum(grp_row$value, na.rm = TRUE)
      }
    }

    if (length(group_vals) > 0) {
      vals[[metric_id]] <- group_vals
    }
  }

  vals
}

# =============================================================================
# SUMMARY STATS GENERATOR
# =============================================================================

#' Generate summary stats UI from data with clickable value boxes
#' @param data Named list of data frames keyed by metric_id
#' @param metrics_filter Optional filter for which metrics to display
#' @param overview_type Type of overview (district, facilities, fos)
#' @param analysis_date Date for analysis (for dynamic color logic)
#' @param historical_data Optional: pre-loaded historical data to extract weekly values (avoids duplicate DB loads)
#' @return fluidRow with clickable stat boxes that toggle chart visibility
#' @export
generate_summary_stats <- function(data, metrics_filter = NULL, overview_type = "district", analysis_date = Sys.Date(), historical_data = NULL, zone_filter = c("1", "2"), fos_filter = NULL, separate_zones = FALSE, theme = getOption("mmcd.color.theme", "MMCD")) {
  
  # Use filtered metrics if provided, otherwise get all active metrics
  metrics <- if (!is.null(metrics_filter)) metrics_filter else get_active_metrics()
  registry <- get_metric_registry()
  
  # For facilities view, generate one value box per facility instead of per metric
  if (overview_type == "facilities" && length(metrics) > 0) {
    # Get unique facilities from the data
    all_facilities <- unique(unlist(lapply(metrics, function(metric_id) {
      metric_data <- data[[metric_id]]
      if (!is.null(metric_data) && "facility" %in% names(metric_data)) {
        unique(metric_data$facility)
      } else {
        NULL
      }
    })))
    
    if (length(all_facilities) == 0) return(fluidRow())
    
    n_facilities <- length(all_facilities)
    # Max 3 facilities per row for more spacious boxes
    max_fac_per_row <- 3
    col_width <- max(4, floor(12 / min(n_facilities, max_fac_per_row)))
    
    week_num <- lubridate::week(analysis_date)
    
    # Pre-compute per-facility current week values for active-calculation metrics.
    # This ensures the historical comparison uses the SAME unit (treated_acres from
    # treatments table) for both current and historical, instead of site acres.
    fac_weekly_values <- list()
    for (metric_id in metrics) {
      m_config <- registry[[metric_id]]
      if (isTRUE(m_config$use_active_calculation)) {
        fac_weekly_values[[metric_id]] <- tryCatch(
          get_current_week_values_by_facility(metric_id, analysis_date, zone_filter),
          error = function(e) NULL
        )
      }
    }
    
    stat_boxes <- lapply(all_facilities, function(fac) {
      # For this facility, aggregate across all metrics
      total_all <- 0
      active_all <- 0
      expiring_all <- 0
      fac_zone <- NULL
      
      for (metric_id in metrics) {
        metric_data <- data[[metric_id]]
        if (!is.null(metric_data) && "facility" %in% names(metric_data)) {
          fac_data <- metric_data[metric_data$facility == fac, ]
          if (nrow(fac_data) > 0) {
            total_all <- total_all + sum(fac_data$total, na.rm = TRUE)
            active_all <- active_all + sum(fac_data$active, na.rm = TRUE)
            expiring_all <- expiring_all + sum(fac_data$expiring, na.rm = TRUE)
            # Determine this facility's zone (first non-NA value)
            if (is.null(fac_zone) && "zone" %in% names(fac_data)) {
              z <- unique(fac_data$zone[!is.na(fac_data$zone)])
              if (length(z) > 0) fac_zone <- as.character(z[1])
            }
          }
        }
      }
      
      config <- registry[[metrics[1]]]
      pct_info <- calculate_display_pct(metrics[1], config, total_all, active_all, expiring_all)
      pct <- pct_info$pct
      display_value <- pct_info$display_value
      
      # When zones are separate, show dual P1/P2 values for this facility
      # (Skip for zone-independent metrics like SUCO)
      if (isTRUE(separate_zones) && !isTRUE(config$ignore_zone_filter)) {
        p1_total <- 0; p1_active <- 0; p1_expiring <- 0
        p2_total <- 0; p2_active <- 0; p2_expiring <- 0
        has_zones <- FALSE
        for (metric_id in metrics) {
          metric_data <- data[[metric_id]]
          if (!is.null(metric_data) && "facility" %in% names(metric_data) && "zone" %in% names(metric_data)) {
            fac_data <- metric_data[metric_data$facility == fac, ]
            p1_rows <- fac_data[as.character(fac_data$zone) == "1", ]
            p2_rows <- fac_data[as.character(fac_data$zone) == "2", ]
            if (nrow(p1_rows) > 0 || nrow(p2_rows) > 0) has_zones <- TRUE
            p1_total <- p1_total + sum(p1_rows$total, na.rm = TRUE)
            p1_active <- p1_active + sum(p1_rows$active, na.rm = TRUE)
            p1_expiring <- p1_expiring + sum(p1_rows$expiring, na.rm = TRUE)
            p2_total <- p2_total + sum(p2_rows$total, na.rm = TRUE)
            p2_active <- p2_active + sum(p2_rows$active, na.rm = TRUE)
            p2_expiring <- p2_expiring + sum(p2_rows$expiring, na.rm = TRUE)
          }
        }
        if (has_zones) {
          p1_info <- calculate_display_pct(metrics[1], config, p1_total, p1_active, p1_expiring)
          p2_info <- calculate_display_pct(metrics[1], config, p2_total, p2_active, p2_expiring)
          display_value <- tagList(
            tags$span(style = "font-size: 1em;",
              paste0("P1: ", p1_info$display_value)),
            tags$span(style = "font-size: 0.7em; opacity: 0.85; margin-left: 12px;",
              paste0("P2: ", p2_info$display_value))
          )
        }
      }
      
      # Use FACILITY-SPECIFIC historical data for dynamic coloring
      # Each facility is compared against ITS OWN historical average
      # For use_active_calculation metrics, use treatment-based weekly value
      # (same units as historical avg) instead of site-based active_all.
      box_color <- get_metric_bg_color(config, theme)
      box_info <- list(current_week = NULL, historical_avg = NULL, pct_diff = NULL)
      
      # Use facility's zone for comparison; fall back to parent zone_filter
      fac_zone_filter <- if (!is.null(fac_zone)) fac_zone else zone_filter
      for (metric_id in metrics) {
        fac_config <- registry[[metric_id]]
        fac_cm <- if (!is.null(fac_config$color_mode)) fac_config$color_mode else ""
        color_value <- if (fac_cm %in% c("fixed_pct", "pct_of_average")) pct else active_all
        # Use treatment-based weekly value for active-calculation metrics;
        # fall back to active_all for simple count/coverage metrics
        fac_weekly_val <- NULL
        if (!is.null(fac_weekly_values[[metric_id]])) {
          fac_weekly_val <- fac_weekly_values[[metric_id]][[fac]]
        }
        weekly_val <- if (!is.null(fac_weekly_val)) fac_weekly_val else active_all
        info <- tryCatch(
          get_dynamic_value_box_info(metric_id, color_value, analysis_date, 
                                     fac_config, 
                                     zone_filter = fac_zone_filter, 
                                     weekly_value = weekly_val,
                                     facility_filter = fac,
                                     theme = theme),
          error = function(e) {
            cat("[COLOR] Error for", fac, metric_id, ":", e$message, "\n")
            NULL
          }
        )
        if (!is.null(info) && info$status != "default") {
          box_color <- info$color
          box_info <- info
          break
        }
      }
      
      # Create stat box with facility short name
      column(col_width,
        div(
          class = "stat-box-clickable",
          `data-facility` = fac,
          `data-current-week` = if (!is.null(box_info$current_week)) box_info$current_week else "",
          `data-historical-avg` = if (!is.null(box_info$historical_avg)) box_info$historical_avg else "",
          `data-pct-diff` = if (!is.null(box_info$pct_diff)) box_info$pct_diff else "",
          `data-week-num` = week_num,
          create_stat_box(
            value = display_value,
            title = get_facility_display_names(fac),  # Show full facility name
            bg_color = box_color,
            theme = theme,
            icon = NULL,  # No icon for facility view
            icon_type = "fontawesome",
            content_attrs = stat_box_toggle_attrs()  # keyboard-operable toggle
          )
        )
      )
    })
    
    # Split facility boxes into rows
    fac_rows <- split(stat_boxes, ceiling(seq_along(stat_boxes) / max_fac_per_row))
    row_elements <- lapply(fac_rows, function(row_boxes) fluidRow(row_boxes))
    div(class = "facility-stat-boxes", row_elements)
    
  } else if (overview_type == "fos" && length(metrics) > 0 && !is.null(fos_filter) && fos_filter != "all") {
    # FOS Detail Dashboard: purpose-built view for a single FOS supervisor.
    # Replaces generic metric boxes with 5 FOS-specific sections.

    # Resolve fos_filter (shortname or emp_num) to emp_num + display name
    fos_emp_num    <- fos_filter
    fos_display    <- fos_filter
    tryCatch({
      foremen <- get_foremen_lookup()
      shortname_match <- foremen[foremen$shortname == fos_filter, ]
      if (nrow(shortname_match) > 0) {
        fos_emp_num <- as.character(shortname_match$emp_num[1])
        fos_display <- shortname_match$shortname[1]
      } else {
        # fos_filter is already an emp_num — resolve display name
        emp_match <- foremen[as.character(foremen$emp_num) == fos_filter, ]
        if (nrow(emp_match) > 0) fos_display <- emp_match$shortname[1]
      }
    }, error = function(e) {
      cat("[FOS] Warning: Could not resolve fos_filter:", e$message, "\n")
    })
    # Derive facility from foremen lookup (not available as a function parameter)
    fos_facility <- tryCatch({
      fos_row <- foremen[as.character(foremen$emp_num) == fos_emp_num, ]
      if (nrow(fos_row) > 0) fos_row$facility[1] else NULL
    }, error = function(e) NULL)
    cat("[FOS] Detail dashboard for", fos_display,
        "(emp:", fos_emp_num, "facility:", fos_facility, ")\n")

    render_fos_detail_dashboard(
      fos_emp_num      = fos_emp_num,
      fos_display_name = fos_display,
      facility         = fos_facility,
      analysis_date    = analysis_date,
      zone_filter      = zone_filter,
      theme            = theme
    )

  } else if (overview_type == "fos" && length(metrics) > 0) {
    # FOS view: one value box per FOS person
    # Get unique FOS from the data
    all_fos <- unique(unlist(lapply(metrics, function(metric_id) {
      metric_data <- data[[metric_id]]
      if (!is.null(metric_data) && "fos" %in% names(metric_data)) {
        unique(metric_data$fos)
      } else if (!is.null(metric_data) && "display_name" %in% names(metric_data)) {
        unique(as.character(metric_data$display_name))
      } else {
        NULL
      }
    })))
    
    if (length(all_fos) == 0) {
      return(div(
        class = "alert alert-warning",
        icon("exclamation-triangle"), " ",
        "No FOS data available for this view."
      ))
    }
    
    n_fos <- length(all_fos)
    max_per_row <- 4
    col_width <- max(3, floor(12 / min(n_fos, max_per_row)))
    
    stat_boxes <- lapply(all_fos, function(fos_id) {
      total_all <- 0
      active_all <- 0
      expiring_all <- 0
      
      for (metric_id in metrics) {
        metric_data <- data[[metric_id]]
        if (!is.null(metric_data) && nrow(metric_data) > 0) {
          # Match by fos column or display_name
          if ("fos" %in% names(metric_data)) {
            fos_data <- metric_data[metric_data$fos == fos_id, ]
          } else if ("display_name" %in% names(metric_data)) {
            fos_data <- metric_data[as.character(metric_data$display_name) == fos_id, ]
          } else {
            fos_data <- data.frame()
          }
          if (nrow(fos_data) > 0) {
            total_all <- total_all + sum(fos_data$total, na.rm = TRUE)
            active_all <- active_all + sum(fos_data$active, na.rm = TRUE)
            expiring_all <- expiring_all + sum(fos_data$expiring, na.rm = TRUE)
          }
        }
      }
      
      config <- registry[[metrics[1]]]
      pct_info <- calculate_display_pct(metrics[1], config, total_all, active_all, expiring_all)
      pct <- pct_info$pct
      
      # Get the display name (FOS shortname)
      fos_display <- fos_id
      # Try to get display_name from data
      for (metric_id in metrics) {
        metric_data <- data[[metric_id]]
        if (!is.null(metric_data) && "fos" %in% names(metric_data) && "display_name" %in% names(metric_data)) {
          match_row <- metric_data[metric_data$fos == fos_id, ]
          if (nrow(match_row) > 0) {
            fos_display <- as.character(match_row$display_name[1])
            break
          }
        }
      }
      
      # Dynamic color: compare THIS FOS against its own historical average
      box_color <- get_metric_bg_color(config, theme)
      box_info <- list(current_week = NULL, historical_avg = NULL, pct_diff = NULL)
      for (metric_id in metrics) {
        fos_config <- registry[[metric_id]]

        # Get per-metric FOS active count so current_week and historical_avg are both FOS-scoped
        fos_m_data <- data[[metric_id]]
        fos_m_active <- 0L
        if (!is.null(fos_m_data) && nrow(fos_m_data) > 0) {
          fos_m_rows <- if ("fos" %in% names(fos_m_data)) {
            fos_m_data[fos_m_data$fos == fos_id, ]
          } else {
            fos_m_data[as.character(fos_m_data$display_name) == fos_id, ]
          }
          if (nrow(fos_m_rows) > 0) fos_m_active <- sum(fos_m_rows$active, na.rm = TRUE)
        }

        cm <- if (!is.null(fos_config$color_mode)) fos_config$color_mode else ""
        color_value <- if (cm %in% c("fixed_pct", "pct_of_average")) pct else fos_m_active
        info <- tryCatch(
          get_dynamic_value_box_info(metric_id, color_value, analysis_date,
                                     fos_config, zone_filter = zone_filter,
                                     weekly_value = fos_m_active,
                                     fos_filter = as.character(fos_id),
                                     theme = theme),
          error = function(e) NULL
        )
        if (!is.null(info) && info$status != "default") {
          box_color <- info$color
          box_info <- info
          break
        }
      }
      
      column(col_width,
        div(
          class = "stat-box-clickable",
          `data-fos` = fos_id,
          `data-current-week` = if (!is.null(box_info$current_week)) box_info$current_week else "",
          `data-historical-avg` = if (!is.null(box_info$historical_avg)) box_info$historical_avg else "",
          `data-pct-diff` = if (!is.null(box_info$pct_diff)) box_info$pct_diff else "",
          create_stat_box(
            value = paste0(pct, "%"),
            title = fos_display,
            bg_color = box_color,
            theme = theme,
            icon = icon("user-tie"),
            icon_type = "fontawesome",
            content_attrs = stat_box_toggle_attrs()  # keyboard-operable toggle
          )
        )
      )
    })
    
    fos_rows <- split(stat_boxes, ceiling(seq_along(stat_boxes) / max_per_row))
    row_elements <- lapply(fos_rows, function(row_boxes) fluidRow(row_boxes))
    div(class = "fos-stat-boxes", row_elements)
    
  } else {
    # District view: metrics grouped by category
    categories <- get_metric_categories()
    metrics_by_cat <- get_metrics_grouped_by_category()
    
    # Pre-extract weekly values from historical data to avoid duplicate DB loads
    week_num <- lubridate::week(analysis_date)
    weekly_values <- extract_weekly_values(metrics, historical_data, week_num, registry)
    
    # Build category sections
    category_sections <- lapply(categories, function(cat) {
      cat_metrics <- intersect(metrics_by_cat[[cat]], metrics)
      if (length(cat_metrics) == 0) return(NULL)
      
      # Calculate column width
      n_metrics <- length(cat_metrics)
      max_per_row <- 3
      col_width <- max(4, floor(12 / min(n_metrics, max_per_row)))
      
      stat_boxes <- lapply(cat_metrics, function(metric_id) {
        config <- registry[[metric_id]]
        if (is.null(config)) return(NULL)
        
        metric_data <- data[[metric_id]]
        
        # Calculate stats
        if (!is.null(metric_data) && nrow(metric_data) > 0) {
          total <- sum(metric_data$total, na.rm = TRUE)
          active <- sum(metric_data$active, na.rm = TRUE)
          expiring <- sum(metric_data$expiring, na.rm = TRUE)
          
          pct_info <- calculate_display_pct(metric_id, config, total, active, expiring, metric_data)
          pct <- pct_info$pct
          display_value <- pct_info$display_value
          
          # When zones are separate, show dual P1/P2 values
          # When zones are separate, show dual P1/P2 values (skip for zone-independent metrics like SUCO)
          if (isTRUE(separate_zones) && !isTRUE(config$ignore_zone_filter) &&
              "zone" %in% names(metric_data) &&
              all(c("1", "2") %in% as.character(metric_data$zone))) {
            p1_data <- metric_data[as.character(metric_data$zone) == "1", ]
            p2_data <- metric_data[as.character(metric_data$zone) == "2", ]
            
            p1_total <- sum(p1_data$total, na.rm = TRUE)
            p1_active <- sum(p1_data$active, na.rm = TRUE)
            p1_expiring <- sum(p1_data$expiring, na.rm = TRUE)
            p2_total <- sum(p2_data$total, na.rm = TRUE)
            p2_active <- sum(p2_data$active, na.rm = TRUE)
            p2_expiring <- sum(p2_data$expiring, na.rm = TRUE)
            
            p1_info <- calculate_display_pct(metric_id, config, p1_total, p1_active, p1_expiring, p1_data)
            p2_info <- calculate_display_pct(metric_id, config, p2_total, p2_active, p2_expiring, p2_data)
            
            # Build dual display: P1 and P2 side by side
            display_value <- tagList(
              tags$span(style = "font-size: 1em;",
                paste0("P1: ", p1_info$display_value)),
              tags$span(style = "font-size: 0.7em; opacity: 0.85; margin-left: 12px;",
                paste0("P2: ", p2_info$display_value))
            )
          }
        } else {
          pct <- 0
          active <- 0
          display_value <- "0%"
        }
        
        # Get dynamic color and comparison info
        weekly_val <- weekly_values[[metric_id]]
        cm <- if (!is.null(config$color_mode)) config$color_mode else ""
        # SUCO: use facilities_at_goal count for district coloring
        color_value <- if (metric_id == "suco" && !is.null(metric_data) && "facilities_at_goal" %in% names(metric_data)) {
          sum(metric_data$facilities_at_goal, na.rm = TRUE)
        } else if (cm %in% c("fixed_pct", "pct_of_average")) {
          pct
        } else {
          active
        }
        box_info <- tryCatch(
          get_dynamic_value_box_info(metric_id, color_value, analysis_date, config, zone_filter = zone_filter, weekly_value = weekly_val, theme = theme),
          error = function(e) {
            cat("WARNING: get_dynamic_value_box_info failed for", metric_id, ":", e$message, "\n")
            list(color = get_metric_bg_color(config, theme), current_week = NULL, historical_avg = NULL, pct_diff = NULL, status = "default")
          }
        )
        week_num <- tryCatch(lubridate::week(analysis_date), error = function(e) NA)
        
        # Create clickable stat box with comparison data attributes
        redirect_url <- if (!is.null(config$click_redirect)) config$click_redirect else ""
        result_box <- tryCatch(
          column(col_width,
            div(
              class = "stat-box-clickable",
              `data-metric-id` = metric_id,
              `data-redirect` = redirect_url,
              `data-current-week` = if (!is.null(box_info$current_week)) box_info$current_week else "",
              `data-historical-avg` = if (!is.null(box_info$historical_avg)) box_info$historical_avg else "",
              `data-pct-diff` = if (!is.null(box_info$pct_diff)) box_info$pct_diff else "",
              `data-week-num` = week_num,
              create_stat_box(
                value = display_value,
                title = config$display_name,
                bg_color = box_info$color,
                theme = theme,
                icon = if (!is.null(config$image_path)) config$image_path else config$icon,
                icon_type = if (!is.null(config$image_path)) "image" else "fontawesome",
                metric_id = metric_id,
                # A box with a redirect navigates (a link); otherwise it toggles
                # its chart. Either way the info button stays a separate control.
                content_attrs = if (nzchar(redirect_url)) stat_box_link_attrs() else stat_box_toggle_attrs()
              )
            )
          ),
          error = function(e) {
            cat("[DEBUG] ERROR creating stat box for", metric_id, ":", e$message, "\n")
            return(NULL)
          }
        )
        
        return(result_box)
      })
      
      stat_boxes <- Filter(Negate(is.null), stat_boxes)
      if (length(stat_boxes) == 0) return(NULL)
      
      # Split stat boxes into chunks for multiple rows
      box_rows <- split(stat_boxes, ceiling(seq_along(stat_boxes) / max_per_row))
      row_elements <- lapply(box_rows, function(row_boxes) fluidRow(row_boxes))
      
      # Build charts for this category's metrics
      cat_charts <- lapply(cat_metrics, function(metric_id) {
        config <- registry[[metric_id]]
        div(
          id = paste0("chart_wrapper_", metric_id),
          class = "chart-panel-wrapper category-chart",
          tryCatch(
            # Compact chart height for category grid - no scrolling
            create_chart_panel(metric_id, config, chart_height = "150px", is_historical = FALSE),
            error = function(e) {
              cat("[DEBUG] ERROR creating chart for", metric_id, ":", e$message, "\n")
              div(class = "alert alert-warning", "Error loading chart")
            }
          ),
          tags$button(
            class = "drill-down-btn",
            `data-metric-id` = metric_id,
            icon("arrow-right"), " Drill Down"
          )
        )
      })
      
      # Wrap charts in a row for grid layout (3 per row)
      charts_row <- if (length(cat_charts) > 0) {
        div(class = "charts-grid-row", do.call(tagList, cat_charts))
      } else {
        NULL
      }
      
      section_result <- tryCatch(
        div(class = "category-section",
          style = "margin-bottom: 25px;",
          div(class = "category-header",
            style = "font-size: 14px; font-weight: bold; color: #666; margin-bottom: 8px; padding-left: 5px; border-left: 3px solid #2c5aa0;",
            cat
          ),
          do.call(tagList, row_elements),
          charts_row
        ),
        error = function(e) NULL
      )
      return(section_result)
    })
    
    # Filter out NULL sections and wrap in a container
    category_sections <- Filter(Negate(is.null), category_sections)
    
    if (length(category_sections) == 0) {
      return(div(
        class = "alert alert-warning",
        "No metrics data available to display."
      ))
    }
    
    final_result <- tryCatch(
      div(class = "metrics-by-category", 
        do.call(tagList, category_sections)
      ),
      error = function(e) {
        cat("[DEBUG] ERROR creating final metrics container:", e$message, "\n")
        return(div(
          class = "alert alert-danger",
          "Error assembling metrics display: ", e$message
        ))
      }
    )
    
    cat("[DEBUG] Final result created successfully\n")
    return(final_result)
  }
}

