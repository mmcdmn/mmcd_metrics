# Overview Cache & Dynamic Color Logic
# =============================================================================
# Short-term caches for current week values and facility-level data,
# historical weekly averages, and dynamic value box coloring logic.
# Extracted from dynamic_server.R for readability.
# =============================================================================

# Dynamic Server Logic for Overview Apps
# =============================================================================
# Generates all server logic dynamically from the metric registry.
# NO hardcoding of specific metrics - everything driven by get_metric_registry()
# =============================================================================

# =============================================================================
# SHORT-TERM CACHE FOR CURRENT WEEK VALUES
# Reduces DB load under concurrent multi-user access
# Cache expires after 120 seconds - data rarely changes within two minutes
# =============================================================================

# In-memory cache (per R process)
.current_week_cache <- new.env(parent = emptyenv())

#' Get cached current week value, or compute and cache it
#' @param metric_id Metric ID
#' @param analysis_date Date for analysis  
#' @param zone_filter Zones to include
#' @param ttl_seconds Cache time-to-live in seconds (default 120)
#' @return Current week's value or NULL
get_cached_current_week_value <- function(metric_id, analysis_date, zone_filter = c("1", "2"), ttl_seconds = 120) {
  cache_key <- paste(metric_id, as.character(analysis_date), paste(zone_filter, collapse = "_"), sep = "|")
  
  # Check if cached and not expired
  if (exists(cache_key, envir = .current_week_cache)) {
    cached <- get(cache_key, envir = .current_week_cache)
    if (difftime(Sys.time(), cached$timestamp, units = "secs") < ttl_seconds) {
      return(cached$value)
    }
  }
  
  # Not cached or expired - compute fresh value
  value <- get_current_week_value(metric_id, analysis_date, zone_filter)
  
  # Store in cache
  assign(cache_key, list(value = value, timestamp = Sys.time()), envir = .current_week_cache)
  
  value
}

# In-memory cache for per-facility current week values
.fac_week_cache <- new.env(parent = emptyenv())

#' Compute current week's treatment-based value PER FACILITY
#' Uses the same active-on-Friday logic as historical averages so the
#' comparison is apples-to-apples (treated_acres from treatments, not site acres).
#' @param metric_id Metric ID
#' @param analysis_date Current analysis date
#' @param zone_filter Zones to include
#' @return Named list: list(Wm = 1167, Wp = 1484, ...) or NULL on error
get_current_week_values_by_facility <- function(metric_id, analysis_date, zone_filter = c("1", "2")) {
  cache_key <- paste0(metric_id, "|fac|", as.character(analysis_date), "|", paste(zone_filter, collapse = "_"))
  if (exists(cache_key, envir = .fac_week_cache)) {
    cached <- get(cache_key, envir = .fac_week_cache)
    if (difftime(Sys.time(), cached$ts, units = "secs") < 120) return(cached$data)
  }
  
  tryCatch({
    registry <- get_metric_registry()
    config <- registry[[metric_id]]
    if (is.null(config)) return(NULL)
    
    current_year <- lubridate::year(analysis_date)
    week_num <- lubridate::week(analysis_date)
    
    # Load current year treatments (uses same cache as historical)
    raw_data <- load_app_historical_data(metric_id, current_year, current_year, zone_filter)
    if (is.null(raw_data$treatments) || nrow(raw_data$treatments) == 0) return(NULL)
    
    treatments <- raw_data$treatments
    treatments$inspdate <- as.Date(treatments$inspdate)
    treatments <- assign_value_column(treatments, config)
    
    if (!"effect_days" %in% names(treatments)) {
      treatments$effect_days <- if (metric_id == "catch_basin") 28 else 14
    }
    treatments$treatment_end <- treatments$inspdate + treatments$effect_days
    
    # Find Friday of the target week
    year_start <- as.Date(paste0(current_year, "-01-01"))
    week_starts <- seq.Date(year_start, analysis_date + 7, by = "week")
    friday <- NULL
    for (ws in week_starts) {
      ws <- as.Date(ws, origin = "1970-01-01")
      wf <- ws + 4
      if (lubridate::week(wf) == week_num && lubridate::year(wf) == current_year) {
        friday <- wf
        break
      }
    }
    if (is.null(friday)) friday <- analysis_date
    
    # Get treatments active on Friday
    active <- treatments[treatments$inspdate <= friday & treatments$treatment_end >= friday, ]
    if (nrow(active) == 0) return(NULL)
    
    # Dedup by sitecode (keep longest-lasting treatment per site)
    if ("sitecode" %in% names(active)) {
      active <- active[order(-as.numeric(active$treatment_end)), ]
      active <- active[!duplicated(active$sitecode), ]
    } else if ("catchbasin_id" %in% names(active)) {
      active <- active[order(-as.numeric(active$treatment_end)), ]
      active <- active[!duplicated(active$catchbasin_id), ]
    }
    
    # Aggregate by facility
    if (!"facility" %in% names(active)) return(NULL)
    result <- tapply(active$value, active$facility, sum, na.rm = TRUE)
    result_list <- as.list(result)
    
    assign(cache_key, list(data = result_list, ts = Sys.time()), envir = .fac_week_cache)
    result_list
  }, error = function(e) {
    cat("[WARN] get_current_week_values_by_facility failed for", metric_id, ":", e$message, "\n")
    NULL
  })
}

# =============================================================================
# DYNAMIC COLOR LOGIC
# =============================================================================

# Cache for historical averages (loaded once per session for performance)
.hist_cache <- new.env(parent = emptyenv())

#' Load historical cache data once per session
#' Loads from Redis (single source of truth)
load_hist_cache <- function() {
  if (is.null(.hist_cache$data)) {
    # Redis is the single source of truth
    if (exists("load_historical_cache_redis", mode = "function") && exists("redis_is_active", mode = "function") && redis_is_active()) {
      tryCatch({
        redis_cache <- load_historical_cache_redis()
        if (!is.null(redis_cache) && length(redis_cache$averages) > 0) {
          .hist_cache$data <- redis_cache
          cat("[CACHE] Historical cache loaded from Redis (", length(redis_cache$averages), " metrics)\n")
          return(.hist_cache$data)
        } else {
          cat("[CACHE] WARNING: Redis historical cache is empty\n")
        }
      }, error = function(e) {
        cat("[CACHE] Redis load failed:", e$message, "\n")
      })
    } else {
      cat("[CACHE] WARNING: Redis not available for historical cache\n")
    }
  }
  .hist_cache$data
}

# In-memory cache for raw historical treatment data (per metric, per session)
# Avoids repeated 10-year DB loads when computing FOS/facility averages
# for multiple FOS people on the same metric in a single render pass.
.raw_hist_cache <- new.env(parent = emptyenv())

#' Get cached raw historical treatments for a metric (10yr)
#' @param metric_id Metric ID
#' @param zone_filter Zone filter
#' @return List from load_app_historical_data or NULL
get_cached_raw_historical <- function(metric_id, zone_filter = c("1", "2")) {
  cache_key <- paste0(metric_id, "_", paste(zone_filter, collapse = "_"))
  if (exists(cache_key, envir = .raw_hist_cache)) {
    cached <- get(cache_key, envir = .raw_hist_cache)
    # 5-minute TTL
    if (difftime(Sys.time(), cached$ts, units = "secs") < 300) {
      return(cached$data)
    }
  }
  
  current_year <- lubridate::year(Sys.Date())
  start_year <- current_year - 9
  raw_data <- load_app_historical_data(metric_id, start_year, current_year - 1, zone_filter)
  
  assign(cache_key, list(data = raw_data, ts = Sys.time()), envir = .raw_hist_cache)
  raw_data
}

#' Get historical average for a metric and week (cached for performance)
#' @param metric_id Metric ID
#' @param week_num Week number (from lubridate::week(), matching cache data)
#' @return Historical average value or NULL if not available
get_historical_week_avg <- function(metric_id, week_num, zone_filter = c("1", "2")) {
  cache <- load_hist_cache()
  if (is.null(cache)) return(NULL)
  
  cache_key <- paste0(metric_id, "_10yr")
  if (!cache_key %in% names(cache$averages)) return(NULL)
  
  hist_data <- cache$averages[[cache_key]]
  week_data <- hist_data[hist_data$week_num == week_num, ]
  if (nrow(week_data) == 0) return(NULL)
  
  # Filter by zone when cache has zone-level data
  if ("zone" %in% names(week_data) && length(zone_filter) > 0) {
    week_data <- week_data[week_data$zone %in% zone_filter, ]
    if (nrow(week_data) == 0) return(NULL)
  }
  
  # For average-based metrics (e.g., mosquito monitoring avg/trap), average across zones.
  # For count/acres-based metrics, sum across zones.
  registry <- get_metric_registry()
  config <- registry[[metric_id]]
  if (isTRUE(config$aggregate_as_average)) {
    mean(week_data$value, na.rm = TRUE)
  } else {
    sum(week_data$value, na.rm = TRUE)
  }
}

#' Get historical average for a specific entity (facility or FOS) for a metric and week
#' Unified function replacing get_historical_week_avg_by_facility and get_historical_week_avg_by_fos.
#' Computes on-the-fly by loading 10-year historical data filtered by entity.
#' For active treatment metrics (use_active_calculation=TRUE), computes
#' active-on-Friday values with effect_days and dedup.
#' Cached in Redis with 7-day TTL for fast repeat access.
#' @param metric_id Metric ID
#' @param week_num Week number
#' @param entity_col Column name to filter on (e.g., "facility", "fosarea", "foreman")
#' @param entity_value Value to filter for in that column
#' @param zone_filter Zone filter
#' @param cache_prefix Redis cache key prefix (e.g., "hist_fac" or "hist_fos")
#' @return Historical average value or NULL if not available
get_historical_week_avg_by_entity <- function(metric_id, week_num, entity_col, entity_value,
                                               zone_filter = c("1", "2"), cache_prefix = "hist_entity") {
  # Check Redis cache first (7-day TTL).
  # zone_filter MUST be part of the key: it is passed to
  # get_cached_raw_historical() below and changes the result, so omitting it
  # served a P1-only average for a P1+P2 request (and vice versa) for up to a
  # week. get_cached_raw_historical() keys on it for the same reason.
  cache_key <- paste0(cache_prefix, ":", metric_id, ":", entity_value,
                      ":z", paste(zone_filter, collapse = "_"), ":w", week_num)
  if (exists("redis_is_active", mode = "function") && redis_is_active()) {
    cached <- tryCatch(redis_get(cache_key), error = function(e) NULL)
    if (!is.null(cached)) return(cached)
  }
  
  tryCatch({
    registry <- get_metric_registry()
    config <- registry[[metric_id]]
    if (is.null(config)) return(NULL)
    
    current_year <- lubridate::year(Sys.Date())
    start_year <- current_year - 9
    
    # Load from in-memory cache (avoids repeated 10yr DB loads per render pass)
    raw_data <- get_cached_raw_historical(metric_id, zone_filter)
    if (is.null(raw_data$treatments) || nrow(raw_data$treatments) == 0) return(NULL)
    
    treatments <- raw_data$treatments
    
    # Filter to specific entity
    if (!entity_col %in% names(treatments)) {
      cat("[DEBUG] No", entity_col, "column in", metric_id, "treatments for historical avg\n")
      return(NULL)
    }
    treatments <- treatments[as.character(treatments[[entity_col]]) == as.character(entity_value), ]
    if (nrow(treatments) == 0) return(NULL)
    
    # Add week number
    treatments$week_num <- lubridate::week(treatments$inspdate)
    
    # For active treatment metrics, compute what's active on each week's Friday
    use_active <- isTRUE(config$use_active_calculation)
    
    if (use_active) {
      # Active treatment calculation
      if (!"effect_days" %in% names(treatments)) {
        treatments$effect_days <- if (metric_id == "catch_basin") 28 else 14
      }
      treatments$treatment_end <- treatments$inspdate + treatments$effect_days
      treatments <- assign_value_column(treatments, config)
      
      # Compute weekly active values across all years — collect in list, bind once
      yearly_list <- vector("list", current_year - start_year)
      idx <- 0L
      for (yr in start_year:(current_year - 1)) {
        start_date <- as.Date(paste0(yr, "-01-01"))
        end_date <- as.Date(paste0(yr, "-12-31"))
        week_start_dates <- seq.Date(start_date, end_date, by = "week")
        
        for (ws in week_start_dates) {
          ws <- as.Date(ws, origin = "1970-01-01")
          wf <- ws + 4  # Friday
          if (lubridate::year(wf) != yr) next
          wn <- lubridate::week(wf)
          if (wn != week_num) next
          
          active_on_friday <- treatments[treatments$inspdate <= wf & treatments$treatment_end >= wf, ]
          if (nrow(active_on_friday) > 0) {
            # Dedup by site
            if ("sitecode" %in% names(active_on_friday)) {
              active_on_friday <- active_on_friday[order(-as.numeric(active_on_friday$treatment_end)), ]
              active_on_friday <- active_on_friday[!duplicated(active_on_friday$sitecode), ]
            } else if ("catchbasin_id" %in% names(active_on_friday)) {
              active_on_friday <- active_on_friday[order(-as.numeric(active_on_friday$treatment_end)), ]
              active_on_friday <- active_on_friday[!duplicated(active_on_friday$catchbasin_id), ]
            }
            week_value <- sum(active_on_friday$value, na.rm = TRUE)
          } else {
            week_value <- 0
          }
          idx <- idx + 1L
          yearly_list[[idx]] <- data.frame(year = yr, value = week_value)
        }
      }
      
      yearly_values <- if (idx > 0) do.call(rbind, yearly_list[1:idx]) else data.frame()
      if (nrow(yearly_values) == 0) return(NULL)
      result_val <- mean(yearly_values$value, na.rm = TRUE)
      
    } else {
      # Simple count/sum by week (non-active metrics)
      week_treatments <- treatments[treatments$week_num == week_num, ]
      if (nrow(week_treatments) == 0) return(NULL)
      
      # Assign value column
      if (isTRUE(config$has_acres)) {
        acres_col <- if ("treated_acres" %in% names(week_treatments)) "treated_acres"
                     else if ("acres" %in% names(week_treatments)) "acres" else NULL
        week_treatments$value <- if (!is.null(acres_col)) week_treatments[[acres_col]] else 1
      } else if ("value" %in% names(week_treatments)) {
        week_treatments$value <- as.numeric(week_treatments$value)
      } else {
        week_treatments$value <- 1
      }
      
      # Calculate average across years
      yearly_values <- week_treatments %>%
        dplyr::mutate(year = lubridate::year(inspdate)) %>%
        dplyr::group_by(year) %>%
        dplyr::summarise(yearly_value = sum(value, na.rm = TRUE), .groups = "drop")
      
      if (nrow(yearly_values) == 0) return(NULL)
      result_val <- mean(yearly_values$yearly_value, na.rm = TRUE)
    }
    
    # Cache in Redis (7-day TTL) to avoid recomputing
    if (exists("redis_is_active", mode = "function") && redis_is_active()) {
      tryCatch(redis_set(cache_key, result_val, ttl = 604800), error = function(e) NULL)
    }
    
    result_val
    
  }, error = function(e) {
    cat("[DEBUG] Error in get_historical_week_avg_by_entity:", entity_col, "=", entity_value, ":", e$message, "\n")
    NULL
  })
}

#' Get historical average for a SPECIFIC FACILITY (convenience wrapper)
#' @param metric_id Metric ID
#' @param week_num Week number
#' @param facility Facility short name
#' @param zone_filter Zone filter
#' @return Historical average value or NULL
get_historical_week_avg_by_facility <- function(metric_id, week_num, facility, zone_filter = c("1", "2")) {
  get_historical_week_avg_by_entity(metric_id, week_num, "facility", facility, zone_filter, "hist_fac")
}

#' Get historical average for a SPECIFIC FOS area (convenience wrapper)
#' @param metric_id Metric ID
#' @param week_num Week number
#' @param fos_emp_num FOS employee number (fosarea value)
#' @param zone_filter Zone filter
#' @return Historical average value or NULL
get_historical_week_avg_by_fos <- function(metric_id, week_num, fos_emp_num, zone_filter = c("1", "2")) {
  # FOS data may use "fosarea" or "foreman" column name
  fos_col <- NULL
  raw_data <- get_cached_raw_historical(metric_id, zone_filter)
  if (!is.null(raw_data$treatments)) {
    if ("fosarea" %in% names(raw_data$treatments)) fos_col <- "fosarea"
    else if ("foreman" %in% names(raw_data$treatments)) fos_col <- "foreman"
  }
  if (is.null(fos_col)) return(NULL)
  get_historical_week_avg_by_entity(metric_id, week_num, fos_col, fos_emp_num, zone_filter, "hist_fos")
}

#' Get current week's value for a metric from database
#' Uses the SAME logic as load_current_year_for_cache to match chart values
#' @param metric_id Metric ID
#' @param analysis_date Date for analysis
#' @param zone_filter Zones to include
#' @return Current week's value or NULL
get_current_week_value <- function(metric_id, analysis_date, zone_filter = c("1", "2")) {
  tryCatch({
    registry <- get_metric_registry()
    config <- registry[[metric_id]]
    if (is.null(config)) return(NULL)
    
    current_year <- lubridate::year(analysis_date)
    week_num <- lubridate::week(analysis_date)
    
    # Reuse load_current_year_for_cache to avoid duplicating value column logic
    current_data <- load_current_year_for_cache(metric_id, current_year, zone_filter, config)
    
    if (is.null(current_data) || nrow(current_data) == 0) return(NULL)
    
    # Find the matching week
    week_row <- current_data[current_data$week_num == week_num, ]
    if (nrow(week_row) == 0) return(0)
    
    # Average across zones for avg-based metrics, sum for count/acres
    if (isTRUE(config$aggregate_as_average)) {
      mean(week_row$value, na.rm = TRUE)
    } else {
      sum(week_row$value, na.rm = TRUE)
    }
  }, error = function(e) {
    warning(paste("Error getting current week value:", e$message))
    NULL
  })
}

#' Determine value box color and get comparison data
#' Uses weekly comparison: current week value vs 10yr weekly average
#' OPTIMIZED: Accepts optional weekly_value to avoid duplicate DB loads
#' @param metric_id Metric ID
#' @param current_value Current active value (for fallback)
#' @param analysis_date Date for analysis
#' @param config Metric configuration
#' @param zone_filter Zones to filter
#' @param weekly_value Optional: pre-loaded weekly value from historical data (avoids DB call)
#' @param facility_filter Optional: specific facility to compare against (uses facility historical avg)
#' @param fos_filter Optional: specific FOS emp_num to compare against (uses FOS-specific historical avg)
#' @param theme Color theme name; selects the good/warning/alert palette
#' @return List with color, historical_avg, current_week, pct_diff, and status
#' @export
get_dynamic_value_box_info <- function(metric_id, current_value, analysis_date, config, zone_filter = c("1", "2"), weekly_value = NULL, facility_filter = NULL, fos_filter = NULL, theme = getOption("mmcd.color.theme", "MMCD")) {
  default_color <- get_metric_bg_color(config, theme)
  result <- list(
    color = default_color,
    historical_avg = NULL,
    current_week = NULL,
    pct_diff = NULL,
    status = "default"
  )
  
  # Indicator colors follow the active theme, with app_config.yaml
  # thresholds.colors as an optional global override (see get_indicator_colors).
  ind <- tryCatch(get_indicator_colors(theme = theme), error = function(e) NULL)
  .pick <- function(key, fallback) {
    if (is.null(ind) || !key %in% names(ind)) return(fallback)
    v <- unname(ind[[key]])
    if (is.null(v) || length(v) != 1 || is.na(v) || !nzchar(v)) fallback else v
  }
  COLOR_GOOD    <- .pick("good",    "#16a34a")
  COLOR_WARNING <- .pick("warning", "#eab308")
  COLOR_ALERT   <- .pick("alert",   "#dc2626")
  
  # Only apply dynamic colors to specific metrics
  dynamic_metrics <- c("drone", "ground_prehatch", "catch_basin", "structure", 
                       "mosquito_monitoring", "suco")
  
  # Fixed percentage-based coloring (e.g., air_sites coverage %)
  if (isTRUE(config$color_mode == "fixed_pct")) {
    # Try config thresholds first, fall back to metric registry thresholds
    cfg_thresh <- tryCatch(get_config_threshold("fixed_pct", metric_id), error = function(e) NULL)
    thresholds <- cfg_thresh %||% config$color_thresholds
    is_inverse <- isTRUE(cfg_thresh$direction == "lower_is_better") || isTRUE(config$inverse_color)
    
    pct_val <- current_value
    if (is_inverse) {
      # Lower is better (e.g., vector index)
      if (pct_val <= thresholds$good) {
        result$color <- COLOR_GOOD
        result$status <- "good"
      } else if (pct_val <= thresholds$warning) {
        result$color <- COLOR_WARNING
        result$status <- "warning"
      } else {
        result$color <- COLOR_ALERT
        result$status <- "alert"
      }
    } else {
      # Higher is better (e.g., air_sites, prehatch_coverage)
      if (pct_val >= thresholds$good) {
        result$color <- COLOR_GOOD
        result$status <- "good"
      } else if (pct_val >= thresholds$warning) {
        result$color <- COLOR_WARNING
        result$status <- "warning"
      } else {
        result$color <- COLOR_ALERT
        result$status <- "alert"
      }
    }
    return(result)
  }
  
  # Percent-of-average coloring (e.g., mosquito monitoring current vs historical)
  # current_value = pct from value box (e.g., 76.5 means current is 76.5% of historical)
  if (isTRUE(config$color_mode == "pct_of_average")) {
    cfg_thresh <- tryCatch(get_config_threshold("pct_of_average", metric_id), error = function(e) NULL)
    thresholds <- cfg_thresh %||% config$color_thresholds
    pct_val <- current_value
    pct_diff_val <- round(pct_val - 100, 1)
    
    if (isTRUE(config$inverse_color) || isTRUE(cfg_thresh$direction == "lower_is_better")) {
      # Inverse: lower is better (mosquitoes - fewer = good)
      if (pct_val <= thresholds$good) {
        result$color <- COLOR_GOOD
        result$status <- "good"
      } else if (pct_val <= thresholds$warning) {
        result$color <- COLOR_WARNING
        result$status <- "warning"
      } else {
        result$color <- COLOR_ALERT
        result$status <- "alert"
      }
    } else {
      # Standard: higher is better
      if (pct_val >= (200 - thresholds$good)) {
        result$color <- COLOR_GOOD
        result$status <- "good"
      } else if (pct_val >= (200 - thresholds$warning)) {
        result$color <- COLOR_WARNING
        result$status <- "warning"
      } else {
        result$color <- COLOR_ALERT
        result$status <- "alert"
      }
    }
    
    result$pct_diff <- pct_diff_val
    return(result)
  }
  
  if (!metric_id %in% dynamic_metrics) return(result)
  
  # SUCO has goal-based logic — color based on progress toward goal
  if (metric_id == "suco") {
    cfg_goal <- tryCatch(get_config_threshold("goal", "suco"), error = function(e) NULL)
    goal_per_fac <- cfg_goal$goal_per_facility %||% 12
    num_facs <- cfg_goal$num_facilities %||% 6
    good_thresh <- cfg_goal$good %||% 6
    warning_thresh <- cfg_goal$warning %||% 4
    
    # District view: current_value = facilities_at_goal count (passed from stat box)
    # Facility view: current_value = SUCOs completed for that facility
    if (is.null(facility_filter)) {
      # District: compare facilities_at_goal count vs thresholds
      if (current_value >= good_thresh) {
        result$color <- COLOR_GOOD      # All facilities met goal
        result$status <- "good"
      } else if (current_value >= warning_thresh) {
        result$color <- COLOR_WARNING    # Most facilities met goal
        result$status <- "warning"
      } else {
        result$color <- COLOR_ALERT      # Too few facilities met goal
        result$status <- "alert"
      }
      result$historical_avg <- num_facs
    } else {
      # Facility: compare SUCOs vs per-facility goal
      pct_of_goal <- if (goal_per_fac > 0) current_value / goal_per_fac else 0
      if (pct_of_goal >= 1.0) {
        result$color <- COLOR_GOOD
        result$status <- "good"
      } else if (pct_of_goal >= 0.75) {
        result$color <- COLOR_WARNING
        result$status <- "warning"
      } else {
        result$color <- COLOR_ALERT
        result$status <- "alert"
      }
      result$historical_avg <- goal_per_fac
    }
    return(result)
  }
  
  # Get WEEKLY comparison: current week value vs 10yr weekly average
  week_num <- lubridate::week(analysis_date)
  
  # Get 10-year weekly average — use most specific scope available:
  #   FOS (smallest area) -> Facility -> Zone (district-wide cache)
  # Each scope compares against its own historical average
  historical_avg <- if (!is.null(fos_filter)) {
    get_historical_week_avg_by_fos(metric_id, week_num, fos_filter, zone_filter)
  } else if (!is.null(facility_filter)) {
    get_historical_week_avg_by_facility(metric_id, week_num, facility_filter, zone_filter)
  } else {
    get_historical_week_avg(metric_id, week_num, zone_filter)
  }
  if (is.null(historical_avg) || historical_avg == 0) return(result)
  
  # Use pre-loaded weekly value if provided, otherwise use short-term cache
  current_week <- if (!is.null(weekly_value)) {
    weekly_value
  } else {
    get_cached_current_week_value(metric_id, analysis_date, zone_filter)
  }
  if (is.null(current_week)) return(result)
  
  result$historical_avg <- round(historical_avg, 0)
  result$current_week <- round(current_week, 0)
  result$pct_diff <- round(100 * (current_week - historical_avg) / historical_avg, 1)
  
  # Historical comparison — thresholds from config
  cfg_hist <- tryCatch(get_config_threshold("historical", metric_id), error = function(e) NULL)
  
  if (metric_id == "mosquito_monitoring" || isTRUE(cfg_hist$direction == "lower_is_better")) {
    # Inverse: lower is better (e.g., mosquito counts)
    good_mult    <- cfg_hist$good    %||% 1.1
    warning_mult <- cfg_hist$warning %||% 1.2
    if (current_week <= historical_avg * good_mult) {
      result$color <- COLOR_GOOD
      result$status <- "good"
    } else if (current_week <= historical_avg * warning_mult) {
      result$color <- COLOR_WARNING
      result$status <- "warning"
    } else {
      result$color <- COLOR_ALERT
      result$status <- "alert"
    }
  } else {
    # Standard: higher is better (treatments, coverage)
    good_mult    <- cfg_hist$good    %||% 0.9
    warning_mult <- cfg_hist$warning %||% 0.8
    if (current_week >= historical_avg * good_mult) {
      result$color <- COLOR_GOOD
      result$status <- "good"
    } else if (current_week >= historical_avg * warning_mult) {
      result$color <- COLOR_WARNING
      result$status <- "warning"
    } else {
      result$color <- COLOR_ALERT
      result$status <- "alert"
    }
  }
  
  result
}
