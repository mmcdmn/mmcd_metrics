# =============================================================================
# SQL filter building helpers and table strategy
# =============================================================================

# =============================================================================
# SQL FILTER BUILDING HELPERS
# =============================================================================
# Standardized functions for building SQL WHERE clauses from filter inputs.
# These replace the repetitive pattern of checking for NULL/"all" and building
# IN clauses that was duplicated 30+ times across apps.

#' Check if a filter should be applied (not null, not empty, not "all")
#' @param filter_values Vector of filter values from user input
#' @param case_sensitive If FALSE (default), checks for "all" case-insensitively
#' @return TRUE if filter should be applied, FALSE otherwise
is_valid_filter <- function(filter_values, case_sensitive = FALSE) {
  if (is.null(filter_values) || length(filter_values) == 0) {
    return(FALSE)
  }
  
  # Check for "all" value (case-insensitive by default)
  all_check <- if (case_sensitive) {
    "all" %in% filter_values || "All" %in% filter_values
  } else {
    "all" %in% tolower(filter_values)
  }
  
  return(!all_check)
}

#' Build a SQL IN clause from a vector of values
#' @param values Vector of values to include in the IN clause
#' @return String like "'val1', 'val2', 'val3'" ready for SQL IN ()
build_sql_in_list <- function(values) {
  if (is.null(values) || length(values) == 0) {
    return("")
  }
  paste0("'", values, "'", collapse = ", ")
}

#' Build a complete SQL WHERE clause for a column IN filter
#' @param column_name The SQL column name (e.g., "facility", "gis.facility")
#' @param filter_values Vector of filter values
#' @param prefix What to prepend (default "AND ") - use "" for first clause
#' @return String like "AND facility IN ('E', 'W')" or "" if filter not valid
build_sql_in_clause <- function(column_name, filter_values, prefix = "AND ") {
  if (!is_valid_filter(filter_values)) {
    return("")
  }
  
  in_list <- build_sql_in_list(filter_values)
  paste0(prefix, column_name, " IN (", in_list, ")")
}

#' Build SQL WHERE clause for a single value (equals)
#' @param column_name The SQL column name
#' @param value Single value to match
#' @param prefix What to prepend (default "AND ")
#' @return String like "AND zone = '1'" or "" if value is null
build_sql_equals_clause <- function(column_name, value, prefix = "AND ") {
  if (is.null(value) || length(value) == 0 || (is.character(value) && value == "")) {
    return("")
  }
  paste0(prefix, column_name, " = '", value, "'")
}

# =============================================================================
# STANDARDIZED DATA FILTER
# =============================================================================
# Shared apply_data_filters() used by all apps to filter sites/treatments
# after load_raw_data(). Replaces 6 nearly-identical per-app copies.

#' Apply standard filters to a sites+treatments data list
#'
#' Works with the standardized list(sites, treatments, total_count, ...)
#' returned by every app's load_raw_data().
#'
#' @param data       List with $sites, $treatments, $total_count (and any extras)
#' @param facility_filter  Character vector of facility codes, or NULL/"all"
#' @param foreman_filter   Character vector, or NULL/"all"
#' @param zone_filter      Character vector of zone codes, or NULL
#' @param foreman_col      Column name used for foreman in sites & treatments
#'                         ("foreman" for drone/struct_trt, "fosarea" for others)
#' @param convert_foreman_shortnames  If TRUE, treat foreman_filter values as
#'                         shortnames and map to emp_num via get_foremen_lookup()
#'                         before filtering. Used only by drone.
#' @param filter_treatments_by How to filter treatments:
#'   "direct"   – apply same column filters to treatments (default)
#'   "sitecode" – filter treatments to sitecode %in% filtered sites$sitecode
#'   "none"     – don't touch treatments (e.g. air_sites has none)
#' @param keep_original_total If TRUE, total_count = data$total_count (universe).
#'                            If FALSE (default), total_count = nrow(filtered sites).
#' @param extra_filters Named list of column=values for app-specific filters
#'                      (e.g. list(prehatch = "PREHATCH") for drone prehatch_only)
#' @return Filtered data list preserving all extra fields from input
apply_standard_data_filters <- function(data,
                               facility_filter = NULL,
                               foreman_filter  = NULL,
                               zone_filter     = NULL,
                               foreman_col     = "foreman",
                               convert_foreman_shortnames = FALSE,
                               filter_treatments_by = "direct",
                               keep_original_total  = FALSE,
                               extra_filters        = NULL) {

  sites      <- data$sites
  treatments <- data$treatments

  # Early return on empty data — preserve any extra fields
  if (is.null(sites) || nrow(sites) == 0) {
    out <- list(sites = data.frame(), treatments = data.frame(), total_count = 0)
    # Carry through extra fields (e.g. pre_aggregated)
    extras <- setdiff(names(data), c("sites", "treatments", "total_count"))
    for (nm in extras) out[[nm]] <- data[[nm]]
    return(out)
  }

  # --- helper: filter a df on a column if it exists --------------------------
  filter_col <- function(df, col, vals) {
    if (!is.null(df) && nrow(df) > 0 && col %in% names(df)) {
      df %>% dplyr::filter(.data[[col]] %in% vals)
    } else {
      df
    }
  }

  # --- Facility filter -------------------------------------------------------
  if (is_valid_filter(facility_filter)) {
    sites <- filter_col(sites, "facility", facility_filter)
    if (filter_treatments_by == "direct") {
      treatments <- filter_col(treatments, "facility", facility_filter)
    }
  }

  # --- Zone filter ------------------------------------------------------------
  if (!is.null(zone_filter) && length(zone_filter) > 0) {
    sites <- filter_col(sites, "zone", zone_filter)
    if (filter_treatments_by == "direct") {
      treatments <- filter_col(treatments, "zone", zone_filter)
    }
  }

  # --- Foreman filter ---------------------------------------------------------
  if (is_valid_filter(foreman_filter)) {
    actual_values <- foreman_filter
    if (convert_foreman_shortnames) {
      lkp <- get_foremen_lookup()
      actual_values <- lkp$emp_num[lkp$shortname %in% foreman_filter]
    }
    sites <- filter_col(sites, foreman_col, actual_values)
    if (filter_treatments_by == "direct") {
      treatments <- filter_col(treatments, foreman_col, actual_values)
    }
  }

  # --- Extra app-specific column filters (e.g. prehatch) ----------------------
  if (!is.null(extra_filters) && is.list(extra_filters)) {
    for (col in names(extra_filters)) {
      sites <- filter_col(sites, col, extra_filters[[col]])
      if (filter_treatments_by == "direct") {
        treatments <- filter_col(treatments, col, extra_filters[[col]])
      }
    }
  }

  # --- sitecode-based treatment matching (ground_prehatch) --------------------
  if (filter_treatments_by == "sitecode" &&
      !is.null(treatments) && nrow(treatments) > 0 && nrow(sites) > 0) {
    treatments <- treatments %>% dplyr::filter(sitecode %in% sites$sitecode)
  }

  # --- Build return list preserving extra fields ------------------------------
  out <- list(
    sites      = sites,
    treatments = if (is.null(treatments)) data.frame() else treatments,
    total_count = if (keep_original_total) data$total_count else nrow(sites)
  )
  extras <- setdiff(names(data), c("sites", "treatments", "total_count"))
  for (nm in extras) out[[nm]] <- data[[nm]]
  out
}

# Get year ranges from current and archive tables for historical data
# This handles March transitions when data moves between tables
get_historical_year_ranges <- function(con, current_table, archive_table, date_column = "inspdate") {
  if (is.null(con)) {
    return(list(current_years = c(), archive_years = c()))
  }
  
  tryCatch({
    # Get year ranges from each table to determine data availability
    current_year_query <- sprintf("SELECT MIN(EXTRACT(YEAR FROM %s)) as min_year, MAX(EXTRACT(YEAR FROM %s)) as max_year FROM %s WHERE %s IS NOT NULL", 
                                   date_column, date_column, current_table, date_column)
    archive_year_query <- sprintf("SELECT MIN(EXTRACT(YEAR FROM %s)) as min_year, MAX(EXTRACT(YEAR FROM %s)) as max_year FROM %s WHERE %s IS NOT NULL", 
                                   date_column, date_column, archive_table, date_column)
    
    current_year_range <- dbGetQuery(con, current_year_query)
    archive_year_range <- dbGetQuery(con, archive_year_query)
    
    # Determine which years to get from which table based on actual data availability
    current_years <- c()
    archive_years <- c()
    
    if (!is.na(current_year_range$min_year) && !is.na(current_year_range$max_year)) {
      current_years <- seq(current_year_range$min_year, current_year_range$max_year, 1)
    }
    
    if (!is.na(archive_year_range$min_year) && !is.na(archive_year_range$max_year)) {
      archive_years <- seq(archive_year_range$min_year, archive_year_range$max_year, 1)
    }
    
    return(list(current_years = current_years, archive_years = archive_years))
    
  }, error = function(e) {
    warning(paste("Error getting historical year ranges:", e$message))
    return(list(current_years = c(), archive_years = c()))
  })
}

# =============================================================================
# TABLE STRATEGY: Determine which tables to query based on ACTUAL data
# =============================================================================
# Instead of comparing analysis_date year vs Sys.Date() year, this queries
# the database to see what years actually exist in current vs archive tables.
# Caches the result per table pair for 300 seconds (5 min) to avoid repeated
# DB queries within the same session.
#
# Usage:
#   strategy <- get_table_strategy(analysis_date)
#   # strategy$query_current   - TRUE/FALSE
#   # strategy$query_archive   - TRUE/FALSE
#   # strategy$insptrt_source  - SQL fragment: table name or UNION ALL
#
# For custom table pairs (e.g., dbadult_insp_*):
#   strategy <- get_table_strategy(analysis_date,
#     current_table = "dbadult_insp_current",
#     archive_table = "dbadult_insp_archive")
# =============================================================================

.table_strategy_cache <- new.env(parent = emptyenv())

get_table_strategy <- function(analysis_date,
                               current_table = "dblarv_insptrt_current",
                               archive_table = "dblarv_insptrt_archive",
                               date_column = "inspdate",
                               ttl_seconds = 300) {
  
  # Default: both tables, covers the common case
  default_result <- function() {
    list(
      query_current = TRUE,
      query_archive = TRUE,
      current_years = integer(0),
      archive_years = integer(0),
      insptrt_source = sprintf("(SELECT * FROM %s UNION ALL SELECT * FROM %s)",
                               current_table, archive_table)
    )
  }
  
  # Cache key based on table pair (not date — year ranges don't change often)
  cache_key <- paste(current_table, archive_table, sep = "|")
  
  # Check cache
  if (exists(cache_key, envir = .table_strategy_cache)) {
    cached <- get(cache_key, envir = .table_strategy_cache)
    if (difftime(Sys.time(), cached$timestamp, units = "secs") < ttl_seconds) {
      # Use cached year ranges, just re-evaluate which tables needed for THIS date
      return(evaluate_strategy(cached$current_years, cached$archive_years,
                               analysis_date, current_table, archive_table))
    }
  }
  
  # Query database for actual year ranges
  con <- get_db_connection()
  if (is.null(con)) return(default_result())
  
  tryCatch({
    year_ranges <- get_historical_year_ranges(con, current_table, archive_table, date_column)
    safe_disconnect(con)
    
    # Cache the year ranges
    assign(cache_key, list(
      current_years = year_ranges$current_years,
      archive_years = year_ranges$archive_years,
      timestamp = Sys.time()
    ), envir = .table_strategy_cache)
    
    evaluate_strategy(year_ranges$current_years, year_ranges$archive_years,
                      analysis_date, current_table, archive_table)
    
  }, error = function(e) {
    warning(paste("get_table_strategy error:", e$message))
    tryCatch(safe_disconnect(con), error = function(e2) NULL)
    default_result()
  })
}

# Internal: Given known year ranges, decide which tables to query for a date
evaluate_strategy <- function(current_years, archive_years,
                              analysis_date, current_table, archive_table) {
  target_year <- as.integer(format(as.Date(analysis_date), "%Y"))
  
  in_current <- target_year %in% current_years
  in_archive <- target_year %in% archive_years
  
  query_current <- in_current
  query_archive <- in_archive
  
  # Fallback: if the target year isn't in either table, query both
  if (!in_current && !in_archive) {
    query_current <- TRUE
    query_archive <- TRUE
  }
  
  # Build SQL source fragment
  if (query_current && query_archive) {
    insptrt_source <- sprintf("(SELECT * FROM %s UNION ALL SELECT * FROM %s)",
                              current_table, archive_table)
  } else if (query_archive) {
    insptrt_source <- archive_table
  } else {
    insptrt_source <- current_table
  }
  
  list(
    query_current  = query_current,
    query_archive  = query_archive,
    current_years  = current_years,
    archive_years  = archive_years,
    insptrt_source = insptrt_source
  )
}

