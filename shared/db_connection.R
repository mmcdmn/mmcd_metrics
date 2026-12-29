# =============================================================================
# Database connection, environment loading, caching, debug logging
# =============================================================================

# Load required libraries
suppressPackageStartupMessages({
  library(DBI)
  # RPostgres may not be installed in test environments;
  # load conditionally so all function definitions still get processed
  if (!requireNamespace("RPostgres", quietly = TRUE)) {
    message("Note: RPostgres not available - database connections will not work")
  } else {
    library(RPostgres)
  }
  library(dplyr)
})
# Source color themes - try multiple paths to find color_themes.R
# Source color themes directly (will attempt from multiple paths)
color_themes_paths <- c(
  "color_themes.R",
  "../../shared/color_themes.R",
  "../shared/color_themes.R",
  "../../../shared/color_themes.R",
  "shared/color_themes.R"
)

color_themes_loaded <- FALSE
for (ct_path in color_themes_paths) {
  if (file.exists(ct_path)) {
    tryCatch({
      source(ct_path, local = FALSE)
      color_themes_loaded <- TRUE
      break
    }, error = function(e) {
      # Continue to next path
    })
  }
}

if (!color_themes_loaded) {
  message("Note: color_themes.R not found. Using default MMCD colors only.")
}

# =============================================================================
# LOAD CONNECTION POOL MODULE
# =============================================================================
# Source the connection pooling module for improved performance
# This provides get_pool() which maintains persistent database connections
tryCatch({
  # Try to source from same directory
  source_paths <- c(
    file.path(dirname(sys.frame(1)$ofile %||% ""), "db_pool.R"),
    "shared/db_pool.R",
    "../../shared/db_pool.R",
    "../../../shared/db_pool.R",
    "db_pool.R",
    "../shared/db_pool.R"
  )
  
  pool_loaded <- FALSE
  for (path in source_paths) {
    if (!is.null(path) && file.exists(path)) {
      source(path, local = FALSE)
      pool_loaded <- TRUE
      break
    }
  }
  
  if (!pool_loaded) {
    message("Note: db_pool.R not found. Connection pooling not available.")
    message("      Using traditional connections (create/disconnect per query)")
  }
}, error = function(e) {
  message("Note: Could not load db_pool.R - ", e$message)
  message("      Using traditional connections")
})

# Set default color theme to MMCD if not already set
#########################################################
## HERE IS WHERE WE SET THE COLOR THEME
##########################################################
# This ensures all apps use MMCD theme unless explicitly changed
if (is.null(getOption("mmcd.color.theme"))) {
  options(mmcd.color.theme = "MMCD")
}

# Define NULL coalescing operator if not already defined (from color_themes.R)
if (!exists("%||%", mode = "function")) {
  `%||%` <- function(a, b) if (is.null(a)) b else a
}
# =============================================================================
# DEBUG LOGGING
# =============================================================================
# Diagnostic tracing that used to run unconditionally inside render paths and
# data loaders. Off by default; enable with options(mmcd.debug = TRUE) (or the
# MMCD_DEBUG environment variable) when investigating a specific app.
mmcd_debug_enabled <- function() {
  opt <- getOption("mmcd.debug", NULL)
  if (!is.null(opt)) return(isTRUE(opt))
  nzchar(Sys.getenv("MMCD_DEBUG"))
}

#' Print a debug line only when debug logging is enabled
mmcd_debug <- function(...) {
  if (mmcd_debug_enabled()) cat(...)
  invisible(NULL)
}
# =============================================================================
# IN-MEMORY LOOKUP CACHE (Fast per-process cache)
# =============================================================================

# =============================================================================
# Source Redis cache layer (if available)
# =============================================================================
.redis_source_paths <- c(
  "/srv/shiny-server/shared/redis_cache.R",
  "redis_cache.R",
  "../../shared/redis_cache.R",
  "../shared/redis_cache.R",
  "../../../shared/redis_cache.R",
  "shared/redis_cache.R"
)
for (.rp in .redis_source_paths) {
  if (file.exists(.rp) && !exists("redis_is_active", mode = "function")) {
    tryCatch(source(.rp, local = FALSE), error = function(e) {
      message("[db_helpers] Could not source redis_cache.R: ", e$message)
    })
    break
  }
}
if (exists(".redis_source_paths")) rm(.redis_source_paths)
if (exists(".rp")) rm(.rp)
# In-memory cache for lookup tables. Much faster than file-based cache.
# Shared across all sessions in the same R process.

.lookup_memory_cache <- new.env(parent = emptyenv())
.lookup_cache_timestamps <- new.env(parent = emptyenv())
LOOKUP_CACHE_TTL_SECONDS <- 300  # 5 minutes

#' Get item from in-memory cache
get_memory_cached <- function(key) {
  if (!exists(key, envir = .lookup_memory_cache)) return(NULL)
  
  # Check if expired
  if (exists(key, envir = .lookup_cache_timestamps)) {
    cached_time <- get(key, envir = .lookup_cache_timestamps)
    if (as.numeric(difftime(Sys.time(), cached_time, units = "secs")) > LOOKUP_CACHE_TTL_SECONDS) {
      # Expired - remove and return NULL
      rm(list = key, envir = .lookup_memory_cache)
      rm(list = key, envir = .lookup_cache_timestamps)
      return(NULL)
    }
  }
  
  get(key, envir = .lookup_memory_cache)
}

#' Set item in in-memory cache
set_memory_cached <- function(key, value) {
  assign(key, value, envir = .lookup_memory_cache)
  assign(key, Sys.time(), envir = .lookup_cache_timestamps)
  invisible(value)
}

#' Clear in-memory cache
clear_memory_cache <- function() {
  rm(list = ls(.lookup_memory_cache), envir = .lookup_memory_cache)
  rm(list = ls(.lookup_cache_timestamps), envir = .lookup_cache_timestamps)
  message("In-memory lookup cache cleared")
}
# =============================================================================
# LOOKUP CACHE - Redis-backed cache for static reference data
# =============================================================================
# Cache for lookup tables that don't change frequently.
# L1: In-memory (same R process) — L2: Redis (shared across workers)
# No file-based RDS fallback — Redis is the single source of truth.

# Load entire lookup cache from Redis (returns named list)
load_lookup_cache <- function() {
  if (exists("redis_is_active", mode = "function") && redis_is_active()) {
    tryCatch({
      return(load_lookup_cache_redis())
    }, error = function(e) {
      warning(paste("[lookup cache] Redis read error:", e$message))
    })
  }
  # Return whatever is in memory as last resort
  keys <- ls(.lookup_memory_cache)
  if (length(keys) == 0) return(list())
  vals <- lapply(keys, function(k) get(k, envir = .lookup_memory_cache))
  names(vals) <- keys
  vals
}

# Get a specific item from the lookup cache (memory → Redis)
get_cached_lookup <- function(key) {
  # 1. Try in-memory (fastest, same-process)
  mem_val <- get_memory_cached(key)
  if (!is.null(mem_val)) return(mem_val)

  # 2. Try Redis (shared across workers)
  if (exists("redis_is_active", mode = "function") && redis_is_active()) {
    redis_val <- tryCatch(get_lookup_redis(key), error = function(e) NULL)
    if (!is.null(redis_val)) {
      # Populate in-memory for next call
      set_memory_cached(key, redis_val)
      return(redis_val)
    }
  }

  NULL
}

# Set a specific item in the lookup cache (writes to memory + Redis)
set_cached_lookup <- function(key, value) {
  # In-memory (fastest for same-process)
  set_memory_cached(key, value)

  # Redis (shared across workers)
  if (exists("redis_is_active", mode = "function") && redis_is_active()) {
    tryCatch({
      set_lookup_redis(key, value)
      # Also store timestamp in Redis
      set_lookup_redis(paste0(key, "_timestamp"), Sys.time())
    }, error = function(e) {
      warning(paste("[lookup cache] Redis write error for", key, ":", e$message))
    })
  }
}

# Clear all cached lookups (call if reference data changes)
clear_lookup_cache <- function() {
  # Clear in-memory
  clear_memory_cache()
  # Clear Redis
  if (exists("redis_is_active", mode = "function") && redis_is_active()) {
    tryCatch(clear_lookup_cache_redis(), error = function(e) {
      warning(paste("[lookup cache] Redis clear error:", e$message))
    })
  }
}

# Load environment variables function
load_env_vars <- function() {
  # Load environment variables from .env file (for local development)
  # or from Docker environment variables (for production)
  env_paths <- c(
    "../../.env",           # For local development from apps/*/
    "../../../.env",        # Alternative local path
    "/srv/shiny-server/.env", # Docker path
    ".env"                  # Root directory (when called from shared/)
  )
  
  # Try to load from .env file first
  env_loaded <- FALSE
  for (path in env_paths) {
    if (file.exists(path)) {
      readRenviron(path)
      env_loaded <- TRUE
      break
    }
  }
  
  # Environment variables might already be set (Docker)
  required_vars <- c("DB_HOST", "DB_PORT", "DB_NAME", 
                     "DB_USER", "DB_PASSWORD")
  
  if (!env_loaded && !all(sapply(required_vars, function(var) Sys.getenv(var) != ""))) {
    warning("Could not load environment variables from .env file and required variables are not set")
    return(FALSE)
  }
  
  return(TRUE)
}
# =============================================================================
# DATABASE CONNECTION FUNCTIONS
# =============================================================================

# Centralized database connection function
# NOW WITH CONNECTION POOLING SUPPORT!
# 
# If db_pool.R is loaded, this function will use the connection pool
# for better performance. Otherwise, falls back to traditional connections.
# 
# Usage:
#   conn <- get_db_connection()
#   data <- dbGetQuery(conn, "SELECT ...")
#   dbDisconnect(conn)  # Optional with pooling (no-op), required without
#
# For best performance, update your code to use get_pool() directly:
#   conn <- get_pool()
#   data <- dbGetQuery(conn, "SELECT ...")
#   # No disconnect needed!
get_db_connection <- function() {
  # Check if connection pool is available (from db_pool.R)
  if (exists("get_pool", mode = "function")) {
    # Use connection pool - much faster!
    # Wrap in tryCatch so callers with fallbacks (e.g. get_facility_lookup,
    # get_structure_type_choices) get NULL instead of a fatal stop()
    pool <- tryCatch(get_pool(), error = function(e) {
      warning(paste("[db_helpers] Pool unavailable:", e$message))
      NULL
    })
    return(pool)
  }
  
  # Fallback to traditional connection if pool not available
  if (!load_env_vars()) {
    warning("Failed to load environment variables")
    return(NULL)
  }
  
  tryCatch({
    con <- dbConnect(
      RPostgres::Postgres(),
      host = Sys.getenv("DB_HOST"),
      port = as.numeric(Sys.getenv("DB_PORT")),
      dbname = Sys.getenv("DB_NAME"),
      user = Sys.getenv("DB_USER"),
      password = Sys.getenv("DB_PASSWORD")
    )
    return(con)
  }, error = function(e) {
    warning(paste("Database connection failed:", e$message))
    return(NULL)
  })
}

# Safe disconnect function - only disconnects traditional connections, not pools
safe_disconnect <- function(con) {
  if (is.null(con)) return(invisible(NULL))

  # Check if this is a pool object - if so, don't disconnect
  if (inherits(con, "Pool")) {
    return(invisible(NULL))
  }

  # For traditional connections, disconnect normally
  tryCatch({
    dbDisconnect(con)
  }, error = function(e) {
    # Silently ignore disconnect errors
    invisible(NULL)
  })
}

#' Run a function with a database connection, auto-disconnecting on exit.
#' Replaces the get_db_connection / tryCatch / safe_disconnect boilerplate.
#'
#' @param fn A function(con) that receives the open connection.
#' @return Whatever fn(con) returns, or NULL if the connection failed.
with_db <- function(fn) {
  con <- get_db_connection()
  if (is.null(con)) return(NULL)
  on.exit(safe_disconnect(con), add = TRUE)
  fn(con)
}
