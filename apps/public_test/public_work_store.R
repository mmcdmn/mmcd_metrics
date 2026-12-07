# Helpers for the push route: the city list to match against, and storing a finished feed.

# City names for matching (cached in Redis for a day).
get_city_names <- function() {
  cached_list <- redis_get("work_today:city_names")
  if (!is.null(cached_list)) return(cached_list)
  connection <- get_db_connection()
  if (is.null(connection)) stop("no database connection for the city list")
  on.exit(safe_disconnect(connection), add = TRUE)
  citylist_rows <- DBI::dbGetQuery(connection, "SELECT DISTINCT name AS city FROM citylist WHERE name IS NOT NULL")
  mmcd_rows     <- DBI::dbGetQuery(connection, "SELECT DISTINCT city FROM lookup_towncode_name WHERE city IS NOT NULL")
  # src says which table a name came from: "ctu" = citylist, "mmcd" = lookup_towncode_name
  city_list <- rbind(data.frame(city = citylist_rows$city, src = "ctu",  stringsAsFactors = FALSE),
                     data.frame(city = mmcd_rows$city,     src = "mmcd", stringsAsFactors = FALSE))
  redis_set("work_today:city_names", city_list, ttl = 24 * 3600)
  city_list
}

# Keep one finished feed in Redis (it expires on its own after keep_last_good_connection hours) and
# note it in the status record. Used by the push route. Returns the new status.
store_feed <- function(type, feed, work_settings, status, now = Sys.time()) {
  redis_set(paste0("work_today:", type), feed, ttl = work_settings$keep_last_good_connection * 3600)
  status[[type]] <- list(last_ok = format(now, "%Y-%m-%dT%H:%M:%S", tz = work_settings$timezone),
                         last_error = NULL, private = feed$private,
                         as_of = feed$as_of, city_count = length(feed$cities))
  status
}
