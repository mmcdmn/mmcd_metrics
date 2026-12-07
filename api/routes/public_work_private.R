# =============================================================================
# API Routes: public work feed, private side (mounted at /v1/private/work-today)
# =============================================================================

source("/srv/shiny-server/shared/config.R")
source("/srv/shiny-server/shared/redis_cache.R")
source("/srv/shiny-server/shared/db_helpers.R")
source("/srv/shiny-server/apps/public_test/workbook_feed.R")
source("/srv/shiny-server/apps/public_test/public_work_store.R")

MAX_PUSHED_ROWS <- 1000L
MAX_TEXT_LENGTH <- 100L

#* Per kind of work
#* @get /status
#* @serializer json list(auto_unbox = TRUE)
function() {
  status <- redis_get("work_today:status")
  if (is.null(status)) list(message = "no workbook has been pushed yet") else status
}

#* Receive the rows of one workbook
#* @post /feed
#* @serializer json list(auto_unbox = TRUE)
function(req, res) {
  work_settings <- get_app_config()$public_works
  if (is.null(work_settings)) stop("config/app_config.yaml has no public_works block")

  refuse <- function(code, message) { res$status <- code; list(error = message) }

  body <- tryCatch(jsonlite::fromJSON(req$postBody, simplifyVector = TRUE), error = function(error) NULL)
  if (is.null(body) || !is.list(body)) return(refuse(400, "body must be JSON"))

  type <- body$type
  if (!is.character(type) || length(type) != 1 || !(type %in% unlist(work_settings$work_types)))
    return(refuse(400, "unknown type"))

  saved_time <- if (is.character(body$saved_time) && length(body$saved_time) == 1)
    as.POSIXct(body$saved_time, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC") else as.POSIXct(NA)
  if (is.na(saved_time) || saved_time > Sys.time() + 86400) return(refuse(400, "saved_time must be a past UTC time like 2026-12-01T19:28:33Z"))

  workbook_rows <- body$rows
  if (!is.data.frame(workbook_rows) || !all(c("facility", "city_raw", "box") %in% names(workbook_rows)))
    return(refuse(400, "rows must be a list of {facility, city_raw, box}"))
  if (nrow(workbook_rows) < 1 || nrow(workbook_rows) > MAX_PUSHED_ROWS) return(refuse(400, "wrong number of rows"))
  workbook_rows <- workbook_rows[, c("facility", "city_raw", "box")]
  if (!is.character(workbook_rows$facility) || !is.character(workbook_rows$city_raw) ||
      !(is.logical(workbook_rows$box)) ||
      anyNA(workbook_rows$city_raw) || any(nchar(workbook_rows$city_raw) > MAX_TEXT_LENGTH) ||
      any(nchar(workbook_rows$facility[!is.na(workbook_rows$facility)]) > MAX_TEXT_LENGTH))
    return(refuse(400, "rows have the wrong shape"))

  city_list <- tryCatch(get_city_names(), error = function(error) NULL)
  if (is.null(city_list)) return(refuse(503, "city list unavailable"))

  status <- redis_get("work_today:status")
  if (is.null(status)) status <- list()
  now <- Sys.time()
  outcome <- tryCatch(
    build_feed_from_rows(type, workbook_rows, saved_time, work_settings, city_list, now),
    error = function(error) conditionMessage(error))

  if (is.character(outcome)) {                       # a bad read: keep the previous copy, say why in /status
    status[[type]]$last_error    <- outcome
    status[[type]]$last_error_at <- format(now, "%Y-%m-%dT%H:%M:%S", tz = work_settings$timezone)
    redis_set("work_today:status", status, ttl = NULL)
    return(refuse(422, outcome))
  }

  redis_set("work_today:status", store_feed(type, outcome, work_settings, status, now), ttl = NULL)
  list(ok = TRUE, type = type, as_of = outcome$as_of, city_count = length(outcome$cities))
}
