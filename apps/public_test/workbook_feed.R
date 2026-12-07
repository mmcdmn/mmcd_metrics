# Turns the rows a PC pushed (facility, city name, ticked or not) into the public feed.
# The Excel reading itself is not here: it runs on the PC (workbook_connection), not on AWS.

MAX_CITIES_PER_TYPE <- 60L

# regex spelling fixes
clean_name <- function(raw_name) {
  name <- sub("^\\s*\\([A-Za-z]{1,3}\\)\\s*", "", raw_name)         # county prefix "(hn) "
  name <- gsub("\\s+", " ", trimws(name))
  name <- gsub("\\bSt\\.(?=[A-Za-z])", "St. ", name, perl = TRUE)   # "St.Paul" -> "St. Paul"
  sub("\\s+Twp\\.?$", " Township", name, ignore.case = TRUE)        # "Baytown Twp." -> "Baytown Township"
}
city_key <- function(name) {                                        
  key <- tolower(name)
  key <- gsub("\\bsaint\\b", "st", key)
  key <- gsub("\\btwp\\b", "township", key)
  gsub("[^a-z0-9]", "", key)
}

# map city names in the workbook to the city names in the database
resolve_names <- function(cleaned_names, city_list) {
  citylist_names <- city_list$city[city_list$src == "ctu"]
  mmcd_names     <- city_list$city[city_list$src == "mmcd"]
  citylist_keys  <- city_key(citylist_names)
  mmcd_keys      <- city_key(mmcd_names)
  resolve_one <- function(name) {
    key <- city_key(name)
    position <- match(key, citylist_keys)
    if (!is.na(position)) return(citylist_names[position])
    if (!grepl("township$", key)) {                                  # "Credit River" -> "Credit River Township"
      position <- match(paste0(key, "township"), citylist_keys)
      if (!is.na(position)) return(citylist_names[position])
    }
    position <- match(key, mmcd_keys)
    if (!is.na(position)) return(mmcd_names[position])
    if (grepl("township$", key)) {
      position <- match(sub("township$", "", key), mmcd_keys)
      if (!is.na(position)) return(mmcd_names[position])
    }
    NA_character_
  }
  resolved <- vapply(cleaned_names, resolve_one, character(1), USE.NAMES = FALSE)
  sub("\\bSaint\\b", "St.", resolved)
}

# find the age of a particular workbook's last know edit timestamp.
age_in_days <- function(as_of, timezone, now = Sys.time()) {
  today <- as.Date(format(now, tz = timezone))
  as.integer(today - as.Date(as_of))
}
is_fresh <- function(as_of, timezone, stale_after_days, now = Sys.time()) {
  age <- age_in_days(as_of, timezone, now)
  !is.na(age) & age >= 0L & age <= stale_after_days
}

# build the feed for one source from the rows read off its sheet (as sent by the PC).
# Used by the push route: the PC reads the workbook, the server does the rest.
#   workbook_rows  data.frame: facility, city_raw, box (TRUE / FALSE / NA)
#   saved_time     POSIXct, when the workbook file was last saved
build_feed_from_rows <- function(type, workbook_rows, saved_time, work_settings, city_list, now = Sys.time()) {
  timezone <- work_settings$timezone
  if (nrow(workbook_rows) == 0) stop("no tick-box lists found")
  workbook_rows$city <- resolve_names(clean_name(workbook_rows$city_raw), city_list)
  as_of <- as.Date(format(saved_time, tz = timezone))     # the file's saved date, Minnesota time
  file_is_fresh <- is_fresh(as_of, timezone, work_settings$stale_after_days, now)
  shown_rows <- if (file_is_fresh) workbook_rows[workbook_rows$box %in% TRUE, ] else workbook_rows[0, ]
  cities <- sort(unique(shown_rows$city[!is.na(shown_rows$city)]))
  if (length(cities) > MAX_CITIES_PER_TYPE)
    stop(length(cities), " cities ticked (more than ", MAX_CITIES_PER_TYPE, "): treating as a bad read")
  list(
    type = type, as_of = format(as_of, "%Y-%m-%d"), cities = cities,
    built_at = format(now, "%Y-%m-%dT%H:%M:%S", tz = timezone),
    modified = format(saved_time, "%Y-%m-%dT%H:%M:%S", tz = "UTC"),
    private = list(                                       # for /status only, never public
      stale        = !file_is_fresh,                        # TRUE: the file is too old, so nothing is shown
      facilities   = sort(unique(workbook_rows$facility)),  # read from the sheet
      held_back    = sort(unique(shown_rows$city_raw[is.na(shown_rows$city)])),
      bad_boxes    = workbook_rows$city_raw[is.na(workbook_rows$box)],
      ticked_total = sum(workbook_rows$box %in% TRUE)))
}

# the public JSON builder for the payload
build_payload <- function(feeds, source_types, timezone = "America/Chicago", now = Sys.time()) {
  work_list <- list(); missing_types <- character()
  for (source_type in source_types) {
    feed <- feeds[[source_type]]
    if (is.null(feed)) {
      missing_types <- c(missing_types, source_type)
    } else {
      work_list[[length(work_list) + 1L]] <-
        list(type = source_type, as_of = feed$as_of, cities = as.list(feed$cities))
    }
  }
  list(status = if (length(missing_types) == 0) "ok" else if (length(work_list) > 0) "partial" else "unavailable",
       generated_at = format(now, "%Y-%m-%dT%H:%M:%S%z", tz = timezone),
       work = work_list, unavailable_types = as.list(missing_types))
}