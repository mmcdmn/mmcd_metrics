# =============================================================================
# API Routes: public "where we're working" feed
# =============================================================================

source("/srv/shiny-server/shared/config.R")
source("/srv/shiny-server/shared/redis_cache.R")
source("/srv/shiny-server/apps/public_test/workbook_feed.R")

#* Cities with drone and helicopter work. Cleaned fields only (type, as_of, cities).
#* @get /current
#* @serializer json list(auto_unbox = TRUE)
function(res) {   # plumber fills this in BY NAME: it must be called "res" (or "req"), not a longer name
  res$setHeader("Cache-Control", "public, max-age=60")
  work_settings <- get_app_config()$public_works
  if (is.null(work_settings)) stop("config/app_config.yaml has no public_works block")
  types <- unlist(work_settings$work_types)                  #from the config
  feeds <- setNames(lapply(types, function(type) redis_get(paste0("work_today:", type))), types)
  build_payload(feeds, types, timezone = work_settings$timezone)
}
