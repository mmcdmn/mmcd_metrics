# =============================================================================
# MMCD Metrics — shared bootstrap
# =============================================================================
# Source this once from any app.R:
#
#   .shared_dir <- "../../shared"
#   source(file.path(.shared_dir, "init.R"))
#
# It loads the common set every app needs. App-specific files (data_functions.R,
# display_functions.R, etc.) are still sourced by the app itself.
# =============================================================================

if (!exists(".shared_dir")) {
  stop("Set .shared_dir before sourcing init.R  (e.g. .shared_dir <- '../../shared')")
}

source(file.path(.shared_dir, "app_libraries.R"))
source(file.path(.shared_dir, "db_helpers.R"))
source(file.path(.shared_dir, "server_utilities.R"))
source(file.path(.shared_dir, "accessibility_helpers.R"))
source(file.path(.shared_dir, "stat_box_helpers.R"))
source(file.path(.shared_dir, "url_state_helpers.R"))
