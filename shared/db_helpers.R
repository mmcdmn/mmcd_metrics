# =============================================================================
# MMCD METRICS - SHARED HELPER FUNCTIONS (Facade)
# =============================================================================
# This file now sources focused modules. Existing source("db_helpers.R") lines
# in every app still work without changes.
#
# Modules:
#   db_connection.R    — DB connect/disconnect, env vars, caching, debug
#   sql_helpers.R      — SQL filter building, table strategy
#   lookup_functions.R — facility/foreman/species/material/zone lookups
#   export_helpers.R   — CSV export, universal text CSS
#   color_themes.R     — all color palettes (already sourced by db_connection.R)
#   historical_helpers.R — historical group labels, summarization
# =============================================================================

.db_helpers_dir <- local({
  for (i in seq_len(sys.nframe())) {
    f <- tryCatch(sys.frame(i)$ofile, error = function(e) NULL)
    if (!is.null(f) && grepl("db_helpers\\.R$", f)) return(dirname(f))
  }
  for (p in c("shared", "../../shared", "../shared", "../../../shared",
              "/srv/shiny-server/shared")) {
    if (file.exists(file.path(p, "db_connection.R"))) return(p)
  }
  "."
})

source(file.path(.db_helpers_dir, "db_connection.R"), local = TRUE)
source(file.path(.db_helpers_dir, "sql_helpers.R"), local = TRUE)
source(file.path(.db_helpers_dir, "lookup_functions.R"), local = TRUE)
source(file.path(.db_helpers_dir, "export_helpers.R"), local = TRUE)
source(file.path(.db_helpers_dir, "historical_helpers.R"), local = TRUE)

