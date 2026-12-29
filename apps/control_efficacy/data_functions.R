# data_functions.R
# Database query functions for control efficacy app
#
# Functions:
# - load_treatment_data() - Get air treatment records (action='A')
# - load_checkback_data() - Get checkback inspections for treated sites
# - load_species_data_for_samples() - Get species composition for sample IDs
# - load_site_inspections() - Get all inspections at treated sites
# - get_matcodes_by_ingredient() - Look up matcodes by active ingredient
# - load_dosage_options() - Get available dosage options for a material

library(DBI)
library(RPostgres)

#' Load air treatment data within date range
#'
#' @param start_date Start date for query (character YYYY-MM-DD)
#' @param end_date End date for query (character YYYY-MM-DD)
#' @param facility_filter Filter by facility code ("all" for no filter)
#' @param matcode_filter Filter by material code ("all" for no filter)
#'
#' @return Data frame with columns: inspdate, facility, foreman, sitecode, 
#'         action, numdip, diphabitat, acres, matcode, pkey_pg, insptime
load_treatment_data <- function(start_date, end_date, facility_filter = "all", matcode_filter = "all") {
  tryCatch(with_db(function(con) {
    current_year <- as.integer(format(Sys.Date(), "%Y"))
    start_year <- as.integer(format(as.Date(start_date), "%Y"))
    end_year <- as.integer(format(as.Date(end_date), "%Y"))

    need_archive <- start_year < current_year
    need_current <- end_year >= current_year

    base_select <- "
      SELECT
        insp.inspdate,
        gis.fac_for_air AS facility,
        gis.zone,
        insp.sitecode,
        insp.action,
        insp.numdip,
        insp.diphabitat,
        insp.acres,
        insp.matcode,
        insp.sampnum_yr,
        insp.presamp_yr,
        mat.mattype,
        mat.effect_days,
        insp.pkey_pg,
        insp.insptime
      FROM %s insp
      LEFT JOIN gis_sectcode gis ON gis.sectcode = LEFT(insp.sitecode, 7)
      LEFT JOIN mattype_list_targetdose mat ON insp.matcode = mat.matcode
      WHERE insp.action = 'A'
        AND insp.inspdate >= '%s'
        AND insp.inspdate <= '%s'
    "

    queries <- c()
    if (need_current) {
      queries <- c(queries, sprintf(base_select, "dblarv_insptrt_current", start_date, end_date))
    }
    if (need_archive) {
      queries <- c(queries, sprintf(base_select, "dblarv_insptrt_archive", start_date, end_date))
    }

    query <- paste(queries, collapse = " UNION ALL ")
    treatments <- dbGetQuery(con, query)

    if (!is.null(treatments) && nrow(treatments) > 0) {
      treatments$inspdate <- as.Date(treatments$inspdate)
      if (facility_filter != "all") {
        treatments <- treatments[treatments$facility == facility_filter, ]
      }
      if (matcode_filter != "all") {
        treatments <- treatments[treatments$matcode == matcode_filter, ]
      }
      treatments
    } else {
      NULL
    }
  }), error = function(e) {
    message("Error loading treatment data: ", e$message)
    NULL
  })
}

#' Load checkback inspection data for treated sites
#'
#' @param treated_sites Vector of sitecodes that were treated
#' @param start_date Start date for treatments (character YYYY-MM-DD)
#' @param end_date End date for checkback search (character YYYY-MM-DD)
#'
#' @return Data frame with columns: inspdate, facility, foreman, sitecode,
#'         action, numdip, diphabitat, pkey_pg
load_checkback_data <- function(treated_sites, start_date, end_date) {
  
  if (is.null(treated_sites) || length(treated_sites) == 0) {
    return(NULL)
  }
  
  tryCatch(with_db(function(con) {
    current_year <- as.integer(format(Sys.Date(), "%Y"))
    start_year <- as.integer(format(as.Date(start_date), "%Y"))
    end_year <- as.integer(format(as.Date(end_date), "%Y"))

    need_archive <- start_year < current_year
    need_current <- end_year >= current_year

    site_list <- paste0("'", paste(treated_sites, collapse = "','"), "'")

    base_select <- "
      SELECT
        insp.inspdate,
        insp.insptime,
        gis.facility,
        gis.zone,
        insp.sitecode,
        insp.action,
        insp.numdip,
        insp.diphabitat,
        insp.posttrt_p,
        insp.sampnum_yr,
        insp.pkey_pg
      FROM %s insp
      LEFT JOIN gis_sectcode gis ON gis.sectcode = LEFT(insp.sitecode, 7)
      WHERE insp.sitecode IN (%s)
        AND insp.action = '4'
        AND insp.posttrt_p IS NOT NULL
        AND insp.inspdate >= '%s'
        AND insp.inspdate <= '%s'
    "

    queries <- c()
    if (need_current) {
      queries <- c(queries, sprintf(base_select, "dblarv_insptrt_current", site_list, start_date, end_date))
    }
    if (need_archive) {
      queries <- c(queries, sprintf(base_select, "dblarv_insptrt_archive", site_list, start_date, end_date))
    }

    query <- paste(queries, collapse = " UNION ALL ")
    checkbacks <- dbGetQuery(con, query)

    if (nrow(checkbacks) > 0) {
      checkbacks$inspdate <- as.Date(checkbacks$inspdate)
      checkbacks
    } else {
      NULL
    }
  }), error = function(e) {
    message("Error loading checkback data: ", e$message)
    NULL
  })
}

#' Load species data for a list of sample IDs
#'
#' @param sample_ids Character vector of sampnum_yr values
#' @param start_date Start date for query (character YYYY-MM-DD)
#' @param end_date End date for query (character YYYY-MM-DD)
#'
#' @return Data frame with sampnum_yr and species composition string
load_species_data_for_samples <- function(sample_ids, start_date, end_date) {
  
  if (is.null(sample_ids) || length(sample_ids) == 0) {
    return(NULL)
  }
  
  # Filter to valid sample IDs
  sample_ids <- sample_ids[!is.na(sample_ids) & sample_ids != ""]
  if (length(sample_ids) == 0) {
    return(NULL)
  }
  
  tryCatch(with_db(function(con) {
    current_year <- as.integer(format(Sys.Date(), "%Y"))
    start_year <- as.integer(format(as.Date(start_date), "%Y"))
    end_year <- as.integer(format(as.Date(end_date), "%Y"))

    need_archive <- start_year < current_year
    need_current <- end_year >= current_year

    sample_list <- paste0("'", paste(unique(sample_ids), collapse = "','"), "'")

    base_select <- "
      SELECT
        spp.sampnum_yr,
        spp.spp,
        spp.per as count,
        spec.genus,
        spec.species,
        samp.redblue,
        samp.missing
      FROM %s spp
      LEFT JOIN lookup_specieslist spec ON spp.spp = CAST(spec.sppcode AS VARCHAR)
      LEFT JOIN %s samp ON spp.sampnum_yr = samp.sampnum_yr
      WHERE spp.sampnum_yr IN (%s)
    "

    queries <- c()
    if (need_current) {
      queries <- c(queries, sprintf(base_select, "dblarv_species_current", "dblarv_sample_current", sample_list))
    }
    if (need_archive) {
      queries <- c(queries, sprintf(base_select, "dblarv_species_archive", "dblarv_sample_archive", sample_list))
    }

    query <- paste(queries, collapse = " UNION ALL ")
    species_data <- dbGetQuery(con, query)

    if (!is.null(species_data) && nrow(species_data) > 0) {
      # Aggregate species for each sample
      # Create formatted species strings like "Ae. vexans (90%), Cu. pipiens (10%)"
      species_summary <- species_data %>%
        group_by(sampnum_yr) %>%
        summarise(
          # Get redblue and missing from first row (should be same for all rows of same sample)
          redblue = first(redblue),
          missing = first(missing),
          # Create species composition string
          species_list = list({
            if (all(is.na(spp))) {
              NA
            } else {
              df <- data.frame(
                spp = spp[!is.na(spp)],
                count = count[!is.na(spp)],
                genus = genus[!is.na(spp)],
                species = species[!is.na(spp)],
                stringsAsFactors = FALSE
              ) %>%
                mutate(
                  species_name = ifelse(
                    !is.na(genus) & !is.na(species) & genus != "" & species != "",
                    paste0(substr(genus, 1, 2), ". ", species),
                    paste0("Spp", spp)
                  )
                ) %>%
                arrange(desc(count))
              
              paste(
                paste0(df$species_name, " (", df$count, "%)"),
                collapse = ", "
              )
            }
          }),
          .groups = "drop"
        ) %>%
        mutate(
          species_composition = ifelse(
            missing == TRUE | is.na(missing),
            "[Sample Missing]",
            ifelse(
              is.na(species_list) | lengths(species_list) == 0,
              "[No Species Data]",
              as.character(species_list)
            )
          )
        ) %>%
        select(sampnum_yr, species_composition, redblue, missing)
      
      species_summary
    } else {
      NULL
    }
  }), error = function(e) {
    message("Error loading species data: ", e$message)
    NULL
  })
}


#' Load all inspection records for treated sites (for control checkback detection)
#'
#' Returns action='4' inspections (both posttrt_p and non-posttrt_p) for treated sites.
#' Used to find pre-inspection dates relative to treatments to identify
#' control checkbacks (where treatment_date < pre_inspection_date).
#'
#' @param treated_sites Vector of sitecodes that were treated
#' @param start_date Start date for query (character YYYY-MM-DD)
#' @param end_date End date for query (character YYYY-MM-DD)
#'
#' @return Data frame with inspdate, facility, sitecode, numdip, sampnum_yr, posttrt_p, pkey_pg
load_site_inspections <- function(treated_sites, start_date, end_date) {

  if (is.null(treated_sites) || length(treated_sites) == 0) return(NULL)

  tryCatch(with_db(function(con) {
    current_year <- as.integer(format(Sys.Date(), "%Y"))
    start_year <- as.integer(format(as.Date(start_date), "%Y"))
    end_year <- as.integer(format(as.Date(end_date), "%Y"))

    need_archive <- start_year < current_year
    need_current <- end_year >= current_year

    site_list <- paste0("'", paste(treated_sites, collapse = "','"), "'")

    base_select <- "
      SELECT
        insp.inspdate,
        insp.insptime,
        COALESCE(gis.facility, insp.facility) AS facility,
        insp.sitecode,
        insp.action,
        insp.numdip,
        insp.sampnum_yr,
        insp.posttrt_p,
        insp.pkey_pg
      FROM %s insp
      LEFT JOIN gis_sectcode gis ON gis.sectcode = LEFT(insp.sitecode, 7)
      WHERE insp.sitecode IN (%s)
        AND insp.action IN ('4', '2', '1')
        AND insp.inspdate >= '%s'
        AND insp.inspdate <= '%s'
    "

    queries <- c()
    if (need_current) {
      queries <- c(queries, sprintf(base_select, "dblarv_insptrt_current", site_list, start_date, end_date))
    }
    if (need_archive) {
      queries <- c(queries, sprintf(base_select, "dblarv_insptrt_archive", site_list, start_date, end_date))
    }

    query <- paste(queries, collapse = " UNION ALL ")
    inspections <- dbGetQuery(con, query)

    if (nrow(inspections) > 0) {
      inspections$inspdate <- as.Date(inspections$inspdate)
      inspections
    } else {
      NULL
    }
  }), error = function(e) {
    message("Error loading site inspections: ", e$message)
    NULL
  })
}


# =============================================================================
# Material code and dosage lookup functions
# =============================================================================

#' Get larvicide matcodes by active ingredient name
#'
#' @param con Database connection
#' @param ingredient Character string to match against active_ingredient (case-insensitive)
#' @return Character vector of matcodes
get_matcodes_by_ingredient <- function(con, ingredient) {
  # Special case for Bti: also include Bti_VbacGS (matcodes S1, S2) which are

  # classified as (5) Experimental but are operationally used as Bti larvicide.
  query <- sprintf("
    SELECT DISTINCT t.matcode
    FROM mattype_list_targetdose t
    JOIN mattype_list m ON t.mattype = m.mattype
    WHERE m.active_ingredient ILIKE '%%%s%%'
      AND (m.physinv_list = '(1) Larvicide' OR t.mattype = 'Bti_VbacGS')
  ", ingredient)
  result <- dbGetQuery(con, query)
  if (is.null(result) || nrow(result) == 0) return(character(0))
  return(result$matcode)
}


#' Load dosage options for a given active ingredient
#'
#' @param con Database connection
#' @param ingredient Active ingredient filter (NULL or "all" = all ingredients)
#' @return Data frame with matcode, tdose, unit, area, active_ingredient, dosage_label
load_dosage_options <- function(con, ingredient = NULL) {
  where_clause <- "WHERE m.physinv_list = '(1) Larvicide'"
  if (!is.null(ingredient) && ingredient != "all") {
    where_clause <- sprintf("%s AND m.active_ingredient ILIKE '%%%s%%'", where_clause, ingredient)
  }
  query <- sprintf("
    SELECT DISTINCT t.matcode, t.tdose, t.unit, t.area, m.active_ingredient
    FROM mattype_list_targetdose t
    JOIN mattype_list m ON t.mattype = m.mattype
    %s
    ORDER BY m.active_ingredient, t.tdose
  ", where_clause)
  result <- dbGetQuery(con, query)
  if (is.null(result) || nrow(result) == 0) return(NULL)

  result$dosage_label <- paste(result$tdose, result$unit, "/", result$area)
  return(result)
}

