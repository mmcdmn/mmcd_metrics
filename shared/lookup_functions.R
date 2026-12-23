# =============================================================================
# Reference data lookups: facility, foreman, species, material, zone, treatment plan
# =============================================================================

if (!exists("get_db_connection", mode = "function")) {
  for (.lf_path in c("db_connection.R", "shared/db_connection.R", "../../shared/db_connection.R")) {
    if (file.exists(.lf_path)) { source(.lf_path); break }
  }
}

get_facility_lookup <- function() {
  # Check in-memory cache first (fastest)
  cached_mem <- get_memory_cached("facilities")
  if (!is.null(cached_mem)) {
    return(cached_mem)
  }
  
  # Check file cache
  cached <- get_cached_lookup("facilities")
  if (!is.null(cached)) {
    # Store in memory for next access
    set_memory_cached("facilities", cached)
    return(cached)
  }
  
  con <- get_db_connection()
  if (is.null(con)) return(data.frame())
  
  tryCatch({
    facilities <- dbGetQuery(con, "
      SELECT DISTINCT 
        abbrv as short_name,
        city as full_name
      FROM public.gis_facility
      WHERE abbrv NOT IN ('OT', 'MF', 'AW', 'RW', 'OW')
      ORDER BY abbrv
    ")
    
    safe_disconnect(con)
    
    # Cache in both memory and file
    set_memory_cached("facilities", facilities)
    set_cached_lookup("facilities", facilities)
    return(facilities)
    
  }, error = function(e) {
    warning(paste("Error loading facility lookup:", e$message))
    safe_disconnect(con)
    return(data.frame())
  })
}

# Get facility choices for selectInput widgets
get_facility_choices <- function(include_all = TRUE) {
  facilities <- get_facility_lookup()
  
  if (nrow(facilities) == 0) {
    return(c("All Facilities" = "all"))
  }
  
  choices <- setNames(facilities$short_name, facilities$full_name)
  
  if (include_all) {
    choices <- c("All Facilities" = "all", choices)
  }
  
  return(choices)
}

# Get foreman (FOS) choices for selectInput widgets
get_foreman_choices <- function(include_all = TRUE) {
  foremen <- get_foremen_lookup()
  
  if (nrow(foremen) == 0) {
    return(c("All FOS" = "all"))
  }
  
  # Create choices with shortname as value and "shortname (facility)" as display
  display_names <- paste0(foremen$shortname, " (", foremen$facility, ")")
  choices <- setNames(foremen$shortname, display_names)
  
  if (include_all) {
    choices <- c("All FOS" = "all", choices)
  }
  
  return(choices)
}

# Map facility short codes to full names for display
map_facility_names <- function(data, facility_col = "facility") {
  facilities <- get_facility_lookup()
  
  if (nrow(facilities) == 0 || !facility_col %in% names(data)) {
    return(data)
  }
  
  # Create a named vector for mapping
  facility_map <- setNames(facilities$full_name, facilities$short_name)
  
  # Map the facility names, keeping original if no mapping found
  data[[paste0(facility_col, "_display")]] <- ifelse(
    data[[facility_col]] %in% names(facility_map),
    facility_map[data[[facility_col]]],
    data[[facility_col]]
  )
  
  return(data)
}

# Priority lookup
get_priority_choices <- function(include_all = TRUE) {
  choices <- c("RED" = "RED", "YELLOW" = "YELLOW", "BLUE" = "BLUE", "GREEN" = "GREEN", "PURPLE" = "PURPLE")
  
  if (include_all) {
    choices <- c("All Priorities" = "all", choices)
  }
  
  return(choices)
}

# Get spring date thresholds from ACT4-P1 lookup table
# Get spring date thresholds from ACT4-P1 lookup table (CACHED - file-based)
get_spring_date_thresholds <- function() {
  # Return cached value if available
  cached <- get_cached_lookup("spring_thresholds")
  if (!is.null(cached)) {
    return(cached)
  }
  
  con <- get_db_connection()
  if (is.null(con)) return(data.frame())
  
  tryCatch({
    qry <- "
    SELECT EXTRACT(year FROM date_start) as year, date_start
    FROM public.lookup_threshold_larv
    WHERE description = 'ACT4-P1'
      AND EXTRACT(month FROM date_start) != 1
      AND EXTRACT(day FROM date_start) != 1
    ORDER BY year, date_start
    "
    
    result <- dbGetQuery(con, qry)
    safe_disconnect(con)
    
    if (nrow(result) > 0) {
      result$date_start <- as.Date(result$date_start)
    }
    
    # Cache the result to file
    set_cached_lookup("spring_thresholds", result)
    return(result)
    
  }, error = function(e) {
    warning(paste("Error in get_spring_date_thresholds:", e$message))
    safe_disconnect(con)
    return(data.frame())
  })
}

# Structure type lookup from database (CACHED - file-based)
get_structure_type_choices <- function(include_all = TRUE) {
  # Check cache first (for the base choices without "all")
  cached_choices <- get_cached_lookup("structure_types")
  
  if (is.null(cached_choices)) {
    con <- get_db_connection()
    if (is.null(con)) {
      # Fallback to hardcoded values if database connection fails
      cached_choices <- c("AP" = "AP", "CB" = "CB", "CG" = "CG", "CV" = "CV", "DR" = "DR", 
                   "PC" = "PC", "Pool" = "Pool", "PR" = "PR", "RG" = "RG", "RR" = "RR", 
                   "SP" = "SP", "SS" = "SS", "US" = "US", "W" = "W", "WO" = "WO", "XX" = "XX")
    } else {
      tryCatch({
        structure_types <- dbGetQuery(con, "
          SELECT DISTINCT 
            code,
            definition
          FROM public.lookup_cx_stype
          ORDER BY code ASC
        ")
        
        safe_disconnect(con)
        
        if (nrow(structure_types) > 0) {
          cached_choices <- setNames(structure_types$code, 
                             paste0(structure_types$definition, " (", structure_types$code, ")"))
        } else {
          cached_choices <- c("AP" = "AP", "CB" = "CB", "CG" = "CG", "CV" = "CV", "DR" = "DR", 
                       "PC" = "PC", "Pool" = "Pool", "PR" = "PR", "RG" = "RG", "RR" = "RR", 
                       "SP" = "SP", "SS" = "SS", "US" = "US", "W" = "W", "WO" = "WO", "XX" = "XX")
        }
        
      }, error = function(e) {
        warning(paste("Error loading structure types:", e$message))
        safe_disconnect(con)
        cached_choices <- c("AP" = "AP", "CB" = "CB", "CG" = "CG", "CV" = "CV", "DR" = "DR", 
                     "PC" = "PC", "Pool" = "Pool", "PR" = "PR", "RG" = "RG", "RR" = "RR", 
                     "SP" = "SP", "SS" = "SS", "US" = "US", "W" = "W", "WO" = "WO", "XX" = "XX")
      })
    }
    # Cache the result to file
    set_cached_lookup("structure_types", cached_choices)
  }
  
  if (include_all) {
    return(c("All Types" = "all", cached_choices))
  }
  
  return(cached_choices)
}

# Get material choices with optional filtering for prehatch or BTI materials
# filter_type: NULL (all materials), "prehatch" (prehatch=TRUE only), "bti" (BTI/Bs materials only)
get_material_choices <- function(include_all = TRUE, filter_type = NULL) {
  # Check in-memory cache first (keyed by filter_type)
  cache_key <- paste0("material_choices:", include_all, ":", filter_type %||% "all")
  cached_mem <- get_memory_cached(cache_key)
  if (!is.null(cached_mem)) return(cached_mem)
  
  con <- get_db_connection()
  if (is.null(con)) {
    if (is.null(filter_type)) {
      return(c("All Materials" = "all"))
    } else {
      return(character(0))
    }
  }
  
  tryCatch({
    # Build WHERE clause based on filter type
    where_clause <- "WHERE mattype IS NOT NULL"
    
    if (!is.null(filter_type)) {
      if (filter_type == "prehatch") {
        where_clause <- paste(where_clause, "AND prehatch = TRUE")
      } else if (filter_type == "bti") {
        where_clause <- paste(where_clause, "AND (mattype ILIKE '%bti%' OR mattype ILIKE '%bs%')")
      }
    }
    
    # Get matcode and enhanced material names from mattype_list_targetdose
    # Return matcode as value (for filtering) and enhanced name as label (for display)
    query <- sprintf("
      SELECT DISTINCT
        matcode,
        CASE 
          WHEN tdose IS NOT NULL AND unit IS NOT NULL AND area IS NOT NULL
          THEN CONCAT(mattype, ' ', tdose, ' ', unit, ' per ', area)
          ELSE mattype
        END AS enhanced_name
      FROM mattype_list_targetdose
      %s
      ORDER BY enhanced_name
    ", where_clause)
    
    materials <- dbGetQuery(con, query)
    
    safe_disconnect(con)
    
    if (nrow(materials) == 0) {
      if (is.null(filter_type) && include_all) {
        return(c("All Materials" = "all"))
      } else {
        return(character(0))
      }
    }
    
    # Create choices with enhanced names as labels and matcode as values
    choices <- setNames(materials$matcode, materials$enhanced_name)
    
    if (include_all && is.null(filter_type)) {
      choices <- c("All Materials" = "all", choices)
    }
    
    # Cache for future calls
    set_memory_cached(cache_key, choices)
    return(choices)
    
  }, error = function(e) {
    warning(paste("Error loading material choices:", e$message))
    safe_disconnect(con)
    if (is.null(filter_type) && include_all) {
      return(c("All Materials" = "all"))
    } else {
      return(character(0))
    }
  })
}

# Alias function for consistency with some apps
get_treatment_material_choices <- function(include_all = TRUE, filter_type = NULL) {
  return(get_material_choices(include_all = include_all, filter_type = filter_type))
}

# Get foremen (field supervisors) lookup table (CACHED - in-memory first, then file-based)
get_foremen_lookup <- function() {
  # Check in-memory cache first (fastest)
  cached_mem <- get_memory_cached("foremen")
  if (!is.null(cached_mem)) {
    return(cached_mem)
  }
  
  # Check file cache
  cached <- get_cached_lookup("foremen")
  if (!is.null(cached)) {
    # Store in memory for next access
    set_memory_cached("foremen", cached)
    return(cached)
  }
  
  con <- get_db_connection()
  if (is.null(con)) return(data.frame())
  
  tryCatch({
    foremen <- dbGetQuery(con, "
      SELECT 
        emp_num,
        shortname,
        facility
      FROM employee_list 
      WHERE emp_type = 'FieldSuper'
        AND active = true 
        AND facility IS NOT NULL
      ORDER BY facility, shortname
    ")
    
    safe_disconnect(con)
    
    # Cache in both memory and file
    set_memory_cached("foremen", foremen)
    set_cached_lookup("foremen", foremen)
    return(foremen)
    
  }, error = function(e) {
    warning(paste("Error loading foremen lookup:", e$message))
    safe_disconnect(con)
    return(data.frame())
  })
}
# =============================================================================
# OPTIMIZED VECTORIZED LOOKUP FUNCTIONS
# =============================================================================
# These functions replace slow sapply() loops with vectorized operations

#' Get foreman display names for a vector of emp_nums (vectorized)
#' 
#' @param emp_nums Vector of employee numbers
#' @param lookup Optional pre-loaded lookup table from get_foremen_lookup()
#' @param fallback_prefix Prefix for unknown foremen (default: "FOS #")
#' @return Vector of display names
#' @export
get_foreman_display_names <- function(emp_nums, lookup = NULL, fallback_prefix = "FOS #") {
  # Load lookup if not provided
  if (is.null(lookup)) {
    lookup <- get_foremen_lookup()
  }
  
  # Ensure emp_nums is character
  emp_nums <- trimws(as.character(emp_nums))
  
  # Create named vector for fast lookup
  name_map <- setNames(lookup$shortname, as.character(lookup$emp_num))
  
  # Vectorized lookup with fallback
  result <- name_map[emp_nums]
  missing <- is.na(result)
  result[missing] <- ifelse(
    is.na(emp_nums[missing]) | emp_nums[missing] == "",
    "No FOS assigned",
    paste0(fallback_prefix, emp_nums[missing])
  )
  
  unname(result)
}

#' Get facility display names for a vector of facility codes (vectorized)
#' 
#' @param facility_codes Vector of facility codes (e.g., "E", "N", "W")
#' @param lookup Optional pre-loaded lookup table from get_facility_lookup()
#' @return Vector of full facility names
#' @export
get_facility_display_names <- function(facility_codes, lookup = NULL) {
  # Load lookup if not provided
  if (is.null(lookup)) {
    lookup <- get_facility_lookup()
  }
  
  # Create named vector for fast lookup
  name_map <- setNames(lookup$full_name, lookup$short_name)
  
  # Vectorized lookup with fallback to code itself
  result <- name_map[facility_codes]
  result[is.na(result)] <- facility_codes[is.na(result)]
  
  unname(result)
}

# =============================================================================
# VIRUS TARGET CONFIGURATION
# =============================================================================

# Get virus target choices for surveillance applications
# These are the standardized virus targets used across MMCD mosquito testing
get_virus_target_choices <- function(include_all = FALSE) {
  choices <- c(
    "West Nile Virus" = "WNV",
    "La Crosse Encephalitis" = "LAC",
    "Eastern Equine Encephalitis" = "EEE"
  )
  
  if (include_all) {
    choices <- c("All Viruses" = "all", choices)
  }
  
  return(choices)
}

# Get virus target display names


# =============================================================================
# SPECIES LOOKUP FUNCTIONS
# =============================================================================
# Get species lookup table
# Get available zones with P1/P2 options
get_available_zones <- function(include_all = TRUE, include_combined = TRUE) {
  # Return clean zone options as specified
  result <- c(
    "P1",
    "P2", 
    "P1 + P2 Combined",
    "P1 and P2 Separate"
  )
  
  return(result)
}

# Get species lookup (CACHED - file-based)
get_species_lookup <- function() {
  # Return cached value if available
  cached <- get_cached_lookup("species")
  if (!is.null(cached)) {
    return(cached)
  }
  
  con <- get_db_connection()
  if (is.null(con)) return(data.frame())
  
  tryCatch({
    species_lookup <- dbGetQuery(con, "
      SELECT 
        sppcode,
        genus,
        species
      FROM lookup_specieslist 
      ORDER BY genus, species
    ")
    
    safe_disconnect(con)
    
    # Cache the result to file
    set_cached_lookup("species", species_lookup)
    return(species_lookup)
    
  }, error = function(e) {
    warning(paste("Error loading species lookup:", e$message))
    safe_disconnect(con)
    return(data.frame())
  })
}

#' Enhanced Species Name Mapping for SUCO Applications
#' 
#' This function provides enhanced species name mapping with flexible formatting options
#' specifically designed for SUCO surveillance applications. It builds on the existing
#' get_species_lookup() and get_species_code_map() functions to provide consistent
#' species name formatting across all visualizations.
#' 
#' @param format_style Character. Options: "full" (Genus species), "abbreviated" (Ae. albopictus), 
#'   "code_only" (spp code), "display" (smart formatting for UI)
#' @param include_code Logical. If TRUE, includes species code in parentheses
#' 
#' Usage:
#' ```r
#' # Get full scientific names
#' full_names <- get_enhanced_species_mapping(format_style = "full")
#' # "52" = "Aedes albopictus"
#' 
#' # Get abbreviated names for space-constrained displays
#' abbrev_names <- get_enhanced_species_mapping(format_style = "abbreviated")
#' # "52" = "Ae. albopictus"
#' 
#' # Get display names with codes for clarity
#' display_names <- get_enhanced_species_mapping(format_style = "display", include_code = TRUE)
#' # "52" = "Aedes albopictus (52)"
#' ```
#' 
#' Returns:
#'   Named vector where names are species codes and values are formatted species names
get_enhanced_species_mapping <- function(format_style = "display", include_code = FALSE) {
  species_lookup <- get_species_lookup()
  
  if (nrow(species_lookup) == 0) {
    return(character(0))
  }
  
  # Create mapping
  species_map <- character(0)
  
  for (i in 1:nrow(species_lookup)) {
    code <- as.character(species_lookup$sppcode[i])
    genus <- species_lookup$genus[i]
    species <- species_lookup$species[i]
    
    # Format based on style
    formatted_name <- switch(format_style,
      "full" = {
        if (!is.na(genus) && !is.na(species) && genus != "" && species != "") {
          paste(genus, species)
        } else if (!is.na(genus) && genus != "") {
          genus
        } else if (!is.na(species) && species != "") {
          species
        } else {
          paste0("Species ", code)
        }
      },
      "abbreviated" = {
        if (!is.na(genus) && !is.na(species) && genus != "" && species != "") {
          paste0(substr(genus, 1, 2), ". ", species)
        } else if (!is.na(genus) && genus != "") {
          genus
        } else if (!is.na(species) && species != "") {
          species
        } else {
          paste0("Species ", code)
        }
      },
      "code_only" = {
        code
      },
      "display" = {
        # Smart formatting: use full name for clarity
        if (!is.na(genus) && !is.na(species) && genus != "" && species != "") {
          paste(genus, species)
        } else if (!is.na(genus) && genus != "") {
          genus
        } else if (!is.na(species) && species != "") {
          species
        } else {
          paste0("Species ", code)
        }
      },
      # Default to display format
      {
        if (!is.na(genus) && !is.na(species) && genus != "" && species != "") {
          paste(genus, species)
        } else if (!is.na(genus) && genus != "") {
          genus
        } else if (!is.na(species) && species != "") {
          species
        } else {
          paste0("Species ", code)
        }
      }
    )
    
    # Add code if requested
    if (include_code && format_style != "code_only") {
      formatted_name <- paste0(formatted_name, " (", code, ")")
    }
    
    species_map[code] <- formatted_name
  }
  
  return(species_map)
}

#' Get Species Choices for Shiny Select Input
#' 
#' Returns a named vector of species codes suitable for use in Shiny selectInput/selectizeInput.
#' The names are formatted display names (e.g., "Aedes albopictus (52)") and values are species codes.
#' 
#' @param include_all Logical. If TRUE, includes "All" as the first option.
#' 
#' @return Named character vector where names are display names and values are species codes
#' 
#' @examples
#' choices <- get_species_choices()
#' # Returns: c("Aedes albopictus (52)" = "52", "Culex pipiens (5)" = "5", ...)
#' 
#' choices_with_all <- get_species_choices(include_all = TRUE)
#' # Returns: c("All Species" = "all", "Aedes albopictus (52)" = "52", ...)
get_species_choices <- function(include_all = TRUE) {
  # Get species mapping with display format and codes
  species_map <- get_enhanced_species_mapping(format_style = "display", include_code = TRUE)
  
  if (length(species_map) == 0) {
    warning("No species data available from database")
    return(if (include_all) c("All Species" = "all") else character(0))
  }
  
  # species_map is returned as: names=codes, values=display_names
  # We need to flip it for Shiny: names=display_names, values=codes
  choices <- setNames(names(species_map), species_map)
  
  # Sort alphabetically by display name
  choices <- choices[order(names(choices))]
  
  # Add "All" option if requested
  if (include_all) {
    choices <- c("All Species" = "all", choices)
  }
  
  return(choices)
}

# Internal helper function to generate visually distinct colors
# This function creates a set of unique colors that are visually distinct from each other
# Now supports theme-based color generation
# Parameters:
#   n: Number of colors to generate
#   theme: Color theme to use (default: getOption("mmcd.color.theme", "MMCD"))
get_treatment_plan_types <- function() {
  # Check in-memory cache first (static lookup, doesn't change)
  cached_mem <- get_memory_cached("treatment_plan_types")
  if (!is.null(cached_mem)) return(cached_mem)
  
  con <- get_db_connection()
  if (is.null(con)) {
    # Return default mapping if database is unavailable
    return(data.frame(
      plan_code = c("A", "D", "G", "N", "U"),
      plan_name = c("Air", "Drone", "Ground", "None", "Unknown"),
      description = c("Air treatment", "Drone treatment", "Ground treatment", "No treatment planned", "Unknown treatment type"),
      stringsAsFactors = FALSE
    ))
  }
  
  tryCatch({
    # Get distinct treatment plan types from the current treatments table
    plan_types <- dbGetQuery(con, "
      SELECT DISTINCT 
        airgrnd_plan as plan_code,
        CASE 
          WHEN airgrnd_plan = 'A' THEN 'Air'
          WHEN airgrnd_plan = 'D' THEN 'Drone' 
          WHEN airgrnd_plan = 'G' THEN 'Ground'
          WHEN airgrnd_plan = 'N' THEN 'None'
          WHEN airgrnd_plan = 'U' THEN 'Unknown'
          ELSE airgrnd_plan
        END as plan_name,
        CASE 
          WHEN airgrnd_plan = 'A' THEN 'Air treatment'
          WHEN airgrnd_plan = 'D' THEN 'Drone treatment' 
          WHEN airgrnd_plan = 'G' THEN 'Ground treatment'
          WHEN airgrnd_plan = 'N' THEN 'No treatment planned'
          WHEN airgrnd_plan = 'U' THEN 'Unknown treatment type'
          ELSE 'Other treatment type'
        END as description,
        CASE airgrnd_plan 
          WHEN 'A' THEN 1
          WHEN 'D' THEN 2
          WHEN 'G' THEN 3
          WHEN 'N' THEN 4
          WHEN 'U' THEN 5
          ELSE 6
        END as sort_order
      FROM public.dblarv_insptrt_current 
      WHERE airgrnd_plan IS NOT NULL
      ORDER BY sort_order
    ")
    
    safe_disconnect(con)
    set_memory_cached("treatment_plan_types", plan_types)
    return(plan_types)
    
  }, error = function(e) {
    warning(paste("Error loading treatment plan types:", e$message))
    safe_disconnect(con)
    
    # Return default mapping if query fails
    return(data.frame(
      plan_code = c("A", "D", "G", "N", "U"),
      plan_name = c("Air", "Drone", "Ground", "None", "Unknown"),
      description = c("Air treatment", "Drone treatment", "Ground treatment", "No treatment planned", "Unknown treatment type"),
      stringsAsFactors = FALSE
    ))
  })
}

#' Get Consistent Colors for Treatment Plan Types
#' 
#' This function generates and returns a consistent color mapping for treatment plan types.
#' Each plan type gets assigned a unique, visually distinct color that remains consistent 
#' across all visualizations.
#' 
#' Usage:
#' ```r
#' # Get colors for treatment plan types
#' plan_colors <- get_treatment_plan_colors()
#' 
#' # In ggplot2 using plan codes (A, D, G, N, U):
#' ggplot(data, aes(x = plan_type, y = acres, fill = airgrnd_plan)) +
#'   scale_fill_manual(values = plan_colors)
#' 
#' # In ggplot2 using plan names (Air, Drone, Ground, None, Unknown):
#' plan_name_colors <- get_treatment_plan_colors(use_names = TRUE)
#' ggplot(data, aes(x = plan_name, y = acres, fill = plan_name)) +
#'   scale_fill_manual(values = plan_name_colors)
#' ```
#' 
#' Parameters:
#'   use_names: If TRUE, returns colors mapped to plan names (Air, Drone, etc.)
#'              If FALSE (default), returns colors mapped to plan codes (A, D, etc.)
#'   theme: Color theme to use for generating additional colors (default: getOption("mmcd.color.theme", "MMCD"))
#' 
#' Returns:
#'   Named vector where names are either plan codes or plan names, and values are hex colors
get_treatment_plan_colors <- function(use_names = FALSE, theme = getOption("mmcd.color.theme", "MMCD")) {
  plan_types <- get_treatment_plan_types()
  if (nrow(plan_types) == 0) return(c())
  
  # Define specific colors for common treatment plan types for consistency
  predefined_colors <- c(
    "A" = "#E41A1C",    # Red for Air
    "D" = "#377EB8",    # Blue for Drone  
    "G" = "#4DAF4A",    # Green for Ground
    "N" = "#984EA3",    # Purple for None
    "U" = "#FF7F00"     # Orange for Unknown
  )
  
  # Start with predefined colors
  colors <- character(nrow(plan_types))
  names(colors) <- plan_types$plan_code
  
  # Assign predefined colors where available
  for (i in seq_len(nrow(plan_types))) {
    code <- plan_types$plan_code[i]
    if (code %in% names(predefined_colors)) {
      colors[code] <- predefined_colors[code]
    }
  }
  
  # For any codes not in predefined list, generate distinct colors
  missing_codes <- plan_types$plan_code[!plan_types$plan_code %in% names(predefined_colors)]
  if (length(missing_codes) > 0) {
    additional_colors <- generate_distinct_colors_internal(length(missing_codes), theme)
    names(additional_colors) <- missing_codes
    colors[missing_codes] <- additional_colors
  }
  
  # If use_names is TRUE, convert keys from codes to names
  if (use_names) {
    name_map <- setNames(plan_types$plan_name, plan_types$plan_code)
    names(colors) <- name_map[names(colors)]
  }
  
  return(colors)
}

#' Get Treatment Plan Choices for Select Inputs
