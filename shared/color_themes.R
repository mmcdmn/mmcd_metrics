# =============================================================================
# MMCD METRICS - COLOR THEME DEFINITIONS
# =============================================================================
# This file contains all color palette/theme definitions used across MMCD apps.
# Color palettes are designed for data visualization accessibility and clarity.
#
# Supported themes:
#   - MMCD (default): Custom MMCD palette
#   - IBM: IBM Design Language colors
#   - Wong: Color-blind friendly palette by Bang Wong
#   - Tol: Paul Tol's color schemes for scientific visualization
#   - Viridis: Perceptually uniform color maps
#   - ColorBrewer: Cynthia Brewer's cartography palettes
# =============================================================================

# =============================================================================
# CORE COLOR PALETTES
# =============================================================================

#' Get Base Color Palette for a Theme
#' 
#' Returns a set of base colors for the specified theme. These are the
#' foundational colors used to generate all other color schemes.
#' 
#' @param theme Character. One of: "MMCD", "IBM", "Wong", "Tol", "Viridis", "ColorBrewer"
#' @return Named list with color vectors for different purposes
get_theme_palette <- function(theme = "MMCD") {
  
  palettes <- list(
    
    # MMCD Default Theme (Current Implementation)
    MMCD = list(
      indicators = c(good = "#16a34a", warning = "#eab308", alert = "#dc2626"),
      surface = c(bg = "#0f172a", panel = "#1e293b", border = "#334155",
                  text = "#e2e8f0", text_muted = "#cbd5e1",
                  link = "#60a5fa", neutral = "#64748b",
                  faint = "#94a3b8", text_strong = "#f1f5f9"),
      primary = c("#1f77b4", "#ff7f0e", "#2ca02c", "#d62728", "#9467bd", 
                  "#8c564b", "#e377c2", "#7f7f7f", "#bcbd22", "#17becf"),
      facilities = c(
        E = "#1f77b4",   # East - Blue
        MO = "#ff7f0e",  # Main Office - Orange
        N = "#2ca02c",   # North - Green
        Sj = "#d62728",  # South Jordan - Red
        Sr = "#9467bd",  # South Rosemount - Purple
        Wm = "#8c564b",  # West Maple Grove - Brown
        Wp = "#e377c2"   # West Plymouth - Pink
      ),
      status = c(
        active = "#187018",         # Forest green for active/in-progress/treatment
        completed = "#4169E1",      # Royal blue for completed
        planned = "#fdb73e",        # Orange for planned/pending
        needs_action = "#FF4500",   # Red-orange for needs inspection
        in_lab = "#5841c0",         # Purple for lab processing
        needs_treatment = "#FF0000", # Pure red for needs treatment
        unknown = "#A9A9A9"         # Dark gray for unknown status
      ),
      sequential = c("#440154", "#482878", "#3E4A89", "#31688E", "#26828E", 
                     "#1F9E89", "#35B779", "#6DCD59", "#B4DE2C", "#FDE724"),  # viridis
      sequential_heat = c("#ffffcc", "#ffeda0", "#fed976", "#feb24c", "#fd8d3c",
                          "#fc4e2a", "#e31a1c", "#bd0026", "#800026"),  # YlOrRd
      diverging = c("#d73027", "#f46d43", "#fdae61", "#fee090", "#ffffbf",
                    "#e0f3f8", "#abd9e9", "#74add1", "#4575b4")
    ),
    
    # IBM Design Language Colors
    IBM = list(
      indicators = c(good = "#198038", warning = "#f1c21b", alert = "#fa4d56"),
      surface = c(bg = "#161616", panel = "#262626", border = "#393939",
                  text = "#f4f4f4", text_muted = "#c6c6c6",
                  link = "#78a9ff", neutral = "#6f6f6f",
                  faint = "#a8a8a8", text_strong = "#ffffff"),
      sequential_heat = c("#fcf4d6", "#fddc69", "#f1c21b", "#ff832b", "#fa4d56",
                          "#da1e28", "#a2191f", "#750e13", "#520408"),
      primary = c("#0f62fe", "#ff7eb6", "#42be65", "#fa4d56", "#8a3ffc",
                  "#33b1ff", "#d12771", "#198038", "#ba4e00", "#8a3800"),
      facilities = c(
        E = "#0f62fe",   # East - IBM Blue 60
        MO = "#ff7eb6",  # Main Office - Magenta 40
        N = "#42be65",   # North - Green 50
        Sj = "#fa4d56",  # South Jordan - Red 50
        Sr = "#8a3ffc",  # South Rosemount - Purple 60
        Wm = "#d12771",  # West Maple Grove - Magenta 70
        Wp = "#6f6f6f"   # West Plymouth - Gray 60
      ),
      status = c(
        active = "#0f62fe",        # Blue 60 for active treatment
        completed = "#42be65",     # Green 50 for completed/inspected
        planned = "#878d96",       # Gray 50 for planned
        needs_action = "#f1c21b",  # Yellow 30 for needs action
        in_lab = "#8a3ffc",        # Purple 60 for lab/needs ID
        needs_treatment = "#fa4d56", # Red 50 for needs treatment
        unknown = "#a8a8a8"        # Gray for unknown
      ),
      sequential = c("#edf5ff", "#d0e2ff", "#a6c8ff", "#78a9ff", "#4589ff",
                     "#0f62fe", "#0043ce", "#002d9c", "#001d6c"),
      diverging = c("#da1e28", "#fa4d56", "#ff8389", "#ffb3b8", "#ffd7d9",
                    "#d0e2ff", "#a6c8ff", "#78a9ff", "#4589ff")
    ),
    
    # Wong Color-Blind Friendly Palette
    # Reference: Bang Wong (2011) Nature Methods
    # Note: Original palette includes black, but we avoid it for facilities where possible
    Wong = list(
      indicators = c(good = "#009E73", warning = "#E69F00", alert = "#D55E00"),
      surface = c(bg = "#11212B", panel = "#1B3140", border = "#2A4A5E",
                  text = "#EAF4F8", text_muted = "#B8D4E0",
                  link = "#56B4E9", neutral = "#5A7A8A",
                  faint = "#8FB0C0", text_strong = "#FFFFFF"),
      sequential_heat = c("#FFF7D6", "#F7E08A", "#F0E442", "#F5C242", "#E69F00",
                          "#E07B26", "#D55E00", "#A84700", "#7A3300"),
      primary = c("#E69F00", "#56B4E9", "#009E73", "#F0E442",
                  "#0072B2", "#D55E00", "#CC79A7", "#000000"),
      facilities = c(
        E = "#0072B2",   # East - Blue
        MO = "#E69F00",  # Main Office - Orange
        N = "#009E73",   # North - Bluish Green
        Sj = "#D55E00",  # South Jordan - Vermillion (red-orange)
        Sr = "#CC79A7",  # South Rosemount - Reddish Purple
        Wm = "#56B4E9",  # West Maple Grove - Sky Blue
        Wp = "#F0E442"   # West Plymouth - Yellow
      ),
      status = c(
        active = "#0072B2",        # Blue for active treatment
        completed = "#009E73",     # Bluish Green for completed/inspected
        planned = "#CC79A7",       # Reddish Purple for planned
        needs_action = "#D55E00",  # Vermillion for needs action
        in_lab = "#E69F00",        # Orange for lab/needs ID
        needs_treatment = "#D55E00", # Vermillion for needs treatment
        unknown = "#999999"        # Gray for unknown
      ),
      sequential = c("#E8F4F8", "#C9E5F0", "#A2D4E8", "#7AC3E0", "#56B4E9",
                     "#3A9FD5", "#2685BF", "#1A6AA3", "#0072B2"),
      diverging = c("#D55E00", "#E07B26", "#EB984D", "#F5B574", "#FFD29B",
                    "#C9E5F0", "#A2D4E8", "#7AC3E0", "#0072B2")
    ),
    
    # Tol's Color Schemes
    Tol = list(
      indicators = c(good = "#117733", warning = "#DDCC77", alert = "#CC6677"),
      surface = c(bg = "#1A1526", panel = "#2A2338", border = "#3E3450",
                  text = "#EDE8F5", text_muted = "#C9BFDC",
                  link = "#88CCEE", neutral = "#6E6288",
                  faint = "#A99CC4", text_strong = "#FFFFFF"),
      sequential_heat = c("#FFFFE5", "#F7F0B9", "#DDCC77", "#E0B769", "#CC9944",
                          "#CC6677", "#AA4455", "#882255", "#661133"),
      primary = c("#332288", "#88CCEE", "#44AA99", "#117733", "#999933",
                  "#DDCC77", "#CC6677", "#882255", "#AA4499"),
      facilities = c(
        E = "#332288",   # East - Indigo
        MO = "#DDCC77",  # Main Office - Sand
        N = "#44AA99",   # North - Teal
        Sj = "#CC6677",  # South Jordan - Rose
        Sr = "#AA4499",  # South Rosemount - Purple
        Wm = "#882255",  # West Maple Grove - Wine
        Wp = "#88CCEE"   # West Plymouth - Cyan
      ),
      status = c(
        active = "#332288",        # Indigo for active treatment
        completed = "#117733",     # Green for completed/inspected
        planned = "#999933",       # Olive for planned
        needs_action = "#CC6677",  # Rose for needs action
        in_lab = "#88CCEE",        # Cyan for lab/needs ID
        needs_treatment = "#CC6677", # Rose for needs treatment
        unknown = "#BBBBBB"        # Gray for unknown
      ),
      sequential = c("#FFFFE5", "#F7FCB9", "#D9F0A3", "#ADDD8E", "#78C679",
                     "#41AB5D", "#238443", "#006837", "#004529"),
      diverging = c("#8E0152", "#C51B7D", "#DE77AE", "#F1B6DA", "#FDE0EF",
                    "#E6F5D0", "#B8E186", "#7FBC41", "#4D9221")
    ),
    
    # Viridis - Perceptually Uniform Sequential
    Viridis = list(
      indicators = c(good = "#35B779", warning = "#FDE724", alert = "#440154"),
      surface = c(bg = "#12122B", panel = "#1E2140", border = "#31385A",
                  text = "#E8EAF6", text_muted = "#C2C8E0",
                  link = "#6DCD59", neutral = "#4A5578",
                  faint = "#8892B8", text_strong = "#FFFFFF"),
      sequential_heat = c("#FDE724", "#B4DE2C", "#6DCD59", "#35B779", "#1F9E89",
                          "#26828E", "#31688E", "#482878", "#440154"),
      primary = c("#440154", "#482878", "#3E4A89", "#31688E", "#26828E",
                  "#1F9E89", "#35B779", "#6DCD59", "#B4DE2C", "#FDE724"),
      facilities = c(
        E = "#3E4A89",   # East - Purple-Blue
        MO = "#FDE724",  # Main Office - Yellow
        N = "#35B779",   # North - Green
        Sj = "#B4DE2C",  # South Jordan - Yellow-Green
        Sr = "#440154",  # South Rosemount - Purple
        Wm = "#26828E",  # West Maple Grove - Teal
        Wp = "#6DCD59"   # West Plymouth - Light Green
      ),
      status = c(
        active = "#26828E",        # Teal for active treatment
        completed = "#35B779",     # Green for completed/inspected
        planned = "#31688E",       # Blue for planned
        needs_action = "#FDE724",  # Yellow for needs action
        in_lab = "#6DCD59",        # Light Green for lab/needs ID
        needs_treatment = "#440154", # Purple for needs treatment
        unknown = "#AAAAAA"        # Gray for unknown
      ),
      sequential = c("#440154", "#482878", "#3E4A89", "#31688E", "#26828E",
                     "#1F9E89", "#35B779", "#6DCD59", "#B4DE2C", "#FDE724"),
      diverging = c("#440154", "#482878", "#3E4A89", "#31688E", "#FFFFBF",
                    "#C7E9B4", "#7FBC41", "#35B779", "#1F9E89")
    ),
    
    # ColorBrewer - Set1 (Qualitative) with Extensions
    ColorBrewer = list(
      indicators = c(good = "#4DAF4A", warning = "#FF7F00", alert = "#E41A1C"),
      surface = c(bg = "#1A1A1A", panel = "#2B2B2B", border = "#404040",
                  text = "#F0F0F0", text_muted = "#C8C8C8",
                  link = "#4B94D6", neutral = "#6B6B6B",
                  faint = "#A0A0A0", text_strong = "#FFFFFF"),
      sequential_heat = c("#ffffcc", "#ffeda0", "#fed976", "#feb24c", "#fd8d3c",
                          "#fc4e2a", "#e31a1c", "#bd0026", "#800026"),
      primary = c("#E41A1C", "#377EB8", "#4DAF4A", "#984EA3", "#FF7F00",
                  "#FFFF33", "#A65628", "#F781BF", "#999999"),
      facilities = c(
        E = "#377EB8",   # East - Blue
        MO = "#FF7F00",  # Main Office - Orange
        N = "#4DAF4A",   # North - Green
        Sj = "#E41A1C",  # South Jordan - Red
        Sr = "#984EA3",  # South Rosemount - Purple
        Wm = "#A65628",  # West Maple Grove - Brown
        Wp = "#F781BF"   # West Plymouth - Pink
      ),
      status = c(
        active = "#377EB8",        # Blue for active treatment
        completed = "#4DAF4A",     # Green for completed/inspected
        planned = "#999999",       # Gray for planned
        needs_action = "#FFFF33",  # Yellow for needs action
        in_lab = "#984EA3",        # Purple for lab/needs ID
        needs_treatment = "#E41A1C", # Red for needs treatment
        unknown = "#969696"        # Gray for unknown
      ),
      sequential = c("#FFF7EC", "#FEE8C8", "#FDD49E", "#FDBB84", "#FC8D59",
                     "#EF6548", "#D7301F", "#B30000", "#7F0000"),
      diverging = c("#D73027", "#F46D43", "#FDAE61", "#FEE08B", "#FFFFBF",
                    "#D9EF8B", "#A6D96A", "#66BD63", "#1A9850")
    )
  )
  
  # Validate theme
  if (!theme %in% names(palettes)) {
    warning(sprintf("Theme '%s' not found. Using 'MMCD' default.", theme))
    theme <- "MMCD"
  }
  
  return(palettes[[theme]])
}

#' Get Theme Names
#' 
#' Returns a list of all available theme names
#' 
#' @return Character vector of theme names
get_available_themes <- function() {
  return(c("MMCD", "IBM", "Wong", "Tol", "Viridis", "ColorBrewer"))
}

#' Get Theme Description
#' 
#' Returns a description of each theme
#' 
#' @param theme Character. Theme name
#' @return Character string with theme description
get_theme_description <- function(theme) {
  descriptions <- list(
    MMCD = "MMCD default color scheme - balanced and familiar",
    IBM = "IBM Design Language - modern and professional",
    Wong = "Color-blind friendly palette - maximum accessibility (8 colors)",
    Tol = "Paul Tol's scientific palette - clear and distinct",
    Viridis = "Perceptually uniform - excellent for continuous data",
    ColorBrewer = "Cartography-inspired - proven for data visualization"
  )
  
  return(descriptions[[theme]] %||% "No description available")
}

#' Labeled theme choices for a selectInput
#'
#' Returns a named character vector suitable for `selectInput(choices = ...)`,
#' built from get_available_themes() so a newly added theme shows up in every
#' app's picker automatically. Previously all 14 pickers hardcoded their own
#' list, which is how the overview ended up silently missing ColorBrewer.
#'
#' @return Named character vector (label -> theme name)
get_theme_choices <- function() {
  themes <- get_available_themes()
  labels <- c(
    MMCD        = "MMCD (Default)",
    IBM         = "IBM Design",
    Wong        = "Color-Blind Friendly",
    Tol         = "Scientific (Color Blind Safe)",
    Viridis     = "Viridis",
    ColorBrewer = "ColorBrewer"
  )
  # Unlabeled themes fall back to their own name rather than dropping out.
  display <- ifelse(themes %in% names(labels), labels[themes], themes)
  stats::setNames(themes, display)
}

#' Generate Distinct Colors with Theme Support
#' 
#' Generates N distinct colors using the specified theme's color palette
#' 
#' @param n Integer. Number of colors to generate
#' @param theme Character. Theme name
#' @return Character vector of hex colors
generate_distinct_colors <- function(n, theme = "MMCD") {
  if (n <= 0) return(character(0))
  
  # Get theme palette
  palette <- get_theme_palette(theme)
  
  # If we need fewer colors than available in primary palette, use those
  if (n <= length(palette$primary)) {
    return(palette$primary[1:n])
  }
  
  # For more colors, use HSV space interpolation based on theme's primary colors
  # Extract hue, saturation, value from theme's first color
  base_rgb <- col2rgb(palette$primary[1]) / 255
  base_hsv <- rgb2hsv(base_rgb[1], base_rgb[2], base_rgb[3])
  
  # Generate evenly spaced hues
  hues <- seq(0, 1, length.out = n + 1)[1:n]
  
  # Use theme-appropriate saturation and value
  colors <- sapply(hues, function(h) {
    hsv(h = h, s = base_hsv[2], v = base_hsv[3])
  })
  
  return(colors)
}

#' Get Consistent Historical Comparison Colors
#' 
#' Returns standardized colors for historical comparison charts (5-Year Avg vs Current Year)
#' 
#' @param theme Character. Theme name (default "MMCD")
#' @return Named list with colors for "5-Year Avg" and current year
get_historical_comparison_colors <- function(theme = "MMCD") {
  palette <- get_theme_palette(theme)
  
  # Use consistent colors across all historical comparison charts
  # Blue for 5-Year Average, Active (green) for Current Year
  status <- get_theme_palette(theme)$status
  colors <- list(
    "5-Year Avg" = palette$primary[1],  # Blue
    "current_year" = unname(status["active"])  # Same as active treatment color
  )
  
  return(colors)
}

#' Convert a hex color to an rgba() CSS/plotly string
#'
#' @param hex Hex color (e.g. "#dc2626")
#' @param alpha Opacity 0-1
#' @return "rgba(r,g,b,alpha)" string
hex_to_rgba <- function(hex, alpha = 1) {
  if (is.null(hex) || length(hex) != 1 || is.na(hex) || !nzchar(hex)) {
    hex <- "#dc2626"
  }
  v <- tryCatch(col2rgb(hex)[, 1], error = function(e) c(220, 38, 38))
  sprintf("rgba(%d,%d,%d,%s)", v[1], v[2], v[3], format(alpha, trim = TRUE))
}

#' Pick a readable foreground color for a given background
#'
#' Value boxes paint text directly onto a metric/indicator color. Most of those
#' are dark enough for white text, but some are not — Viridis `warning`
#' (#FDE724) and Wong `#F0E442` are near-yellow and render white text unreadable.
#' Chooses via WCAG relative luminance rather than a hardcoded "#ffffff".
#'
#' @param bg_color Hex background color
#' @param dark Foreground to use on light backgrounds
#' @param light Foreground to use on dark backgrounds
#' @return Hex color string
contrast_text_color <- function(bg_color, dark = "#1a1a1a", light = "#ffffff") {
  if (is.null(bg_color) || length(bg_color) != 1 ||
      is.na(bg_color) || !nzchar(bg_color)) {
    return(light)
  }
  rgb_vals <- tryCatch(col2rgb(bg_color)[, 1] / 255, error = function(e) NULL)
  if (is.null(rgb_vals)) return(light)

  # WCAG 2.x relative luminance
  relative_luminance <- function(rgb01) {
    lin <- ifelse(rgb01 <= 0.03928, rgb01 / 12.92, ((rgb01 + 0.055) / 1.055) ^ 2.4)
    sum(c(0.2126, 0.7152, 0.0722) * lin)
  }
  luminance <- relative_luminance(rgb_vals)

  # Compare the two candidates instead of splitting on a luminance threshold:
  # a mid-tone background (e.g. #3c8dbc) sits below any sensible threshold yet
  # gives white only 3.67:1, where near-black reaches 5.68:1.
  contrast_with <- function(fg) {
    fg_rgb <- tryCatch(col2rgb(fg)[, 1] / 255, error = function(e) NULL)
    if (is.null(fg_rgb)) return(0)
    pair <- sort(c(relative_luminance(fg_rgb), luminance), decreasing = TRUE)
    (pair[1] + 0.05) / (pair[2] + 0.05)
  }

  if (contrast_with(dark) >= contrast_with(light)) dark else light
}

# NULL coalescing operator
`%||%` <- function(a, b) if (is.null(a)) b else a

# =============================================================================
# SHARED GGPLOT THEME
# =============================================================================

mmcd_theme <- function(title_size = 18, axis_title_size = 14, axis_text_size = 13,
                       legend_text_size = 14, legend_position = "bottom") {
  theme_minimal() +
    theme(
      plot.title    = element_text(face = "bold", size = title_size),
      axis.title    = element_text(face = "bold", size = axis_title_size),
      axis.text     = element_text(size = axis_text_size),
      legend.title  = element_blank(),
      legend.text   = element_text(size = legend_text_size),
      legend.position = legend_position
    )
}

# =============================================================================
# EXPORT NOTE
# =============================================================================
# This file is sourced by db_helpers.R
# All functions are available to apps that source db_helpers.R

# =============================================================================
# COLOR FUNCTIONS (moved from db_helpers.R)
# =============================================================================

generate_distinct_colors_internal <- function(n, theme = getOption("mmcd.color.theme", "MMCD")) {
  if (n <= 0) return(character(0))
  
  # Try to use theme-based colors if color_themes.R is loaded
  if (exists("generate_distinct_colors", mode = "function", inherits = TRUE)) {
    tryCatch({
      return(generate_distinct_colors(n, theme))
    }, error = function(e) {
      # Fall through to default generation
    })
  }
  
  # Fallback to HSV generation if theme system not available
  hues <- seq(0, 1, length.out = n + 1)[1:n]
  colors <- sapply(hues, function(h) {
    hsv(h = h, s = 0.8, v = 0.9)
  })
  
  return(colors)
}

#' Get Consistent Facility Colors
#' 
#' This function generates and returns a consistent color mapping for facilities.
#' Each facility gets assigned a unique color that remains consistent across all visualizations.
#' 
#' @param alpha_zones Optional. Vector of zone identifiers (e.g., c("1", "2")) to apply 
#'   alpha transparency for zone differentiation. P1 zones get full opacity (1.0), 
#'   P2 zones get reduced opacity (0.6). If NULL, returns standard colors.
#' @param combined_groups Optional. Vector of combined group names (e.g., "AP (P1)", "NM (P2)")
#'   to extract base facility names from for color mapping. Used with alpha_zones.
#' @param theme Character. Color theme to use (default: getOption("mmcd.color.theme", "MMCD"))
#' 
#' Usage:
#' ```r
#' # Standard facility colors:
#' facility_colors <- get_facility_base_colors()
#' ggplot(data, aes(x = x, y = y, color = facility)) +
#'   scale_color_manual(values = facility_colors)
#'
#' # Zone-aware colors with alpha:
#' zone_colors <- get_facility_base_colors(
#'   alpha_zones = c("1", "2"), 
#'   combined_groups = unique(data$combined_group)
#' )
#' ggplot(data, aes(x = x, y = y, color = combined_group, alpha = zone_factor)) +
#'   scale_color_manual(values = zone_colors$colors) +
#'   scale_alpha_manual(values = zone_colors$alpha_values)
#' ```
#' 
#' Returns:
#'   If alpha_zones is NULL: Named vector where names are facility short names and values are hex colors.
#'   If alpha_zones provided: List with $colors (named vector) and $alpha_values (named vector for zones).
# Build a stable in-memory cache key for a colour mapping. Arguments are
# small (a theme name plus optional zone/group vectors), so pasting them is
# cheaper and more legible than hashing.
.color_cache_key <- function(cache_id, alpha_zones, combined_groups, theme) {
  paste0("color:", cache_id, ":", theme,
         ":az=", paste(as.character(alpha_zones), collapse = "|"),
         ":cg=", paste(as.character(combined_groups), collapse = "|"))
}

get_facility_base_colors <- function(alpha_zones = NULL, combined_groups = NULL, theme = getOption("mmcd.color.theme", "MMCD")) {
  # In-process memory cache. This used to go to Redis (7-day TTL), but the
  # work being cached is a small local lookup over ~7 facilities - a network
  # round trip plus serialize/unserialize cost more than recomputing it.
  key <- .color_cache_key("facility_base_colors", alpha_zones, combined_groups, theme)
  cached <- get_memory_cached(key)
  if (!is.null(cached)) return(cached)

  result <- .get_facility_base_colors_uncached(alpha_zones, combined_groups, theme)
  if (!is.null(result)) set_memory_cached(key, result)
  result
}


#' Internal uncached implementation
.get_facility_base_colors_uncached <- function(alpha_zones = NULL, combined_groups = NULL, theme = getOption("mmcd.color.theme", "MMCD")) {
  facilities <- get_facility_lookup()
  if (nrow(facilities) == 0) return(c())
  
  # Try to use theme-specific facility colors
  if (exists("get_theme_palette", mode = "function", inherits = TRUE)) {
    tryCatch({
      palette <- get_theme_palette(theme)
      if (!is.null(palette$facilities) && all(facilities$short_name %in% names(palette$facilities))) {
        colors <- palette$facilities[facilities$short_name]
        result <- setNames(as.character(colors), facilities$short_name)
        
        # Handle zone differentiation if requested
        if (!is.null(alpha_zones) && length(alpha_zones) > 1 && !is.null(combined_groups)) {
          combined_colors <- character(0)
          for (combined_name in combined_groups) {
            base_name <- gsub("\\\\s*\\\\([^)]+\\\\)$", "", combined_name)
            base_name <- trimws(base_name)
            if (base_name %in% names(result)) {
              combined_colors[combined_name] <- result[base_name]
            }
          }
          return(list(
            colors = combined_colors,
            alpha_values = c("1" = 1.0, "2" = 0.6)
          ))
        }
        
        return(result)
      }
    }, error = function(e) {
      # Fall through to default generation
    })
  }
  
  # Fallback: Generate one color per facility
  colors <- generate_distinct_colors_internal(nrow(facilities), theme)
  
  # Map colors to facility short names
  result <- setNames(colors, facilities$short_name)
  
  # Handle zone differentiation if requested
  if (!is.null(alpha_zones) && length(alpha_zones) > 1 && !is.null(combined_groups)) {
    # Extract base names from combined groups and map to colors
    combined_colors <- character(0)
    for (combined_name in combined_groups) {
      base_name <- gsub("\\s*\\([^)]+\\)$", "", combined_name)
      base_name <- trimws(base_name)
      if (base_name %in% names(result)) {
        combined_colors[combined_name] <- result[base_name]
      }
    }
    
    # Return zone-aware result
    return(list(
      colors = combined_colors,
      alpha_values = c("1" = 1.0, "2" = 0.6)
    ))
  }
  
  return(result)
}

#' Get Consistent Foreman Colors Based on Facility
#' 
#' This function generates and returns a color mapping for foremen where each foreman's
#' color is a variation of their facility's base color. This ensures that foremen from
#' the same facility have similar but distinguishable colors.
#' 
#' @param alpha_zones Optional. Vector of zone identifiers (e.g., c("1", "2")) to apply 
#'   alpha transparency for zone differentiation. P1 zones get full opacity (1.0), 
#'   P2 zones get reduced opacity (0.6). If NULL, returns standard colors.
#' @param combined_groups Optional. Vector of combined group names (e.g., "John S. (P1)", "Jane D. (P2)")
#'   to extract base foreman names from for color mapping. Used with alpha_zones.
#' 
#' Important Notes:
#' 1. The foreman colors are based on employee numbers (e.g., "7002", "8203")
#' 2. You must use get_foremen_lookup() to map between employee numbers and names
#' 
#' Usage:
#' ```r
#' # Standard foreman colors:
#' foreman_colors <- get_foreman_colors()
#' foremen_lookup <- get_foremen_lookup()
#' emp_colors <- setNames(foreman_colors[foremen_lookup$shortname], foremen_lookup$emp_num)
#' ggplot(data, aes(x = x, y = y, color = foreman)) +
#'   scale_color_manual(values = emp_colors)
#' 
#' # Zone-aware colors:
#' zone_colors <- get_foreman_colors(
#'   alpha_zones = c("1", "2"), 
#'   combined_groups = unique(data$combined_group)
#' )
#' ggplot(data, aes(x = x, y = y, color = combined_group, alpha = zone_factor)) +
#'   scale_color_manual(values = zone_colors$colors) +
#'   scale_alpha_manual(values = zone_colors$alpha_values)
#' ```
#' 
#' Returns:
#'   If alpha_zones is NULL: Named vector where names are foreman shortnames and values are hex colors.
#'   If alpha_zones provided: List with $colors (named vector) and $alpha_values (named vector for zones).
get_foreman_colors <- function(alpha_zones = NULL, combined_groups = NULL, theme = getOption("mmcd.color.theme", "MMCD")) {
  # In-process memory cache. This used to go to Redis (7-day TTL), but the
  # work being cached is a small local lookup over ~7 facilities - a network
  # round trip plus serialize/unserialize cost more than recomputing it.
  key <- .color_cache_key("foreman_colors", alpha_zones, combined_groups, theme)
  cached <- get_memory_cached(key)
  if (!is.null(cached)) return(cached)

  result <- .get_foreman_colors_uncached(alpha_zones, combined_groups, theme)
  if (!is.null(result)) set_memory_cached(key, result)
  result
}


#' Internal uncached implementation
.get_foreman_colors_uncached <- function(alpha_zones = NULL, combined_groups = NULL, theme = getOption("mmcd.color.theme", "MMCD")) {
  foremen <- get_foremen_lookup()
  if (nrow(foremen) == 0) return(c())
  
  facility_colors <- get_facility_base_colors(theme = theme)
  foreman_colors <- character(nrow(foremen))
  
  # For each facility
  for (facility in unique(foremen$facility)) {
    # Get foremen for this facility
    facility_foremen <- foremen[foremen$facility == facility, ]
    n_foremen <- nrow(facility_foremen)
    
    # Get base color for facility
    base_color <- facility_colors[facility]
    if (is.na(base_color)) next
    
    # Convert base color to HSV for manipulation
    rgb_base <- col2rgb(base_color) / 255
    hsv_base <- rgb2hsv(rgb_base[1], rgb_base[2], rgb_base[3])
    
    # Generate variations of the base color using enhanced logic
    if (n_foremen == 1) {
      # Single foreman gets the facility base color
      foreman_colors[foremen$shortname == facility_foremen$shortname] <- base_color
    } else {
      # Sort foremen by shortname for consistent ordering
      facility_foremen <- facility_foremen[order(facility_foremen$shortname), ]
      base_hue <- hsv_base[1]
      
      # Use a smaller hue range for better facility color grouping
      hue_range <- 0.08  # ±8% variation around facility color
      
      # Create distinct but related colors for foremen in this facility
      for (i in seq_len(n_foremen)) {
        foreman_name <- facility_foremen$shortname[i]
        
        # Calculate hue offset based on position
        if (n_foremen == 2) {
          # For 2 foremen: one slightly lighter, one slightly darker
          hue_offset <- ifelse(i == 1, -hue_range/2, hue_range/2)
        } else {
          # For 3+ foremen: spread across the hue range
          hue_offset <- -hue_range + (2 * hue_range * (i - 1) / (n_foremen - 1))
        }
        
        # Calculate foreman hue (keep within facility color family)
        foreman_hue <- (base_hue + hue_offset) %% 1
        
        # Vary saturation and brightness more distinctly
        if (n_foremen <= 3) {
          # For small groups, use more pronounced saturation/value differences
          saturation <- 0.6 + (0.35 * (i - 1) / max(1, n_foremen - 1))  # 0.6 to 0.95
          value <- 0.65 + (0.3 * (i - 1) / max(1, n_foremen - 1))       # 0.65 to 0.95
        } else {
          # For larger groups, use smaller but still distinct differences
          saturation <- 0.65 + (0.3 * (i - 1) / max(1, n_foremen - 1))  # 0.65 to 0.95
          value <- 0.7 + (0.25 * (i - 1) / max(1, n_foremen - 1))       # 0.7 to 0.95
        }
        
        # Assign the color for this foreman
        foreman_idx <- which(foremen$shortname == foreman_name)
        foreman_colors[foreman_idx] <- hsv(h = foreman_hue, s = saturation, v = value)
      }
    }
  }
  
  # Create named vector
  names(foreman_colors) <- foremen$shortname
  
  # Handle zone differentiation if requested
  if (!is.null(alpha_zones) && length(alpha_zones) > 1 && !is.null(combined_groups)) {
    # Extract base names from combined groups and map to colors
    combined_colors <- character(0)
    for (combined_name in combined_groups) {
      base_name <- gsub("\\s*\\([^)]+\\)$", "", combined_name)
      base_name <- trimws(base_name)
      if (base_name %in% names(foreman_colors)) {
        combined_colors[combined_name] <- foreman_colors[base_name]
      }
    }
    
    # Return zone-aware result
    return(list(
      colors = combined_colors,
      alpha_values = c("1" = 1.0, "2" = 0.6)
    ))
  }
  
  return(foreman_colors)
}

# Get theme-aware foreman colors based on facility colors
# This version accepts a theme parameter and generates foreman colors as variations
# of their facility's base color from the specified theme
# Alias for backwards compatibility - get_themed_foreman_colors is the same as get_foreman_colors
# Both generate theme-aware foreman colors based on facility colors
get_themed_foreman_colors <- function(theme = getOption("mmcd.color.theme", "MMCD")) {
  # Simply call get_foreman_colors with theme support (no zone handling)
  return(get_foreman_colors(alpha_zones = NULL, combined_groups = NULL, theme = theme))
}

# Common date range options




# Core status colors - single source of truth for all status indicators
# Now supports theme-based colors
get_status_colors <- function(theme = getOption("mmcd.color.theme", "MMCD")) {
  # Default MMCD colors
  default_colors <- c(
    "active" = "#187018",      # forest green for active/in-progress/treatment
    "completed" = "#4169E1",   # Royal blue for completed
    "planned" = "#fdb73e",     # Orange for planned/pending
    "needs_action" = "#FF4500", # Red-orange for needs inspection
    "in_lab" = "#5841c0",        # Purple for lab processing
    "needs_treatment" = "#FF0000", # Pure red for needs treatment
    "unknown" = "#A9A9A9"      # Dark gray for unknown status
  )
  
  # If the theme system is unavailable, fall back to the baked-in MMCD copy.
  if (!exists("get_theme_palette", mode = "function", inherits = TRUE)) {
    return(default_colors)
  }
  
  # Read status colors from the palette for EVERY theme, MMCD included.
  # Previously MMCD short-circuited to default_colors above, which made the
  # hardcoded block a second source of truth for colors that also live in
  # color_themes.R. They agreed, but nothing kept them in sync.
  tryCatch({
    palette <- get_theme_palette(theme)
    if (!is.null(palette$status)) {
      # All themes now have the required keys directly
      return(palette$status)
    }
  }, error = function(e) {
    warning(paste("Error getting theme palette:", e$message))
  })
  
  # Final fallback to default MMCD colors
  return(default_colors)
}

# Resolve good/warning/alert indicator colors for value boxes and status chips.
#
# Precedence: theme palette `indicators` -> optional global override from
# config/app_config.yaml `thresholds.colors` -> hardcoded MMCD literals.
#
# The config override is intentionally LAST so that setting thresholds.colors
# pins one set of status colors across every theme. It is commented out in
# app_config.yaml by default; if it is populated, themes stop affecting these
# three colors entirely (that is the documented purpose of the key).
#
# Lives here rather than in config.R because this file already sources
# color_themes.R; config.R does not, and adding that edge would make the
# config loader depend on the theme system.
get_indicator_colors <- function(theme = getOption("mmcd.color.theme", "MMCD")) {
  base <- c(good = "#16a34a", warning = "#eab308", alert = "#dc2626")

  themed <- tryCatch(get_theme_palette(theme)$indicators, error = function(e) NULL)
  if (!is.null(themed)) {
    for (k in names(base)) {
      if (!is.na(themed[k]) && nzchar(themed[k])) base[[k]] <- unname(themed[k])
    }
  }

  base
}

# Map hex colors to Shiny named colors for valueBox and dashboard elements
# This converts db_helpers hex colors to Shiny's accepted named colors
get_shiny_colors <- function() {
  return(c(
    "active" = "olive",          # #187018 → olive (closest to forest green)
    "completed" = "blue",      # #4169E1 → blue
    "planned" = "orange",      # #FFA500 → orange
    "needs_action" = "yellow", # #FF4500 → yellow (closest to red-orange)
    "needs_treatment" = "red", # #FF0000 → red
    "unknown" = "gray",         # #A9A9A9 → gray (NOTE: Shiny uses "gray" not "grey")
    "somthing_else" = "aqua"   # #00FFFF → aqua
  ))
}

# Map status names to hex colors for visualizations (maps, charts, tables)
get_status_color_map <- function(theme = getOption("mmcd.color.theme", "MMCD")) {
  status_colors <- get_status_colors(theme = theme)
  color_map <- c(
    "Unknown" = as.character(status_colors[["unknown"]]),
    "Needs Inspection" = as.character(status_colors[["planned"]]),      # Orange/yellow for needs inspection
    "Under Threshold" = as.character(status_colors[["completed"]]),
    "Inspected" = as.character(status_colors[["completed"]]),           # Reuse completed color for inspected
    "Needs ID" = as.character(status_colors[["in_lab"]]),               # Purple for needs ID (formerly In Lab)
    "In Lab" = as.character(status_colors[["in_lab"]]),                 # Keep for backwards compatibility              
    "Needs Treatment" = as.character(status_colors[["needs_treatment"]]),
    "Active Treatment" = as.character(status_colors[["active"]])
  )
  return(color_map)
}

# Get color descriptions for different status types
get_status_descriptions <- function() {
  return(c(
    # General status descriptions
    "U" = "Unknown status",
    "Unknown" = "Unknown status",
    "Needs Inspection" = "Requires inspection", 
    "Under Threshold" = "Below treatment threshold",
    "In Lab" = "Awaiting species identification",
    "Needs Treatment" = "Requires treatment",
    "Active Treatment" = "Currently being treated",
    "Completed" = "Treatment completed",
    "Pending" = "Treatment pending",
    "In Progress" = "Work in progress",
    
    # Treatment progress descriptions
    "total" = "Total sites/acres available",
    
    # Priority descriptions
    "RED" = "High priority",
    "YELLOW" = "Medium priority", 
    "GREEN" = "PREHATCH",
    "HIGH" = "High priority",
    "MEDIUM" = "Medium priority",
    "LOW" = "Low priority",
    
    # Special status descriptions
    "PREHATCH" = "Prehatch site status"
  ))
}

# Mosquito Species Visualization Functions
# Centralized color and shape mappings for mosquito species in surveillance data

# Get color mappings for mosquito species
get_mosquito_species_colors <- function() {
  return(list(
    "Total_Ae_+_Cq" = "#000000", Total_Ae_springs = "#008000", Total_Ae_summers = "#ffa500",
    Cq_perturbans_42 = "#800080", Total_Cx_vectors = "#FF0000", Cx_erraticus_32 = "#000000",
    Cx_pipiens_33 = "#0000FF", Cx_restuans_34 = "#008000", Cx_salinarius_35 = "#87cefa",
    Cx_tarsalis_36 = "#a52a2a", Cx_territans_37 = "#00ff7f", "Cx_restuans/pipiens_372" = "#40e0d0",
    Cx_unknown_371 = "#ffa500", An_barberi_27 = "#FFFF00", An_earlei_28 = "#ffc0cb",
    An_punctipennis_29 = "#0000FF", An_quadrimaculatus_30 = "#FF0000", An_walkeri_31 = "#ffa500",
    sp311an_un = "#800080", Total_Anopheles = "#87cefa", sp01_abser = "#FF0000", sp03_aurif = "#FFFF00",
    sp04_euedes = "#f08080", sp05_campest = "#adff2f", sp08_commun = "#483d8b", sp09_diant = "#00FFFF",
    sp118abpun = "#800080", sp11_excru = "#ffa500", sp12_fitch = "#a52a2a", sp13_flave = "#800000",
    sp14_imple = "#7fff00", sp15_intrud = "#ffd700", sp17_pioni = "#FF00FF", sp18_punct = "#0000FF",
    sp19_ripar = "#008000", sp20_spenc = "#ff1493", sp22_stimu = "#708090", sp23_provo = "#ff6347",
    Ae_cinereus_7 = "#006400", Ae_triseriatus_24 = "#0000FF", Ae_vexans_26 = "#FF0000",
    sp02_atrop = "#ff1493", Ae_canadensis_6 = "#000000", Ae_dorsalis_10 = "#808080", sp16_nigro = "#ffd700",
    sp21_stict = "#FF00FF", sp25_trivi = "#800080", sp261ae_unid = "#000000", sp262spr_unid = "#008000",
    sp264summ_unid = "#ffa500", sp50_hende = "#7fff00", Ae_albopictus_51 = "#FF0000",
    Ae_japonicus_52 = "#008000", Ps_ciliata_44 = "#a52a2a", Ps_columbiae_45 = "#008000",
    Ps_ferox_46 = "#000000", sp471ps_un = "#808080", Ps_horrida_47 = "#FF0000", sp38_inorn = "#0000FF",
    Total_Psorophora = "#00FFFF", Culiseta_melanura = "#FF0000", sp40_minne = "#ffa500", sp41_morsi = "#a52a2a",
    # Culiseta species are referenced under two key spellings in the codebase:
    # mosquito-monitoring/app.R uses Cs_*_NN while display_functions.R and the
    # keys above use the sp*/Culiseta_* form. Both resolve to the same color so
    # either spelling works; do not drop one without migrating its callers.
    Cs_inornata_38 = "#0000FF", Cs_melanura_39 = "#FF0000",
    Cs_minnesotae_40 = "#ffa500", Cs_morsitans_41 = "#a52a2a",
    sp411cs_un = "#808080", Or_signifera_43 = "#87cefa", Ur_sapphirina_48 = "#00008b", sp49_smith = "#0000FF"
  ))
}

# Get shape mappings for mosquito species (ggplot shape numbers)

# Get species color mapping for display names to color keys
# Maps human-readable species names to the color key names used in get_mosquito_species_colors()
get_species_display_colors <- function() {
  # Get all available species colors
  all_species_colors <- get_mosquito_species_colors()
  
  # Create mapping from display names to color keys
  species_color_mapping <- c(
    "Aedes triseriatus" = "Ae_triseriatus_24",
    "Aedes japonicus" = "Ae_japonicus_52", 
    "Culex tarsalis" = "Cx_tarsalis_36",
    "Culiseta melanura" = "Culiseta_melanura",
    "Aedes albopictus" = "Ae_albopictus_51",
    "Aedes cinereus" = "Ae_cinereus_7",
    "Aedes canadensis" = "Ae_canadensis_6",
    "Aedes dorsalis" = "Ae_dorsalis_10", 
    "Aedes vexans" = "Ae_vexans_26",
    "No species" = "#999999",      # Gray for no species
    "Multiple species" = "#800080"  # Purple for multiple species at same location
  )
  
  # Extract colors for the mapped species
  display_colors <- sapply(names(species_color_mapping), function(display_name) {
    color_key <- species_color_mapping[display_name]
    if (color_key %in% names(all_species_colors)) {
      return(all_species_colors[[color_key]])
    } else if (startsWith(color_key, "#")) {
      return(color_key)  # Direct hex color
    } else {
      return("#666666")  # Default gray
    }
  })
  names(display_colors) <- names(species_color_mapping)
  
  return(display_colors)
}


# Treatment Plan Type Colors
# Dynamic function to get treatment plan types and assign consistent colors

#' Get Treatment Plan Type Lookup
#' 
#' This function dynamically fetches the available treatment plan types from the database
#' and returns them with their full names for display purposes.
#' 
#' Returns:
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
