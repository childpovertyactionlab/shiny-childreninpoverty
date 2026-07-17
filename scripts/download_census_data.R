# download_census_data.R
# Downloads census tract and city child poverty data, performs spatial analysis,
# and exports to Databricks-compatible Parquet format.

# =============================================================================
# SETUP
# =============================================================================

# Install packages if needed (uncomment if first run)
# install.packages(c("tidycensus", "tidyverse", "sf", "arrow", "logger"))

library(tidycensus)
library(tidyverse)
library(sf)
library(arrow)
library(glue)

# Source logging utilities and initialize
source("R/logging.R")
init_logging("download_census_data")
script_start_time <- Sys.time()

# Census API key should be set in ~/.Renviron
# Run once: census_api_key("YOUR_KEY", install = TRUE)

#' Clear the download cache to force fresh downloads
#' Run this if you need to re-download all data
clear_cache <- function() {
  if (dir.exists("cache")) {
    unlink("cache", recursive = TRUE)
    log_info("Cache cleared. Next run will download all data fresh.")
  } else {
    log_info("No cache directory found.")
  }
}

# =============================================================================
# CONFIGURATION
# =============================================================================

# Cache directory for intermediate results (enables resume on failure)
cache_dir <- "cache"
if (!dir.exists(cache_dir)) {
  dir.create(cache_dir)
}

# ACS variables for child poverty analysis (using S1701 - Poverty Status table)
acs_variables <- c(
  total_children = "S1701_C01_002",   # Population under 18 for whom poverty status is determined
  children_poverty = "S1701_C02_002", # Population under 18 below poverty level
  total_pop = "B01003_001"            # Total population (for city filtering)
)

# All state + territory FIPS codes
# Note: Only including territories with ACS 5-year data available
state_fips <- c(
  # 50 states + DC
  "01", "02", "04", "05", "06", "08", "09", "10", "11", "12",
  "13", "15", "16", "17", "18", "19", "20", "21", "22", "23",
  "24", "25", "26", "27", "28", "29", "30", "31", "32", "33",
  "34", "35", "36", "37", "38", "39", "40", "41", "42", "44",
  "45", "46", "47", "48", "49", "50", "51", "53", "54", "55", "56",
  # Territories with ACS 5-year data
  "72"   # Puerto Rico
  # Excluded: 60 (American Samoa), 66 (Guam), 69 (N. Mariana Islands), 78 (Virgin Islands)
  # - these don't have ACS 5-year tract-level estimates
)

# Minimum city population threshold
min_city_pop <- 100000

# ACS 5-year vintage to download. Bump this one value for a data refresh;
# app/app.R has a matching ACS_YEAR constant for the UI source labels.
acs_year <- 2024

# Cache TIGER/Line shapefiles across runs so a retry or re-run doesn't
# re-download the (often multi-MB) geometry for a state that already has it.
options(tigris_use_cache = TRUE)

# Abort the run if this many states fail back-to-back (both attempts) - a sign
# the API is down for everyone rather than a per-state hiccup.
max_consecutive_failures <- 3

# =============================================================================
# DATA DOWNLOAD FUNCTIONS
# =============================================================================

#' Download census tract data for a single state
download_tracts_state <- function(state_fips, variables, year) {
  tryCatch({
    get_acs(
      geography = "tract",
      variables = variables,
      state = state_fips,
      year = year,
      survey = "acs5",
      geometry = TRUE,
      output = "wide"
    )
  }, error = function(e) {
    log_warn("Failed to download tracts for state {state_fips}: {e$message}")
    return(NULL)
  })
}

#' Download place (city) data for a single state
download_places_state <- function(state_fips, variables, year) {
  tryCatch({
    get_acs(
      geography = "place",
      variables = variables,
      state = state_fips,
      year = year,
      survey = "acs5",
      geometry = TRUE,
      output = "wide"
    )
  }, error = function(e) {
    log_warn("Failed to download places for state {state_fips}: {e$message}")
    return(NULL)
  })
}

#' Path to the cache file for one state's data of a given type and vintage
cache_path <- function(data_type, year, fips) {
  file.path(cache_dir, paste0(data_type, "_", year, "_", fips, ".rds"))
}

#' Download data for all states/territories with progress tracking and caching
#' @param data_type Either "tracts" or "places" - used for cache file naming
#' @param max_attempts Attempts per state before giving up on it (>=1)
download_all_states <- function(download_fn, variables, data_type, year = acs_year,
                                max_attempts = 2) {
  total_states <- length(state_fips)
  results <- vector("list", total_states)
  failed_states <- character(0)
  consecutive_failures <- 0

  # Count cached vs to-download
  cached_count <- sum(sapply(state_fips, function(fips) {
    file.exists(cache_path(data_type, year, fips))
  }))

  if (cached_count > 0) {
    log_info("Found {cached_count} cached states, {total_states - cached_count} remaining to download")
  }

  for (i in seq_along(state_fips)) {
    fips <- state_fips[i]
    cache_file <- cache_path(data_type, year, fips)

    if (file.exists(cache_file)) {
      log_info("[{i}/{total_states}] ({round((i / total_states) * 100)}%) Loading cached: {fips}")
      results[[i]] <- readRDS(cache_file)
      consecutive_failures <- 0
      next
    }

    # Download with retries. Census API calls can fail transiently (throttling,
    # timeouts), so pause and retry before giving up on a state.
    log_info("[{i}/{total_states}] ({round((i / total_states) * 100)}%) Downloading: {fips}")
    result <- NULL
    for (attempt in seq_len(max_attempts)) {
      result <- download_fn(fips, variables, year)
      if (!is.null(result)) break
      if (attempt < max_attempts) {
        log_info("Attempt {attempt} for state {fips} failed; retrying after 30s...")
        Sys.sleep(30)
      }
    }

    if (!is.null(result)) {
      saveRDS(result, cache_file)
      results[[i]] <- result
      consecutive_failures <- 0
    } else {
      log_warn("State {fips} failed after {max_attempts} attempts")
      failed_states <- c(failed_states, fips)
      consecutive_failures <- consecutive_failures + 1
      # Circuit breaker: bail out rather than grind through 52 doomed states
      # (each costing a retry + 30s pause) when the API is down for everyone.
      if (consecutive_failures >= max_consecutive_failures) {
        stop(glue("Aborting: {consecutive_failures} states failed back-to-back ",
                  "(last: {fips}). The Census API may be down. Fix the issue and ",
                  "re-run - cached states will be reused."))
      }
    }
  }

  # Fail loudly on partial data: a dataset silently missing whole states would
  # be uploaded as if it were national. Cached states are reused on re-run.
  if (length(failed_states) > 0) {
    stop(glue("{length(failed_states)} state(s) failed to download: ",
              "{paste(failed_states, collapse = ', ')}. ",
              "Not proceeding with an incomplete dataset - re-run to retry them."))
  }

  bind_rows(results)
}

# =============================================================================
# MAIN EXECUTION
# =============================================================================

# The Census API requires a key (keyless access was discontinued - requests
# get a 302 redirect to missing_key.html)
if (Sys.getenv("CENSUS_API_KEY") == "") {
  log_error("CENSUS_API_KEY not set. Get a key at https://api.census.gov/data/key_signup.html, then run: census_api_key('YOUR_KEY', install = TRUE)")
  stop("Census API key not found.")
}

log_info("Starting census data download...")

# Download tract data
log_info("=== Downloading Census Tract Data ===")
tracts_raw <- download_all_states(download_tracts_state, acs_variables, "tracts")

# Download place data
log_info("=== Downloading Place (City) Data ===")
places_raw <- download_all_states(download_places_state, acs_variables, "places")

# =============================================================================
# DATA PROCESSING
# =============================================================================

log_info("=== Processing Data ===")

log_info("[1/3] Processing tract data...")
# Process tract data: rename columns from S1701 table
tracts <- tracts_raw %>%
  select(
    GEOID,
    NAME,
    total_children = total_childrenE,
    total_children_moe = total_childrenM,
    children_poverty = children_povertyE,
    children_poverty_moe = children_povertyM,
    geometry
  ) %>%
  # Clean up NAME column - remove "Census Tract " prefix
  mutate(NAME = str_remove(NAME, "^Census Tract "))

log_info("[2/3] Filtering cities to 100k+ population...")
# Process place data: filter to 100k+ population cities
cities <- places_raw %>%
  filter(total_popE >= min_city_pop) %>%
  select(
    GEOID,
    NAME,
    total_pop = total_popE,
    total_pop_moe = total_popM,
    total_children = total_childrenE,
    total_children_moe = total_childrenM,
    children_poverty = children_povertyE,
    children_poverty_moe = children_povertyM,
    geometry
  )

log_info("[3/3] Data processing complete")
log_info("Cities with 100k+ population: {nrow(cities)}")
log_info("Total tracts to process: {nrow(tracts)}")

# =============================================================================
# SPATIAL ANALYSIS: ASSIGN TRACTS TO CITIES
# =============================================================================

log_info("=== Performing Spatial Analysis ===")

# Use Albers Equal Area projection (EPSG 5070) for accurate and fast area calculations
# This is much faster than geographic CRS (4326) for area operations
log_info("Transforming to Albers Equal Area projection (EPSG 5070)...")
tracts <- st_transform(tracts, 5070)
cities <- st_transform(cities, 5070)

# Validate geometries
log_info("Validating geometries...")
tracts <- st_make_valid(tracts)
cities <- st_make_valid(cities)

# Pre-filter tracts to only those that intersect any city (fast spatial filter)
log_info("Pre-filtering tracts that intersect cities...")
tracts_near_cities <- st_filter(tracts, cities, .predicate = st_intersects)
log_info("Reduced from {nrow(tracts)} to {nrow(tracts_near_cities)} tracts near cities")

# Find all tract-city intersections in one vectorized operation
# This uses spatial indexing (R-tree) internally and is much faster than looping
log_info("Computing tract-city intersections (vectorized)...")
intersections <- st_intersection(
  tracts_near_cities %>% select(tract_geoid = GEOID, tract_name = NAME),
  cities %>% select(city_geoid = GEOID, city_name = NAME)
)
log_info("Found {nrow(intersections)} tract-city intersections")

log_info("Calculating intersection areas...")
# Calculate intersection areas (fast in projected CRS)
intersections <- intersections %>%
  mutate(intersection_area = st_area(geometry))

log_info("Calculating tract areas for coverage percentage...")
# Calculate tract areas for coverage percentage (using pre-filtered tracts)
tract_areas <- tracts_near_cities %>%
  mutate(tract_area = st_area(geometry)) %>%
  st_drop_geometry() %>%
  select(tract_geoid = GEOID, tract_area)

log_info("Assigning primary city to each tract...")
# Find primary city for each tract (largest intersection area)
# Only assign if tract has >= 1% coverage in the city
min_coverage_pct <- 1  # Minimum coverage threshold

tract_city_assignments <- intersections %>%
  st_drop_geometry() %>%
  left_join(tract_areas, by = "tract_geoid") %>%
  mutate(coverage_pct = as.numeric(intersection_area / tract_area) * 100) %>%
  filter(coverage_pct >= min_coverage_pct) %>%  # Exclude tracts with <1% coverage

  group_by(tract_geoid) %>%
  slice_max(intersection_area, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(
    tract_geoid,
    primary_city_geoid = city_geoid,
    primary_city_name = city_name,
    city_coverage_pct = coverage_pct
  )

log_info("Tracts meeting {min_coverage_pct}% minimum coverage: {nrow(tract_city_assignments)}")

log_info("Joining city assignments to tracts...")
# Join city assignments back to tracts (inner join excludes tracts below coverage threshold)
tracts_final <- tracts_near_cities %>%
  inner_join(tract_city_assignments, by = c("GEOID" = "tract_geoid"))

log_info("Tracts intersecting 100k+ cities: {nrow(tracts_final)}")

# Transform back to WGS84 for standard WKT export
log_info("Transforming back to WGS84 for export...")
tracts_final <- st_transform(tracts_final, 4326)
cities <- st_transform(cities, 4326)

# =============================================================================
# EXPORT TO PARQUET
# =============================================================================

log_info("=== Exporting to Parquet ===")

# Convert geometry to WKT for Databricks compatibility
tracts_export <- tracts_final %>%
  mutate(geometry_wkt = st_as_text(geometry)) %>%
  st_drop_geometry()

cities_export <- cities %>%
  mutate(geometry_wkt = st_as_text(geometry)) %>%
  st_drop_geometry()

# Write Parquet files
write_parquet(tracts_export, "census_tracts_children_poverty.parquet")
write_parquet(cities_export, "cities_100k_children_poverty.parquet")

log_info("=== Export Complete ===")
log_info("Created: census_tracts_children_poverty.parquet")
log_info("Created: cities_100k_children_poverty.parquet")

# =============================================================================
# VERIFICATION
# =============================================================================

log_info("=== Verification ===")
log_info("Total tracts exported: {nrow(tracts_export)}")
log_info("Total cities exported: {nrow(cities_export)}")

# Check geometry validity
invalid_tracts <- sum(!st_is_valid(tracts_final))
invalid_cities <- sum(!st_is_valid(cities))

if (invalid_tracts > 0) {
  log_warn("Found {invalid_tracts} invalid tract geometries")
} else {
  log_info("All tract geometries valid")
}

if (invalid_cities > 0) {
  log_warn("Found {invalid_cities} invalid city geometries")
} else {
  log_info("All city geometries valid")
}

# Test reading back the Parquet files
tracts_test <- read_parquet("census_tracts_children_poverty.parquet")
cities_test <- read_parquet("cities_100k_children_poverty.parquet")
log_info("Parquet read test - Tracts: {nrow(tracts_test)} rows")
log_info("Parquet read test - Cities: {nrow(cities_test)} rows")

# Log session completion
log_session_end(script_start_time, success = TRUE)
