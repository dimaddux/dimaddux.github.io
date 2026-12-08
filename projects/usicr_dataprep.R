# ============================================================
# 2016 US COUNTY-LEVEL CRIME DATA PREPARATION
# ============================================================
# Crime source: FBI UCR, processed by ICPSR (Study 37059, Part 4)
# Population source: US Census 2010-2020 intercensal estimates
# Geographic source: US Census 2016 cartographic boundary files
# Unit of analysis: County or county-equivalent
# ============================================================

# ==========================================================
# 1. SET UP AND IMPORT CRIME DATA
# ==========================================================

library(tidyverse)
library(readxl)
library(sf)
library(tigris)

# Cache geographic files to avoid repeated downloads
options(tigris_use_cache = TRUE)

# Import original ICPSR crime data
crime_raw <- read_tsv("37059-0004-Data.tsv")

# Define individual violent and property crime categories
# Arson is included in our custom property crime definition
violent_cols <- c("MURDER", "RAPE", "ROBBERY", "AGASSLT")
property_cols <- c("BURGLRY", "LARCENY", "MVTHEFT", "ARSON")

# Include original ICPSR totals for cleaning and validation
crime_cols <- c("VIOL", "PROPERTY", violent_cols, property_cols)

# ==========================================================
# 2. CLEAN CRIME DATA
# ==========================================================

# Remove unnecessary administrative variables and construct
# standardized five-digit county FIPS identifiers
#
# Following the ICPSR codebook, records with both zero reporting
# population and zero reporting completeness are treated as missing
crime <- crime_raw %>%
  select(-STUDYNO, -EDITION, -PART, -IDNO) %>%
  mutate(
    fips = sprintf("%02d%03d", FIPS_ST, FIPS_CTY),
    year = 2016L,
    missing_data = CPOPCRIM == 0 & COVIND == 0,
    special_jurisdiction = FIPS_CTY %in% c(777, 999),
    across(
      all_of(crime_cols),
      ~ if_else(missing_data, NA_real_, as.numeric(.x))
    )
  )

# Separate county records from tribal and special jurisdictions
# Preserve special jurisdiction data outside the county analysis
crime_counties <- crime %>%
  filter(!special_jurisdiction)

crime_special <- crime %>%
  filter(special_jurisdiction)

# ==========================================================
# 3. VALIDATE ORIGINAL CRIME DATA
# ==========================================================

# Inspect reporting completeness
summary(crime_counties$COVIND)

# Check for duplicate county FIPS identifiers
crime_counties %>%
  count(fips) %>%
  filter(n > 1)

# Summarize missing crime records by state
crime_counties %>%
  group_by(FIPS_ST) %>%
  summarise(
    counties = n(),
    missing = sum(missing_data),
    pct_missing = missing / counties * 100,
    .groups = "drop") %>%
  arrange(desc(pct_missing))

# Compare original ICPSR crime totals against their components
# Small discrepancies may result from rounding during ICPSR
# estimation and geographic allocation procedures
# Arson is excluded here because ICPSR's PROPERTY excludes arson
crime_counties %>%
  summarise(
    max_violent_diff = max(
      abs(VIOL - MURDER - RAPE - ROBBERY - AGASSLT),
      na.rm = TRUE),
    max_property_diff = max(
      abs(PROPERTY - BURGLRY - LARCENY - MVTHEFT),
      na.rm = TRUE))

# Identify records with positive reporting completeness but
# no associated reporting population. Counts are retained,
# but crime rates cannot be calculated for these records
crime_counties %>%
  filter(CPOPCRIM == 0 & COVIND > 0) %>%
  select(fips, CPOPCRIM, COVIND, AG_OFF, VIOL, PROPERTY)

# ==========================================================
# 4. CORRECT HISTORICAL CRIME GEOGRAPHY
# ==========================================================

# ICPSR retains several obsolete county identifiers for historical
# consistency. Reconcile these with 2016 county geography:
#
# 30113: Yellowstone National Park - exclude obsolete zero record
# 51560: Clifton Forge - combine with Alleghany County
# 51780: South Boston - combine with Halifax County

crime_counties <- crime_counties %>%
  filter(fips != "30113") %>%
  mutate(
    fips = case_when(
      fips == "51560" ~ "51005",
      fips == "51780" ~ "51083",
      TRUE ~ fips
    ),
    FIPS_CTY = as.integer(str_sub(fips, 3, 5))
  ) %>%
  group_by(fips, year, FIPS_ST, FIPS_CTY) %>%
  summarise(
    # Recalculate reporting completeness using population weights
    COVIND = if (anyNA(CPOPCRIM) || anyNA(COVIND)) {
      NA_real_
    } else if (sum(CPOPCRIM) > 0) {
      weighted.mean(COVIND, CPOPCRIM)
    } else {
      max(COVIND)
    },
    
    # Combine reporting populations and agency counts
    across(c(CPOPARST, CPOPCRIM, AG_ARRST, AG_OFF), sum),
    
    # Combine crime counts while preserving entirely missing records
    across(
      all_of(crime_cols),
      ~ if (all(is.na(.x))) NA_real_ else sum(.x, na.rm = TRUE)
    ),
    
    missing_data = all(missing_data),
    special_jurisdiction = FALSE,
    .groups = "drop"
  )

# Verify corrected Virginia county records
crime_counties %>%
  filter(fips %in% c("51005", "51083")) %>%
  select(fips, CPOPCRIM, COVIND, VIOL, PROPERTY)

# Confirm that geographic corrections produced no duplicate FIPS
crime_counties %>%
  count(fips) %>%
  filter(n > 1)

# ==========================================================
# 5. IMPORT AND CLEAN CENSUS POPULATION DATA
# ==========================================================

# Import 2016 population estimates from the Census intercensal file
# Column A contains geographic names; column I contains 2016 estimates
# Census population is supplementary and is NOT the crime rate denominator
population_raw <- read_excel(
  "co-est2020int-pop.xlsx",
  range = "A5:I3154",
  col_names = FALSE)

# Extract county names, state names and 2016 population estimates
population <- population_raw %>%
  select(
    geography = 1,
    census_population = 9) %>%
  filter(str_starts(geography, "\\.")) %>%
  mutate(
    geography = str_remove(geography, "^\\."),
    census_population = as.numeric(census_population),
    year = 2016L) %>%
  separate(
    geography,
    into = c("county", "state"),
    sep = ", ")

# ==========================================================
# 6. ASSIGN CENSUS FIPS CODES
# ==========================================================

# Construct a county FIPS lookup using the tigris package
county_fips <- tigris::fips_codes %>%
  transmute(
    county = county,
    state = state_name,
    fips = paste0(state_code, county_code)) %>%
  distinct()

# Resolve known naming differences between Census and tigris
fips_corrections <- tribble(
  ~county, ~state, ~fips,
  "Petersburg Borough", "Alaska", "02195",
  "LaSalle Parish", "Louisiana", "22059",
  "Doña Ana County", "New Mexico", "35013")

# Incorporate manual corrections into the lookup table
county_fips <- county_fips %>%
  anti_join(fips_corrections, by = c("county", "state")) %>%
  bind_rows(fips_corrections)

# Attach standardized FIPS identifiers to Census population data
population <- population %>%
  left_join(
    county_fips,
    by = c("county", "state"),
    relationship = "many-to-one")

# Verify that all Census counties received a unique FIPS code
population %>%
  filter(is.na(fips))

population %>%
  count(fips) %>%
  filter(n > 1)

# ==========================================================
# 9. CORRECT HISTORICAL CENSUS GEOGRAPHY
# ==========================================================

# Intercensal population estimates use 2020 geographic boundaries
# Chugach and Copper River Census Areas were created in 2019 from
# Valdez-Cordova Census Area
#
# Combine their populations to reconstruct the 2016 geography
population <- population %>%
  mutate(
    county = if_else(
      fips %in% c("02063", "02066"),
      "Valdez-Cordova Census Area",
      county),
    fips = if_else(
      fips %in% c("02063", "02066"),
      "02261",
      fips)) %>%
  group_by(fips, county, state, year) %>%
  summarise(
    census_population = sum(census_population),
    .groups = "drop")

# Verify reconstructed Valdez-Cordova population (expected: 9,651)
population %>%
  filter(fips == "02261")

# Confirm unique county identifiers after geographic corrections
population %>%
  count(fips) %>%
  filter(n > 1)

# ==========================================================
# 8. VALIDATE GEOGRAPHIC COMPATIBILITY AND MERGE DATASETS
# ==========================================================

# Identify crime records without corresponding Census records
# Expected result: zero unmatched records
unmatched_crime <- crime_counties %>%
  anti_join(population, by = c("fips", "year"))

unmatched_crime

# Identify Census counties without corresponding crime records
# Expected result: Denali Borough, Alaska
unmatched_population <- population %>%
  anti_join(crime_counties, by = c("fips", "year"))

unmatched_population

# Prevent the merge from silently dropping unmatched crime records
stopifnot(
  nrow(unmatched_crime) == 0,
  !anyNA(population$fips),
  anyDuplicated(population$fips) == 0,
  anyDuplicated(crime_counties$fips) == 0)

# Merge crime and population data by FIPS and year
# A population-based left join retains all Census counties,
# including counties without corresponding crime records
crime_merged <- population %>%
  left_join(
    crime_counties,
    by = c("fips", "year"),
    relationship = "one-to-one") %>%
  mutate(
    # Identify counties absent from the original crime dataset
    missing_data = coalesce(missing_data, TRUE),
    special_jurisdiction = FALSE,
    
    # Populate geographic codes for counties without crime records
    FIPS_ST = as.integer(str_sub(fips, 1, 2)),
    FIPS_CTY = as.integer(str_sub(fips, 3, 5)),
    
    # Calculate approximate population coverage for reference only
    # No records are excluded based on this measure
    population_coverage = if_else(
      census_population > 0,
      CPOPCRIM / census_population * 100,
      NA_real_))

# ==========================================================
# 9. CALCULATE CUSTOM CRIME TOTALS AND RATES
# ==========================================================

# Calculate custom crime totals from individual offense categories
# Preserve original ICPSR VIOL and PROPERTY variables for reference
#
# Missing offense counts propagate to the calculated totals
# Property crime includes arson, unlike ICPSR's PROPERTY variable
crime_merged <- crime_merged %>%
  mutate(
    violent_total = rowSums(
      pick(all_of(violent_cols)),
      na.rm = FALSE),
    
    property_total = rowSums(
      pick(all_of(property_cols)),
      na.rm = FALSE),
    
    # Calculate offenses per 100,000 reporting population
    # Return NA when reporting population is zero or unavailable
    violent_rate = if_else(
      CPOPCRIM > 0,
      violent_total / CPOPCRIM * 100000,
      NA_real_),
    
    property_rate = if_else(
      CPOPCRIM > 0,
      property_total / CPOPCRIM * 100000,
      NA_real_),
    
    # Create formatted labels for dashboard tables and tooltips
    # Append an asterisk to available rates when COVIND equals zero
    # Numeric rate variables remain unchanged for analysis and mapping
    violent_rate_label = case_when(
      is.na(violent_rate) ~ NA,
      COVIND == 0 ~ paste0(round(violent_rate, 1), "*"),
      TRUE ~ as.character(round(violent_rate, 1))),
    
    property_rate_label = case_when(
      is.na(property_rate) ~ NA,
      COVIND == 0 ~ paste0(round(property_rate, 1), "*"),
      TRUE ~ as.character(round(property_rate, 1)))) %>%
  relocate(
    fips, county, state, year,
    census_population, CPOPCRIM,
    COVIND,
    violent_total, property_total,
    violent_rate, property_rate,
    violent_rate_label, property_rate_label)

# ==========================================================
# 9. VALIDATE FINAL STATISTICAL DATASET
# ==========================================================

# ------------------------------------------------------------
# A. Dataset integrity
# ------------------------------------------------------------

# Inspect final dataset dimensions
dim(crime_merged)

# Check duplicate FIPS codes
crime_merged %>%
  count(fips) %>%
  filter(n > 1)

# Check missing geographic identifiers
crime_merged %>%
  filter(is.na(fips) | is.na(county) | is.na(state))

# Summarize data availability
crime_merged %>%
  summarise(
    total_counties = n(),
    missing_crime_data = sum(missing_data),
    zero_reporting_population = sum(CPOPCRIM == 0, na.rm = TRUE),
    missing_violent_rates = sum(is.na(violent_rate)),
    missing_property_rates = sum(is.na(property_rate)),
    available_violent_rates = sum(!is.na(violent_rate)),
    available_property_rates = sum(!is.na(property_rate)))

# ------------------------------------------------------------
# B. Population and reporting coverage
# ------------------------------------------------------------

# Inspect distributions of population and coverage variables
crime_merged %>%
  select(census_population, CPOPCRIM, COVIND) %>%
  summary()

# Summarize population coverage discrepancies
# These thresholds are diagnostic only; no counties are excluded
crime_merged %>%
  summarise(
    zero_coverage = sum(population_coverage == 0, na.rm = TRUE),
    below_50 = sum(population_coverage < 50, na.rm = TRUE),
    below_70 = sum(population_coverage < 70, na.rm = TRUE),
    below_90 = sum(population_coverage < 90, na.rm = TRUE),
    above_110 = sum(population_coverage > 110, na.rm = TRUE))

# Inspect counties with unusual population coverage ratios
crime_merged %>%
  filter(population_coverage < 90 | population_coverage > 110) %>%
  select(
    fips, county, state,
    census_population, CPOPCRIM,
    population_coverage, COVIND) %>%
  arrange(population_coverage)

# ------------------------------------------------------------
# C. Crime totals and rate validation
# ------------------------------------------------------------

# Compare custom totals with original ICPSR totals
# Subtract arson from the custom property total to isolate
# discrepancies unrelated to our expanded property crime definition
crime_merged %>%
  summarise(
    max_violent_diff = max(abs(violent_total - VIOL), na.rm = TRUE),
    max_property_rounding_diff = max(abs(property_total - ARSON - PROPERTY), na.rm = TRUE))

# Inspect crime rate distributions
crime_merged %>%
  select(violent_rate, property_rate) %>%
  summary()

# Verify that no rates exist for zero or missing populations
# Expected result: zero rows
crime_merged %>%
  filter(
    (CPOPCRIM == 0 | is.na(CPOPCRIM)) &
      (!is.na(violent_rate) | !is.na(property_rate)))

# ------------------------------------------------------------
# D. Zero reporting completeness and asterisk notation
# ------------------------------------------------------------

# Inspect records with zero reporting completeness
crime_merged %>%
  filter(COVIND == 0) %>%
  select(
    fips, county, state, CPOPCRIM, COVIND,
    violent_total, property_total,
    violent_rate_label, property_rate_label)

# Summarize availability of rates among COVIND = 0 records
crime_merged %>%
  filter(COVIND == 0) %>%
  summarise(
    counties = n(),
    zero_population = sum(CPOPCRIM == 0, na.rm = TRUE),
    positive_population = sum(CPOPCRIM > 0, na.rm = TRUE),
    available_violent_rates = sum(!is.na(violent_rate)),
    available_property_rates = sum(!is.na(property_rate)))

# Verify that every available rate with COVIND = 0 has an asterisk
# Expected result: zero rows
crime_merged %>%
  filter(
    COVIND == 0 &
      (
        (!is.na(violent_rate) &
           !str_ends(violent_rate_label, fixed("*"))) |
          (!is.na(property_rate) &
             !str_ends(property_rate_label, fixed("*")))))

# ==========================================================
# 11. IMPORT AND VALIDATE GEOGRAPHIC BOUNDARIES
# ==========================================================

# Retrieve 2016 Census cartographic county boundaries
# Restrict geography to the 50 states and Washington, D.C.
# Transform coordinates to WGS84 for compatibility with Leaflet
geography_2016 <- tigris::counties(
  year = 2016,
  cb = TRUE,
  resolution = "5m") %>%
  filter(STATEFP %in% str_sub(population$fips, 1, 2)) %>%
  transmute(
    fips = GEOID,
    geometry = geometry) %>%
  st_transform(4326)

# Remove geometry temporarily for geographic compatibility checks
geography_lookup <- st_drop_geometry(geography_2016)

# Check for duplicate polygon identifiers
geography_lookup %>%
  count(fips) %>%
  filter(n > 1)

# Identify statistical records without geographic polygons
crime_merged %>%
  anti_join(geography_lookup, by = "fips")

# Identify geographic polygons without statistical records
geography_lookup %>%
  anti_join(crime_merged, by = "fips")

# ==========================================================
# 12. CREATE AND SAVE FINAL DATASETS
# ==========================================================

# Join county polygons with the final statistical dataset
# Retain geographic polygons even where crime rates are unavailable
crime_map <- geography_2016 %>%
  left_join(
    crime_merged,
    by = "fips",
    relationship = "one-to-one")

# Inspect final spatial dataset
dim(crime_map)

# Export cleaned statistical and spatial datasets
# RDS preserves R data types and spatial geometry for Shiny
saveRDS(crime_merged, "crime_2016.rds")
saveRDS(crime_map, "crime_map_2016.rds")

# Export non-spatial data for external analysis
write_csv(crime_merged, "crime_2016.csv")