
#------------------------Package Dependencies------------------------------------------------

# Load libraries
library(tidyverse)
library(gfwr)
library(sf)
library(here)
library(countrycode)
library(WDI)

#------------------------Global SAR Detections API Call------------------------------------------------

# API key
key <- gfw_auth()

# Access EEZ region IDs through GFW Context Layers API
eez <- gfw_regions(region_source = "EEZ", key = key)

# Filter EEZs to countries of interest
eez <- eez |> 
  drop_na() # Excludes the 48 EEZs that are not assigned an ISO as a result of joint/overlapping claims (no other NAs in df)

# Build API call function for SAR detection data from all countries 2017-2025
get_data <- function(id, yr, matched) {
  country <- tryCatch( # keeps API call going even if one row fails
    gfw_sar_vessel_detections(
      spatial_resolution = "LOW", 
      temporal_resolution = "YEARLY",
      start_date = paste0(yr, "-01-01"), 
      end_date = paste0(yr + 1, "-01-01"),
      region = id, 
      region_source = "EEZ",
      filter_by = paste0("matched='", matched,
                         "' AND neural_vessel_type='Likely Fishing'"),
      key = key),
    error = function(e) { message("Failed: ", id, " ", yr); NULL }) # tells you which rows failed
  Sys.sleep(1) # adds time between calls to avoid hitting limit
  if (is.null(country)) NA else sum(as.numeric(country$Detections))
}

# Load existing file or perform API call (estimated time 3 hours)
raw_sar_file <- here("fishing-effort-analysis", "data", "raw_sar_file.csv")
if (file.exists(raw_sar_file)) {
  grid <- read.csv(raw_sar_file)
} else {
  grid <- expand_grid(id = eez$id, year = 2017:2025)
  grid$fish_unmatched <- mapply(get_data, grid$id, grid$year, "false")
  grid$fish_matched   <- mapply(get_data, grid$id, grid$year, "true")
  write.csv(grid, raw_sar_file, row.names = FALSE) # Save raw output from API call as a file for future use
}

# Join grid back to eez 
sar_data <- left_join(grid, eez, by = "id")

# Create lookup table using ISO_SOV1 (instead of ISO, which is a territory code)
sov_lookup <- st_read(here("fishing-effort-analysis", "data", "World_EEZ_v12_20231025", "eez_v12.shp"), quiet = TRUE) |>
  st_drop_geometry() |>
  select(id = MRGID, sov = ISO_SOV1)

# Reorg sar_data to be organized by sovereign state and not ISO territory code
sar_sov <- sar_data |>
  left_join(sov_lookup, by = "id") |>
  group_by(sov) |>
  summarise(fish_unmatched = sum(fish_unmatched),
            fish_matched   = sum(fish_matched), .groups = "drop") |>
  mutate(total = fish_unmatched + fish_matched,
         dark_vessel_prop = fish_unmatched / total)


#------------------------Vessel Presence Hours API Call------------------------------------------------


# Get data for vessel density (proxy for AIS reception quality - high density associated with poor reception quality)

# Write function
get_presence_data <- function(id) {
  output <- tryCatch(
    gfw_ais_presence(
      spatial_resolution = "LOW",
      temporal_resolution = "YEARLY",
      start_date = "2025-01-01",
      end_date = "2026-01-01",
      region = id,
      region_source = "EEZ",
      key = key),
    error = function(e) { message("Failed: ", id); NULL})
  Sys.sleep(1)
  if (is.null(output)) NA else sum(as.numeric(output$'Vessel Presence Hours'))
}

# Load existing file or perform API call (estimated time 1 hour)
raw_vessel_presence <- here("fishing-effort-analysis", "data", "raw_vessel_presence.csv")
if (file.exists(raw_vessel_presence)) {
  presence <- read.csv(raw_vessel_presence)
} else {
  presence <- data.frame(id = unique(grid$id)) # Create a df for function to populate
  presence$hours <- sapply(presence$id, get_presence_data) # Run function 
  write.csv(presence, raw_vessel_presence, row.names = FALSE) # Save raw output from API call as a file for future use
}

#------------------------Check API calls for failures------------------------------------------------


colSums(is.na(grid))                                     # failed SAR calls
sum(is.na(presence$hours))                               # failed presence calls
sum(is.na(left_join(grid, sov_lookup, by = "id")$sov))   # EEZ IDs not found in eez_v12


#------------------------Vessel Density Calculation------------------------------------------------


# Import marine regions EEZ spatial data
fp <- here("fishing-effort-analysis", "data", "World_EEZ_v12_20231025", "eez_v12.shp")
# st_layers(fp)

# Read in EEZ areas
eez_area <- st_read(fp, quiet = TRUE) |> 
  st_drop_geometry() |> 
  select(MRGID, AREA_KM2)

# Combine vessel presence with EEZs and compute density per country 
density <- presence |>
  left_join(eez_area, by = c("id" = "MRGID")) |>
  left_join(sov_lookup, by = "id") |>
  group_by(sov) |>
  summarise(density = sum(hours) / sum(AREA_KM2), .groups = "drop") |>
  mutate(log_density = log(density))


#------------------------World Governance Indicators------------------------------------------------


# Load World Bank WGI data
wgi_raw <- read.csv(here("fishing-effort-analysis", "data", "wgidataset_with_sourcedata-2026.csv"), check.names = FALSE)
# names(wgi_raw)

# Check that every country/year has only one score
wgi_raw |> 
  filter(Year >= 2017, Year <= 2025) |> 
  count(`Economy (code)`, Year) |> 
  filter(n > 1)

# Average across years
wgi_avg <- wgi_raw |> 
  filter(Year >= 2017, Year <= 2025) |> 
  mutate(estimate = suppressWarnings(as.numeric(`Governance estimate (approx. -2.5 to +2.5)`))) |> 
  group_by(sov = `Economy (code)`) |> # Checking later that this aligns with SOV codes from GFW data
  summarise(wgi = mean(estimate, na.rm = TRUE), .groups = "drop") |> 
  mutate(wgi = ifelse(is.nan(wgi), NA, wgi))
 

#------------------------GDP Per Capita WDI API Call------------------------------------------------

# Retrieve GDP per capita using World Bank WDI API 

raw_gdp_file <- here("fishing-effort-analysis", "data", "raw_gdp.csv")
if (file.exists(raw_gdp_file)) {
  gdp_raw <- read.csv(raw_gdp_file)
} else {
  gdp_raw <- WDI::WDI(indicator = "NY.GDP.PCAP.KD", start = 2017, end = 2025, extra = TRUE)
  write.csv(gdp_raw, raw_gdp_file, row.names = FALSE) # Save raw output from API call as a file for future use
}

# Find average GDP across 2017-2025
gdp <- gdp_raw |>
  filter(region != "Aggregates") |>
  group_by(sov = iso3c) |>
  summarise(gdp_mean = mean(NY.GDP.PCAP.KD, na.rm = TRUE), .groups = "drop") |>
  mutate(log_gdp = ifelse(is.nan(gdp_mean), NA, log(gdp_mean)))

# Save clean output as a file for future use
write.csv(gdp, here("fishing-effort-analysis", "output", "clean_gdp.csv"), row.names = FALSE)

#----------------------------------------------------Check SOV code matches----------------------------------------------------


# Sovereign codes in SAR data with no WGI match
setdiff(sar_sov$sov, wgi_avg$sov)

# Sovereign codes in SAR data with no GDP match
setdiff(sar_sov$sov, gdp$sov)


#----------------------------------------------------SAR dataframe for plotting----------------------------------------------------


# Combine EEZs and add proportion of unmatched/matched per year (for plotting over time, not for statistical test)
country_by_year_data <- sar_data |>
  left_join(sov_lookup, by = "id") |> 
  filter(!sov %in% c("ESH", "GIB")) |> 
  group_by(sov, year) |>
  summarise(
    fish_unmatched = sum(fish_unmatched),
    fish_matched = sum(fish_matched), .groups = "drop"
  ) |>
  mutate(total = fish_unmatched + fish_matched,
    dark_vessel_prop = fish_unmatched / (fish_unmatched + fish_matched),
    country = countrycode::countrycode(sov, "iso3c", "country.name"))

# Each row now represents SAR vessel detections across one sovereign state's EEZs for one year

# Save output as clean data for plotting in analysis
write.csv(country_by_year_data, here("fishing-effort-analysis", "output", "clean_sar_plot_data.csv"), row.names = FALSE) # can be read in later, arranged by most matched counts, filtered to top 10, and plotted 

#----------------------------------------------------Combine data for statistical model----------------------------------------------------

# One row per sovereign state, SAR counts pooled 2017-2025, joined to country-level predictors 
model_data <- sar_sov |> 
  filter(!sov %in% c("ESH", "GIB"), # Exclude Eastern Sahara and Gibralter, no WGI scores & contested
    total >= 50) |> # Filter out countries with fewer than 50 total SAR detections
  left_join(density, by = "sov") |> 
  left_join(wgi_avg, by = "sov") |> 
  left_join(gdp, by = "sov")

# Save output as clean data
write.csv(model_data, here("fishing-effort-analysis", "output", "clean_model_data.csv"), row.names = FALSE) 

# See what dropped from the model
missing_predictors <- model_data |>
  mutate(country = countrycode::countrycode(sov, "iso3c", "country.name"),
         missing = case_when(
           is.na(wgi) & is.na(log_gdp) ~ "WGI and GDP",
           is.na(wgi)                  ~ "WGI only",
           is.na(log_gdp)              ~ "GDP only")) |>
  filter(!is.na(missing)) |>
  select(sov, country, missing, total)

missing_predictors
count(missing_predictors, missing)
