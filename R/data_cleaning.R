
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
  drop_na() # Excludes EEZs that are not assigned an ISO as a result of joint/overlapping claims 

# Test API call
test <- gfw_sar_vessel_detections(
  spatial_resolution = "LOW", 
  temporal_resolution = "YEARLY",
  start_date = "2023-01-01", 
  end_date = "2024-01-01", # Use Jan 1 of following year as end date is excluded 
  region = eez$id[1],
  region_source = "EEZ",
  filter_by = "matched='false' AND neural_vessel_type='Likely Fishing'", # note, documentation says "Likely fishing" but F needs to be capitalized 
  key = key, 
  print_request = TRUE
)
str(test)
sum(test$Detections)

# Check if low or high resolution matters (it does not) 
test2 <- gfw_sar_vessel_detections(
  spatial_resolution = "HIGH", 
  temporal_resolution = "YEARLY",
  start_date = "2023-01-01", 
  end_date = "2024-01-01",
  region = eez$id[1],
  region_source = "EEZ",
  filter_by = "matched='false' AND neural_vessel_type='Likely Fishing'", # note, documentation says "Likely fishing" but F needs to be capitalized 
  key = key, 
  print_request = TRUE
)
sum(test$Detections)

# Turn API call into a function for additional tests 
test_fun <- function(filter = NULL) {
  testing <- gfw_sar_vessel_detections(
    spatial_resolution = "LOW", temporal_resolution = "YEARLY",
    start_date = "2023-01-01", end_date = "2024-01-01",
    region = eez$id[1], region_source = "EEZ", 
    filter_by = filter, key = key)
  sum(as.numeric(testing$Detections))
}
test_fun()

# Ensure that the 'Likely Fishing' classification also applies to matched vessels 
test_fun(filter = "matched='true' AND neural_vessel_type='Likely Fishing'")
test_fun(filter = "matched='true'")

# Test the dark vessel share for a single country
unmatched <- test_fun(filter = "matched='false' AND neural_vessel_type='Likely Fishing'")
matched <- test_fun(filter = "matched='true'  AND neural_vessel_type='Likely Fishing'")
# Calculate proportion
unmatched / (unmatched + matched)

# Build API call function for data from all countries 2017-2025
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

raw_sar_file <- here("fishing-effort-analysis", "data", "raw", "raw_sar_counts_all_countries.csv")
if (file.exists(raw_sar_file)) {
  grid <- read.csv(raw_sar_file)
} else {
  grid <- expand_grid(id = eez$id, year = 2017:2025)
  grid$fish_unmatched <- mapply(get_data, grid$id, grid$year, "false")
  grid$fish_matched   <- mapply(get_data, grid$id, grid$year, "true")
  write.csv(grid, raw_sar_file, row.names = FALSE) # Save raw output from API call as a file for future use
}

# Create grid to apply function over
grid <- expand_grid(id = eez$id, year = 2017:2025)

# Test function
get_data(grid$id[1], grid$year[1], "false")

# Apply function to retrieve unmatched (matched=false) fishing vessels per country and year
grid$fish_unmatched <- mapply(get_data, grid$id, grid$year, "false")

# Apply function to retrieve matched (matched=true) fishing vessels per country and year
grid$fish_matched <- mapply(get_data, grid$id, grid$year, "true")

# Save raw output from API call as a file for future use
write.csv(grid, "raw_sar_file.csv", row.names = FALSE) # can be read in later as `grid <- read.csv("raw_counts.csv")`

# Join grid back to eez 
sar_data <- full_join(grid, eez, by = "id")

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
# Test API call 
test_pres <- gfw_ais_presence(
  spatial_resolution = "LOW", 
  temporal_resolution = "YEARLY",
  start_date = "2025-01-01", 
  end_date = "2026-01-01", # 2025, most recent full year
  region = grid$id[1], 
  region_source = "EEZ", 
  key = key
)
str(test_pres) # column name `Vessel Presence Hours`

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

# Create a df for function to populate
presence <- data.frame(id = unique(grid$id))

# Test function
get_presence_data(presence$id[1])

# Run function 
presence$hours <- sapply(presence$id, get_presence_data)

# Save raw output from API call as a file for future use
write.csv(presence, "raw_vessel_presence.csv", row.names = FALSE)


#------------------------Vessel Density Calculation------------------------------------------------


# Import marine regions EEZ/IHO spatial data
fp <- here("fishing-effort-analysis", "data", "World_EEZ_v12_20231025", "eez_v12.shp")
st_layers(fp)

# Read in EEZ areas
eez_area <- st_read(here("fishing-effort-analysis", "data", "World_EEZ_v12_20231025","eez_v12.shp")) |> 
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
names(wgi_raw)

# Check that every country-year has only one score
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
gdp <- WDI::WDI(indicator = "NY.GDP.PCAP.KD", start = 2017, end = 2025, extra = TRUE) |> 
  filter(region != "Aggregates") |> 
  group_by(sov = iso3c) |> 
  summarise(gdp_mean = mean(NY.GDP.PCAP.KD, na.rm = TRUE), .groups = "drop") |> 
  mutate(log_gdp = ifelse(is.nan(gdp_mean), NA, log(gdp_mean)))

# Save raw output from API call as a file for future use
write.csv(gdp, "raw_gdp.csv", row.names = FALSE)


#----------------------------------------------------Check SOV code matches----------------------------------------------------


# Sovereign codes in SAR data with no WGI match
setdiff(sar_sov$sov, wgi_avg$sov)

# Sovereign codes in SAR data with no GDP match
setdiff(sar_sov$sov, gdp$sov)


#----------------------------------------------------SAR dataframe for plotting----------------------------------------------------


# Combine EEZs and add proportion of unmatched/matched per year (for plotting over time, not for statistical test)
country_by_year_data <- sar_data |>
  left_join(sov_lookup, by = "id") |> 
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
write.csv(country_by_year_data, "clean_sar_plot_data.csv", row.names = FALSE) # can be read in later, arranged by most matched counts, filtered to top 10, and plotted 

#----------------------------------------------------Combine data for statistical model----------------------------------------------------

# One row per sovereign state, SAR counts pooled 2017-2025, joined to country-level predictors 
model_data <- sar_sov |> 
  filter(!sov %in% c("ESH", "GIB"),
    total >= 50) |> # Filter out countries with fewer than 50 total SAR detections per year
  left_join(density, by = "sov") |> 
  left_join(wgi_avg, by = "sov") |> 
  left_join(gdp, by = "sov")

# Save output as clean data
write.csv(model_data, "clean_model_data.csv", row.names = FALSE) 


# See what dropped from the model
dropped <- model_data |>
  mutate(country = countrycode::countrycode(sov, "iso3c", "country.name"),
         missing = case_when(
           is.na(wgi) & is.na(log_gdp) ~ "WGI and GDP",
           is.na(wgi)                  ~ "WGI only",
           is.na(log_gdp)              ~ "GDP only")) |>
  filter(!is.na(missing)) |>
  select(sov, country, missing, total)

dropped
count(dropped, missing)
