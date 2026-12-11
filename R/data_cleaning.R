# GFW 4Wings API calls to retrieve global SAR detections and vessel presence 

# Load libraries
library(tidyverse)
library(gfwr)
library(sf)
library(here)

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

# Create grid to apply function over
grid <- expand_grid(id = eez$id, year = 2017:2025)

# Test function
get_data(grid$id[1], grid$year[1], "false")

# Apply function to retrieve unmatched (matched=false) fishing vessels per country and year
grid$fish_unmatched <- mapply(get_data, grid$id, grid$year, "false")

# Apply function to retrieve matched (matched=true) fishing vessels per country and year
grid$fish_matched <- mapply(get_data, grid$id, grid$year, "true")

# Save raw output from API call as a file for future use
write.csv(grid, "raw_sar_counts_all_countries.csv", row.names = FALSE) # can be read in later as `grid <- read.csv("raw_counts.csv")`

# Join grid back to eez 
sar_data <- full_join(grid, eez, by = "id")

# Combine EEZs and add proportion of unmatched/matched (for plotting over time, not for statistical test)
# COME BACK TO THIS SO IT IS ISO_SOV1 AND NOT ISO
country_by_year_data <- sar_data |>
  group_by(iso, year) |>
  summarise(
    fish_unmatched = sum(fish_unmatched),
    fish_matched = sum(fish_matched), .groups = "drop"
  ) |>
  mutate(dark_vessel_prop = fish_unmatched / (fish_unmatched + fish_matched))
# Each row now represents SAR vessel detections of one country's EEZ for one year and can be used for plots 

# Save output as clean data for plotting in analysis
write.csv(country_by_year_data, "clean_sar_plot_data.csv", row.names = FALSE) # can be read in later as `df <- read.csv("clean_data.csv")`, arranged by most matched counts, filtered to top 10, and plotted 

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

density <- presence |> 
  left_join(eez_area, by = c("id" = "MRGID")) |> 
  left_join(distinct(sar_data, id, iso), by = "id") |> 
  group_by(iso) |> 
  summarise(density = sum(hours) / sum(AREA_KM2)) |> 
  mutate(log_density = log(density))

### REALIZED ISO is a territory code. Need to combine everything into sovereign states using ISO_SOV1
sov_lookup <- st_read(here("fishing-effort-analysis", "data", "World_EEZ_v12_20231025", "eez_v12.shp"), quiet = TRUE) |>
  st_drop_geometry() |>
  select(id = MRGID, sov = ISO_SOV1)

# Combine vessel presence with EEZs and compute density per country 
density <- presence |>
  left_join(eez_area, by = c("id" = "MRGID")) |>
  left_join(sov_lookup, by = "id") |>
  group_by(sov) |>
  summarise(density = sum(hours) / sum(AREA_KM2), .groups = "drop") |>
  mutate(log_density = log(density))

#------------------------World Governance Indicators------------------------------------------------


# Load World Bank WGI data
# Need to get 'Economy (code)' to match ISO_SOV1 convention 
# Need to average across years
wgi <- read.csv(here("data", "wgidataset_with_sourcedata-2026.csv")) |> 
  filter(Year >= 2017, Year <= 2025)


# Get GDP per capita using World Bank WDI API 
# run install.packages("WDI") in the console 
gdp <- WDI::WDI(indicator = "NY.GDP.PCAP.KD", start = 2017, end = 2025, extra = TRUE) |> 
  filter(region != "Aggregates") |> 
  group_by(iso3c) |> 
  summarise(gdp_mean = mean(NY.GDP.PCAP.KD, na.rm = TRUE)) |> 
  mutate(log_gdp = ifelse(is.nan(gpd_mean), NA, log(gdp_mean))) |> 
  rename(iso = iso3c)



#----------------------------------------------------COMBINING EVERYTHING----------------------------------------------------
# Reorg sar_data to be organized by sovereign state and not ISO territory code
sar_sov <- sar_data |>
  left_join(sov_lookup, by = "id") |>
  group_by(sov) |>
  summarise(fish_unmatched = sum(fish_unmatched),
            fish_matched   = sum(fish_matched), .groups = "drop") |>
  mutate(total = fish_unmatched + fish_matched,
         dark_vessel_prop = fish_unmatched / total)

# Combine EEZs of the same country and year and add proportion of unmatched/matched (for plotting, not for statistical test) 
model_data <- sar_data |> 
  group_by(iso) |> 
  summarise(
    fish_unmatched = sum(fish_unmatched),
    fish_matched = sum(fish_matched), .groups = "drop"
  ) |> 
  mutate(dark_vessel_prop = fish_unmatched / (fish_unmatched + fish_matched))

# FILTER OUT COUNTRIES WITH FEWER THAN 50 TOTAL SAR DETECTIONS PER YEAR, INCL IN ASSUMPTIONS
model_data <- model_data |>
  mutate(total = fish_unmatched + fish_matched) |>
  filter(total >= 50)

model_data <- sar_sov |>
  left_join(density_sov, by = "sov") |>
  left_join(wgi_avg, by = c("sov" = "iso")) |>
  left_join(gdp,     by = c("sov" = "iso"))

# ONCE I HAVE EVERYTHING FOR SAR, WGI, GDP, VESSEL DENSITY IN ONE DF, save output as clean data
write.csv(country_sar_data, "clean_country_all_years_sar.csv", row.names = FALSE) # can be read in later as `df <- read.csv("clean_data.csv")`