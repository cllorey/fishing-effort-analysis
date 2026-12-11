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

# SAVE CHECKPOINT
write.csv(grid, "raw_counts_unmatchedONLY_all_countries.csv", row.names = FALSE)

# Apply function to retrieve matched (matched=true) fishing vessels per country and year
grid$fish_matched <- mapply(get_data, grid$id, grid$year, "true")

# Save raw output from API call as a file for future use
write.csv(grid, "raw_sar_counts_all_countries.csv", row.names = FALSE) # can be read in later as `grid <- read.csv("raw_counts.csv")`

# Join grid back to eez 
sar_data <- full_join(grid, eez, by = "id")

# Combine EEZs of the same country and add proportion of unmatched/matched (for plotting, not for statistical test) 
country_year <- sar_data |> 
  group_by(iso, year) |> 
  summarise(
    fish_unmatched = sum(fish_unmatched),
    fish_matched = sum(fish_matched), .groups = "drop"
  ) |> 
  mutate(dark_vessel_prop = fish_unmatched / (fish_unmatched + fish_matched))

# Each row now represents SAR vessel detections of one country's EEZ for one year 

# Save output as clean data
write.csv(country_year, "clean_data.csv", row.names = FALSE) # can be read in later as `df <- read.csv("clean_data.csv")`




# Get data for vessel density (proxy for AIS reception quality - high density associated with poor reception quality)

?gfw_ais_presence() # check args and update test call/function accordingly 

# Test API call 
test_pres <- gfw_ais_presence(
  spatial_resolution = "LOW", temporal_resolution = "YEARLY",
  start_date = "2024-01-01", end_date = "2025-01-01",
  region = grid$id[1], region_source = "EEZ", key = key)
str(test_pres) # check column name for hours to put into function below

# Write function
get_presence_data <- function(id) {
  output <- tryCatch(
    gfw_ais_presence(
      spatial_resolution = "LOW",
      temporal_resolution = "YEARLY",
      start_date = "2024-01-01",
      end_date = "2025-01-01",
      region = id,
      region_source = "EEZ",
      key = key),
    error = function(e) { message("Failed: ", id); NULL})
  Sys.sleep(1)
  if (is.null(out)) NA else sum(as.numeric(output$'Vessel Presence Hours')) # update column name to be accurate after test function 
}

# Create a df for function to populate
presence <- data.frame(id = unique(grid$id))

# Run function 
presence$hours <- sapply(presence$id, get_presence_data)

# Save raw output from API call as a file for future use
write.csv(presence, "raw_vessel_presence.csv", row.names = FALSE)

# GET EEZ DATA

# Import marine regions EEZ/IHO spatial data
fp <- "/home/clorey/MEDS/eds222/fishing-effort-analysis/data/Intersect_EEZ_IHO_v5_20241010/Intersect_EEZ_IHO_v5_20241010.shp"
st_layers(fp)

# Look at columns
names(st_read(fp, query = "SELECT * FROM \"Intersect_EEZ_IHO_v5_20241010\" LIMIT 1", quiet = TRUE))

# Read in
eez_area <- st_read(here("data", "Intersect_EEZ_IHO_v5_20241010","Intersect_EEZ_IHO_v5_20241010.shp")) |> 
  st_drop_geometry() |> 
  select(MRGID, AREA_KM2) # Check column names before running 


# Combine vessel presence with EEZs and compute density 
# CHECK THAT GFW ID and MGRID ID MATCHES FIRST, IT SHOULD. ALSO CHECK COLUMN NAMES
density <- presence |> 
  left_join(eez_area, by = c("id" = "MGRID")) |> 
  left_join(distinct(grid, id, iso), by = "id") |> 
  group_by(iso) |> 
  summarise(density = sum(hours) / sum (AREA_KM2)) |> 
  mutate(log_density = log(density))