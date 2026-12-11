#------------------------Function testing------------------------------------------------

#------------------------Set up------------------------------------------------

# API key
key <- gfw_auth()

# Access EEZ region IDs through GFW Context Layers API
eez <- gfw_regions(region_source = "EEZ", key = key)

# Filter EEZs to countries of interest
eez <- eez |> 
  drop_na() # Excludes EEZs that are not assigned an ISO as a result of joint/overlapping claims 

#------------------------SAR API Testing------------------------------------------------

# Test SAR API call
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

sum(as.numeric(test$Detections)); sum(as.numeric(test2$Detections))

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

# Test function
get_data(grid$id[1], grid$year[1], "false")

#------------------------Vessel Presence API Testing------------------------------------------------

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

# Test function
get_presence_data(presence$id[1])