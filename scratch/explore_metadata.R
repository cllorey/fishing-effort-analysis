
# Load libraries
library(tidyverse)
library(sf)
library(tmap)
library(gfwr) # Installed package per gfwr documentation


# Looking at SAR detections from top 10 fishing countries 
key <- gfw_auth()

# Access EEZ region IDs through GFW Context Layers API
eez <- gfw_regions(region_source = "EEZ", key = gfw_auth())

# Create vector of ISO country codes for countries of interest 
my_iso <- c("CHN", "IDN", "IND", "VNM", "USA", "JPN", "PRK", "THA", "KOR", "MYS")

# Filter EEZs to countries of interest 
my_eez <- eez |> 
  filter(iso %in% my_iso) |> 
  subset(id != 8333.00) # Exclude Andaman and Nicobar


# Accessing SAR data

# Test function 
test <- gfw_sar_vessel_detections(
  spatial_resolution = "LOW", 
  temporal_resolution = "YEARLY",
  start_date = "2023-01-01", 
  end_date = "2024-01-01", # Use Jan 1 of following year as end date is excluded 
  region = my_eez$id[1], # This looks at Thailand
  region_source = "EEZ",
  filter_by = "matched='false' AND neural_vessel_type='Likely Fishing'", # note, documentation says "Likely fishing" but F needs to be capitalized 
  key = key, 
  print_request = TRUE
)
str(test)
sum(test$Detections)

# Check if low or high resolution matters 
test2 <- gfw_sar_vessel_detections(
  spatial_resolution = "HIGH", 
  temporal_resolution = "YEARLY",
  start_date = "2023-01-01", 
  end_date = "2024-01-01",
  region = my_eez$id[1], # This looks at Thailand
  region_source = "EEZ",
  filter_by = "matched='false' AND neural_vessel_type='Likely Fishing'", # note, documentation says "Likely fishing" but F needs to be capitalized 
  key = key, 
  print_request = TRUE
)
sum(test$Detections)

# Turn into function for additional tests 
test_fun <- function(filter = NULL) {
  out <- gfw_sar_vessel_detections(
    spatial_resolution = "LOW", temporal_resolution = "YEARLY",
    start_date = "2023-01-01", end_date = "2024-01-01",
    region = my_eez$id[1], region_source = "EEZ", 
    filter_by = filter, key = key)
  sum(as.numeric(out$Detections))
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
  country <- gfw_sar_vessel_detections(
    spatial_resolution = "LOW",
    temporal_resolution = "YEARLY",
    start_date = paste0(yr, "01-01"),
    end_date = paste0(yr + 1, "01-01"),
    region = id, 
    region_source = "EEZ",
    filter_by = paste0("matched='", matched, "' AND neural_vessel_type='Likely Fishing'"),
    key = key)
  Sys.sleep(1) # adds time between calls to not hit limit
  if (is.null(country)) NA else sum(as.numeric(country$Detections))
}

# Create grid to apply function over
grid <- expand_grid(id = my_eez$id, year = 2017:2025)

# Apply function to retrieve unmatched fishing vessels per country and year


# Apply function to retrieve matched fishing vessels per country and year



# Old spaghetti -----------------------------------------------------------


# Import marine regions EEZ/IHO spatial data
fp <- "/home/clorey/MEDS/eds222/fishing-effort-analysis/data/Intersect_EEZ_IHO_v5_20241010/Intersect_EEZ_IHO_v5_20241010.shp"
st_layers(fp)

# Look at columns
names(st_read(fp, query = "SELECT * FROM \"Intersect_EEZ_IHO_v5_20241010\" LIMIT 1", quiet = TRUE))

us <- st_read(fp, quiet = TRUE,
  query = "SELECT * FROM \"Intersect_EEZ_IHO_v5_20241010\" WHERE ISO_TER1 = 'USA'") |> # ISO_TER1 only includes US, AK, HI, not overseas territories
  st_make_valid()

# Check crs (should be 4326, which is what GFW uses)
st_crs(us)

# Look at marine regions
unique(us$MarRegion)

# Filter for areas of interest: Atlantic, Pacific, and Gulf (GFW already has HI and AK polygons) 
us_aoi <- us |> 
  filter(MarRegion == "United States part of the North Pacific Ocean" | MarRegion == "United States part of the North Atlantic Ocean" | MarRegion == "United States part of the Gulf of Mexico")

# Check shape
tm_shape(us_aoi) +
  tm_polygons()

