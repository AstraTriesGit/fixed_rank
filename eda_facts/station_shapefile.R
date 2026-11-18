# =============================================================================
# (continued from cgwb.R)
# Append geographical info to the dataset so far.
# =============================================================================

library(readr)
library(sf)
library(dplyr)

# so far
cgwb <- read_csv("data/CGWB_post_cgwb_seasonal.csv")

# switch between cleaned shapefile and original shapefile
# gwl_stations <- read_sf("data/GWL_Station/GroundwaterLevel_Station.shp")
gwl_stations <- read_sf("data/GWL_Stations_Within_bounds/GWL_Stations_Within_bounds.shp") # fixed file

# map of ALL stations in India, not just CGWB
png("plots/gwlstations.png",
    width = 1500, height = 1500, units = "px")
plot(st_geometry(gwl_stations), main = "Groundwater Level Stations")
dev.off()

# get stations in CGWB's network
# remove attributes with only NAs, duplicated info with cgwb.csv
gwl_stations <- gwl_stations %>%
  filter(agency_nam == "CGWB") %>%
  select(station_co, lat, long, telemetry, agency_nam,
         agency_id, created_da, geometry
  ) %>%
  rename(station_code = station_co)

# CGWB stations plot
png("plots/CGWB_stations.png",
    width = 1500, height = 1500, units = "px")
plot(st_geometry(gwl_stations), main = "Groundwater Level Stations")
dev.off()

# do that spatial join, son
cgwb_joined <- gwl_stations %>%
  left_join(cgwb, by = "station_code")

# Note on using left join on gwl_stations with cgwb (non-commutative)
# despite using the post-filters shapefile, all the CGWB stations were mapped to some location.
# but other fields will have nulls (reading, timestamp, etc.)
sum(st_is_empty(cgwb_joined))
sum(is.na(cgwb_joined$reading))

# just remove the missing fields
cgwb_joined <- cgwb_joined %>%
  filter(!is.na(reading))
sum(is.na(cgwb_joined$fake_timestamp))
sum(st_is_empty(cgwb_joined))

# write it to a superior file format
st_write(cgwb_joined, "data/gpkg/CGWB_seasonal.gpkg", append = FALSE)
