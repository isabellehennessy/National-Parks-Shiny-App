# -----------------------------------------------------------------------------
# STA 404 Final Project - Data Preparation
# National Park Visitation
# Author: Isabelle Hennessy#
#
# This script cleans the raw National Park Service data and saves a smaller
# file (park_data.RData) that the Shiny app (app.R) loads. 

# Sources (National Park Service, via Data.gov). Download both and place them 
# in the same folder as this script:
#  - NPS Visitor Use Statistics Data Package, 2025 (Main_Data.csv):
#   https://catalog.data.gov/dataset/nps-visitor-use-statistics-data-package-2025
#  - Administrative Boundaries Centroids of National Park System Units (.gdb) 
#    (download .gdb.zip and unzip it):
#   https://catalog.data.gov/dataset/administrative-boundaries-centroids-of-national-park-system-units
# -----------------------------------------------------------------------------

# load packages
library(readr) # read_csv()
library(dplyr) # data cleaning
library(tidyr) # pivot_wider()
library(sf)    # reading map data (.gdb)

# -----------------------------------------------------------------------------
# Visitor Data
# -----------------------------------------------------------------------------
# Main_Data.csv is in "long" format: one row per park, month and statistic. 
# Columns: UnitCode, Year, Month, Statistic, Value
raw_visitor <- read_csv("Main_Data.csv")
unique(raw_visitor$Statistic) # check: list all statistic codes in the file

# Keep the 4 statistics we need and make each one its own column,
# so each row becomes one park in one month.
#   TRV  = Recreation Visits
#   TT   = Tent campers (overnight stays)
#   TRVS = RV campers (overnight stays)
#   BC   = Backcountry campers (overnight stays)
visits <- raw_visitor %>%
  filter(Statistic %in% c("TRV", "TT", "TRVS", "BC")) %>%
  mutate(Value = ifelse(Value <0, 0, Value)) %>% # negative corrections -> 0
  pivot_wider(names_from = Statistic, values_from = Value) %>%
  rename(RecreationVisits = TRV, 
         TentCampers      = TT, 
         RVCampers        = TRVS, 
         Backcountry      = BC)

head(visits) # check: first few rows
# -----------------------------------------------------------------------------
# Park Locations
# -----------------------------------------------------------------------------
# The visitor file has no park names, types, or regions, so I got them from
# the park centroids file (one point per NPS unit). 

park_centroids <- st_read("Administrative Boundary Centroids.gdb")
names(park_centroids)             # check: column names
unique(park_centroids$UNIT_TYPE)  # check: types of NPS units
unique(park_centroids$REGION)     # check: region codes

# Keep only National Parks
# New River Gorge (NERI) is labeled "National Preserve" in this file
# but became a national park in 2020, so it is added by its park code.
parks <- park_centroids %>%
  filter(UNIT_TYPE == "National Park" | UNIT_CODE == "NERI") 

# Convert coordinates to regular latitude/longitude (WGS 84),
# which the leaflet map in the app needs
parks <- st_transform(parks, 4326)

# Pull out longitude (column 1) and latitude (column 2)
coords <- st_coordinates(parks)

# Make a regular data frame with the columns needed, 
# and rename UNIT_CODE to UnitCode so it matches the visitor data
parks_df <- as.data.frame(parks) %>%
  select(-Shape) %>%
  mutate(lon = coords[, 1],
         lat = coords[, 2]) %>%
  select(UnitCode = UNIT_CODE, 
         ParkName = UNIT_NAME, 
         State    = STATE, 
         Region   = REGION, 
         lon, lat) %>%
  # replace region codes with full names for the app's menus
  mutate(Region = case_when(
    Region == "NE" ~ "Northeast", 
    Region == "MW" ~ "Midwest",
    Region == "IM" ~ "Intermountain",
    Region == "PW" ~ "Pacific West",
    Region == "NC" ~ "National Capital",
    Region == "SE" ~ "Southeast",
    Region == "AK" ~ "Alaska"
  ))

nrow(parks_df)         # check: 63 National Parks
table(parks_df$Region) # check: parks per region
head(parks_df)

# -----------------------------------------------------------------------------
# Join Visits to Park Info (keep only National Parks)
# -----------------------------------------------------------------------------
# inner_join keeps only rows whose UnitCode is in both files,
# which removes all non-National Park units (monuments, battlefields, etc.)
park_monthly <- visits %>%
  inner_join(parks_df, by = "UnitCode")

# Replace any missing values with 0
# (some parks do not report every statistic every month)
park_monthly <- park_monthly %>%
  mutate(RecreationVisits = ifelse(is.na(RecreationVisits), 0, RecreationVisits),
         TentCampers      = ifelse(is.na(TentCampers), 0, TentCampers),
         RVCampers        = ifelse(is.na(RVCampers), 0, RVCampers),
         Backcountry      = ifelse(is.na(Backcountry), 0, Backcountry))


# -----------------------------------------------------------------------------
# Yearly Totals
# -----------------------------------------------------------------------------
# Add up the 12 months for each park and year
# (used by the map, trends, and fastest-growing tabs)
park_yearly <- park_monthly %>%
  group_by(UnitCode, ParkName, State, Region, lon, lat, Year) %>%
  summarise(RecreationVisits = sum(RecreationVisits),
            TentCampers      = sum(TentCampers),
            RVCampers        = sum(RVCampers),
            Backcountry      = sum(Backcountry),
            .groups = "drop")

# -----------------------------------------------------------------------------
# Save Files for Shiny App
# -----------------------------------------------------------------------------
# Both datasets are saved in one RData file that app.R loads
save(park_monthly, park_yearly, file = "park_data.RData")

# -----------------------------------------------------------------------------
# Final Data Checks
# -----------------------------------------------------------------------------
n_distinct(park_yearly$UnitCode) # 63 Parks
range(park_yearly$Year)          # 1979 to 2025
nrow(park_monthly)               # 34,907 rows
  