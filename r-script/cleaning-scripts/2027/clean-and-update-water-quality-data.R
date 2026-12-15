# script to clean current water quality data and bind with historical
# H. Short
# 2026-12-03 14:48:26
# -------------------------------------------------------------------------------
# load packages
library(tidyverse)
library(janitor)
library(lubridate)
library(dataRetrieval)

# -------------------------------------------------------------------------------
# read in data
hist = readRDS("clean-data/water-quality/2024-2026/historical_water_quality.rds")

# -------------------------------------------------------------------------------
# create release water quality data

# create a lookup table for the stations and sensors of interest
stations_parameters = tibble::tribble(~station_id,         ~p_code,
                                      "USGS-11447650",     "00060", 
                                      "USGS-11447650",     "72137",
                                      "USGS-11447650",     "00010",
                                      "USGS-11447650",     "63680",) 

# create a lookup table to give the p_code meaning
parameter_lookup = tibble::tribble(~p_code,      ~value_type,    ~units,
                                   "00060",      "Discharge",    "cfs",
                                   "72137", "Discharge, tidally filtered", "cfs",
                                   "00010", "Temperature",       "deg C",
                                   "63680", "Turbidity",         "FNU")

# create a lookup table to give the station_id meaning
station_lookup = tibble::tribble(~station_id,      ~location,
                                 "USGS-11447650",  "Sacramento River at Freeport")

# -------------------------------------------------------------------------------
# create USGS retrieve function
get_USGS_data <- function(monitoring_location_id, parameter_code, start_date, end_date) {
  
  df <- read_waterdata_continuous(monitoring_location_id = monitoring_location_id,
                                  parameter_code = parameter_code, 
                                  time = c(start_date, end_date)) %>% 
            mutate(station_id = monitoring_location_id,
                   p_code = parameter_code)
  
  return(df)
  
} # end function

# run function -------------------------------------------------------------------------------
# set start and end dates
start_date = "2026-11-01"
end_date = "2026-12-15"

# create df -- you should not need to edit this
usgs_download = stations_parameters %>% 
  mutate(data = map2(station_id, p_code, 
                     ~ possibly(get_USGS_data, otherwise = NULL)(.x, .y, start_date, end_date))) %>% 
  select(-station_id, -p_code) %>% 
  unnest(data)

# -------------------------------------------------------------------------------
# clean up the new df and add more info

# bind dataframe with lookup tables
usgs_download = usgs_download %>% 
  left_join(parameter_lookup, by = "p_code") %>% 
  left_join(station_lookup, by = "station_id")

# clean up df
usgs_download_clean = usgs_download %>% 
  arrange(time) %>% 
  distinct(parameter_code, time, .keep_all = TRUE) %>% 
  mutate(downloaded_from = "USGS", # makes a new column to show that this data was downloaded from USGS
         
         # edit this to reflect the dates you chose
         water_year = "2027") %>% 
  
  rename(datetime = time) %>% 
  
  # selects and reorders columns
  select(downloaded_from, station_id, location, water_year, datetime, value, value_type, units) 

# -------------------------------------------------------------------------------
# create a test plot
ggplot(usgs_download_clean, aes(x = datetime, y = value, color = value_type)) + 
  facet_grid(rows = vars(value_type), cols = vars(location), scales = "free_y") +
  geom_line(linewidth = 1.2)

# -------------------------------------------------------------------------------
# bind current and historical water quality data
merged = rbind(hist, usgs_download_clean)

# -------------------------------------------------------------------------------
# save data to files
# write to csv
write_csv(merged, "clean-data/water-quality/2027/water_quality_data_updated_12.14.2026.csv")

# write to rds
saveRDS(merged, "clean-data/water-quality/2027/water_quality_data_updated_12.14.2026.rds")

# save directly to gssmb-shiny-app
saveRDS(merged, "C:/Users/Hbell/Projects/gssmb-shiny-app/data/water_quality_data_updated_12.14.2026.rds")
