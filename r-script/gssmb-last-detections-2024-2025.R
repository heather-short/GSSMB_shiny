# clean-GSSMB-last-detections
# H. Short
# 2026-11-19 12:47:54
# -----------------------------------------------------------------------------------------------------------
# load packages
library(tidyverse)
library(leaflet)
library(leaflet.extras)

# -------------------------------------------------------------------------------
# load in data
dat_fish_receivers = readRDS("clean-data/calfishtrack/2024_2025_errdap_detections.rds")

release_dates = read.csv("clean-data/releases/release_date_rectangles.csv") %>% 
                mutate(start = mdy(start),
                      end = mdy(end), 
                      water_year = as.factor(water_year), 
                      block = as.factor(block))
  
# -------------------------------------------------------------------------------
# pull out fish info
fish_sub = dat_fish_receivers %>% 
  distinct(water_year, tag_id_hex, fish_type, fish_length, fish_weight, fish_release_date, release_location) %>% 
  rename(fish_release_datetime = fish_release_date) %>% 
  # create new column just for date
  mutate(release_date = as.Date(fish_release_datetime, tz = "UTC")) %>% 
  # join in release_date_rectangles to add blocks
  left_join(release_dates, by = join_by(between(release_date, start, end)))

# pull out receiver info
receivers_sub = dat_fish_receivers %>% 
  group_by(location) %>% 
  summarize(receiver_general_latitude = first(receiver_general_latitude),
            receiver_general_longitude = first(receiver_general_longitude))

# pull out detections
detections = dat_fish_receivers %>% 
  select(water_year, tag_id_hex, location, detection_count, first_time, last_time) %>% 
  left_join(fish_sub %>% 
            select(tag_id_hex, block), by = "tag_id_hex")
  

# -----------------------------------------------------------------------------------------------------------
# create detection order df
detection_order = detections %>% 

  # order by tag_id_hex and the first time the fish were detected - keeps all detections from a fish together and in chronological order
  arrange(water_year, tag_id_hex, first_time) %>% 
  
  # group by tag_id_hex
  group_by(tag_id_hex) %>% 
  
  # add a count/order of visits to the unique receiver visits
  mutate(order_of_visits = as.integer(cumsum(location != lag(location, default = first(location)))),
          
         # change data type of detection_count
         detection_count = as.integer(detection_count)) %>% 
  
  # now group by these to keep the columns linked
  group_by(water_year, block, tag_id_hex, order_of_visits, location) %>% 
  
  # count how many detections occurred at each receiver_location/visit, pick the first and last time of each visit
  summarize(detection_count = sum(detection_count), 
            first_time = min(first_time), 
            last_time = max(last_time),

            # drop the groups so the final df isn't grouped
           .groups = "drop") %>% 
  
  # rearrange by tag_id_hex and first_time to keep detections from a fish together and in chronological order
  arrange(water_year, tag_id_hex, first_time)

# add last_location in detection_order df
detection_order = detection_order %>% 
  arrange(water_year, block, tag_id_hex, last_time) %>% 
  group_by(tag_id_hex) %>% 

  # pull last receiver_location and assign to new column
  mutate(last_location = last(location)) %>% 
  ungroup()

# -------------------------------------------------------------------------------
# separate out the water years
det_24 = detection_order %>% 
  filter(water_year == "2024")

det_25 = detection_order %>% 
  filter(water_year == "2025")

# -------------------------------------------------------------------------------
# create new df with one row per tag_id_hex and last_location
last_loc_24 = det_24 %>% 

  # pull one row per tag_id_hex and last_location
  distinct(water_year,block, tag_id_hex, last_location) %>% 
  
  # merge the receivers df in to get lat/long of receiver locations
  merge(receivers_sub, by.x = "last_location", by.y = "location") %>% 
  
  # group by the last_location
  group_by(last_location) %>% 
  
  # count how many fish ended at each last_location
  mutate(count = n()) %>% 
  ungroup()

# make a summary df to just see locations and counts
last_loc_summary_24 = last_loc_24 %>% 
  distinct(last_location, count)

saveRDS(last_loc_summary_24, "clean-data/calfishtrack/2024_last_loc_summary.rds")

last_loc_25 = det_25 %>% 

  # pull one row per tag_id_hex and last_location
  distinct(tag_id_hex, last_location) %>% 
  
  # merge the receivers df in to get lat/long of receiver locations
  merge(receivers_sub, by.x = "last_location", by.y = "location") %>% 
  
  # group by the last_location
  group_by(last_location) %>% 
  
  # count how many fish ended at each last_location
  mutate(count = n()) %>% 
  ungroup()

# make a summary df to just see locations and counts
last_loc_summary_25 = last_loc_25 %>% 
  distinct(last_location, count)

saveRDS(last_loc_summary_25, "clean-data/calfishtrack/2025_last_loc_summary.rds")

# -------------------------------------------------------------------------------
# save files
write_csv(last_loc, "clean-data/calfishtrack/2024_2025_last_locations.csv")
saveRDS(last_loc, "clean-data/calfishtrack/2024_2025_last_locations.rds")

# -------------------------------------------------------------------------------



# map last locations
leaflet(last_loc_24) %>% 
  addTiles() %>% 
  addProviderTiles("Stadia.StamenTerrain") %>% 
  setView(lng = -121.51, lat = 38.24, zoom = 10) %>% 
  addHeatmap(lng = ~receiver_general_longitude,
           lat = ~receiver_general_latitude,
           intensity = ~count,
           radius = 30,
           blur = 20,
           max = max(last_loc_24$count),  # now scaled to your actual data range
           minOpacity = 0.3) %>% 
  addMarkers(lng = ~receiver_general_longitude,
             lat = ~receiver_general_latitude,
             popup = ~last_location,
             label = ~paste("Count:", count))

leaflet(last_loc_25) %>% 
  addTiles() %>% 
  addProviderTiles("Stadia.StamenTerrain") %>% 
  setView(lng = -121.51, lat = 38.24, zoom = 10) %>% 
  addHeatmap(lng = ~receiver_general_longitude,
           lat = ~receiver_general_latitude,
           intensity = ~count,
           radius = 30,
           blur = 20,
           max = max(last_loc_25$count),  # now scaled to your actual data range
           minOpacity = 0.3) %>% 
  addMarkers(lng = ~receiver_general_longitude,
             lat = ~receiver_general_latitude,
             popup = ~last_location,
             label = ~paste("Count:", count))
