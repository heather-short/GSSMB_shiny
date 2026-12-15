# How to download autonomous receiver detection data into R from CalFishTrack
# H. Short - modified from Cyril Michel
# 2026-11-17 13:58:17
# -------------------------------------------------------------------------------
# load packages
library(tidyverse)
library(rerddap)

# clear cache to get most updated data
cache_delete_all()
# -------------------------------------------------------------------------------
# download the tagged fish dataset
fish <- tabledap('FED_JSATS_taggedfish', url = "https://oceanview.pfeg.noaa.gov/erddap/")

# format release datetime field
fish$fish_release_date <- as.POSIXct(fish$fish_release_date, "%m/%d/%Y %H:%M:%S", tz = "Etc/GMT+8")

# -------------------------------------------------------------------------------
# download receiever data
receivers <- tabledap('FED_JSATS_receivers', url = "https://oceanview.pfeg.noaa.gov/erddap/")

# -------------------------------------------------------------------------------
# download detection data
# study_ids can be found using the study_id drop down at this data download link: https://oceanview.pfeg.noaa.gov/erddap/tabledap/FED_JSATS_detects.html

# GSSMB 2024
dat_2024 <- tabledap('FED_JSATS_detects', 
                     url = "https://oceanview.pfeg.noaa.gov/erddap/", 
                     'study_id="Georg_Sl_Barrier_2024"')

# add in water year column
dat_2024 = dat_2024 %>% 
  mutate(water_year = ("2024")) %>% 
  rename(receiver_location.x = receiver_general_location)

# GSSMB 2025
dat_2025 <- tabledap('FED_JSATS_detects', 
                     url = "https://oceanview.pfeg.noaa.gov/erddap/", 
                     'study_id="Georg_Sl_Barrier_2025"')

# add in water year column
dat_2025 = dat_2025 %>% 
  mutate(water_year = ("2025")) %>% 
  rename(receiver_location.x = receiver_general_location)

# merge both dfs together 
dat = rbind(dat_2024, dat_2025) %>% 
  rename(location = receiver_location.x)

# -------------------------------------------------------------------------------
#format times
dat$first_time <- as.POSIXct(dat$first_time, origin = '1970-01-01', format = "%Y-%m-%d %H:%M:%OS", tz = "Etc/GMT+8")
dat$last_time <- as.POSIXct(dat$last_time, origin = '1970-01-01', format = "%Y-%m-%d %H:%M:%OS", tz = "Etc/GMT+8")

# merge detections with tagging data
dat_fish = merge(dat, fish, by = c("study_id", "fish_id"))

# merge receiver data in
dat_fish_receivers = merge(dat_fish, receivers, by = "dep_id")

# write files
write_csv(dat_fish_receivers, "clean-data/calfishtrack/2024_2025_errdap_detections.csv")
saveRDS(dat_fish_receivers, "clean-data/calfishtrack/2024_2025_errdap_detections.rds")

# -------------------------------------------------------------------------------