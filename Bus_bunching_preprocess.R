# Loading libraries

library(data.table)
library(geosphere)
library(lubridate)
library(readxl)
library(dplyr)

# Start timer
start_time <- Sys.time()

# Load GTFS_RT file
gtfs_rt <- read.csv("GTFS/GTFS_RT/bus_positions_2025_04-02.csv")
gtfs_rt <- as.data.table(gtfs_rt)
gtfs_rt <- gtfs_rt[, start_time_sec := hour(hms(start_time)) * 3600 +
                       minute(hms(start_time)) * 60 +
                       second(hms(start_time))]
gtfs_rt[, shift_id := 1 + cumsum(start_time_sec != shift(start_time_sec, type = "lag", fill = first(start_time_sec))), 
         by = .(route_id, vehicle_id)]

# Add gps_id per vehicle per route
gtfs_rt[, gps_id := seq_len(.N), by = .(route_id, vehicle_id, shift_id)]

# 'start_time_sec': Convert 'start_time' to total seconds since 00:00:00 (military time).
# 'shift_id': Within each (route_id, vehicle_id) group,identify distinct shift by assign an increasing number 
# each time 'start_time_sec' changes.
# 'gps_id': Assign a sequential row number within each (route_id, vehicle_id, shift_id) group.