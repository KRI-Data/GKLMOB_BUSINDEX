# Loading libraries

library(data.table)
library(geosphere)
library(lubridate)
library(readxl)
library(dplyr)
library(tidyr)

# Start timer
start_time <- Sys.time()

# Load GTFS_RT file
gtfs_rt <- read.csv("GTFS/GTFS_RT/bus_positions_2025_04-02.csv") # Change the date according to the csv files.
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

# Load GTFS_S files
bus.stop <- fread('GTFS/GTFS_S/bus_lanes_to_bus_stop_locs.csv')
routes <- fread('GTFS/GTFS_S/routes.txt', sep = ",")
stop_id <- fread('GTFS/GTFS_S/stops.txt', sep = ",")
bus.stop.sequence <- fread('GTFS/GTFS_S//stop_times.txt', sep = ",")

# Add more information on bus.stop with route_id and stop_id using joins on route_short_name and stop_name
# Select relevant columns
bus.stop <- bus.stop %>%
  left_join(routes %>% select(route_short_name, route_id), by = "route_short_name") %>%
  left_join(stop_id %>% select(stop_id, stop_name), by = "stop_name") %>%
  rename(bus_stop_id = stop_id) %>%
  select(route_id, route_short_name, stop_name, bus_stop_id, stop_lat, stop_lon)

# Filter to include only stops for routes present in GTFS_RT
bus.stop <- bus.stop[route_id %in% gtfs_rt$route_id,
                     unique(.SD),
                     by = .(route_id),
                     .SDcols = c("stop_name", "bus_stop_id", "stop_lat", "stop_lon")]
bus.stop[, stop_id := seq_len(.N), by = route_id]
bus.stop <- bus.stop %>%
  select(route_id, stop_name, bus_stop_id, stop_id, stop_lat, stop_lon)