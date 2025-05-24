library(data.table)
library(geosphere)
library(lubridate)
library(readxl)
library(dplyr)
library(tidyr)

# Load and prepare data

# Load raw GPS data (Real Time GTFS)
gtfs_rt <- fread('GTFS/GTFS_RT/bus_positions_2025_04-02.csv')
gtfs_rt <- gtfs_rt[, start_time_sec := hour(hms(start_time)) * 3600 +
                     minute(hms(start_time)) * 60 +
                     second(hms(start_time))]
gtfs_rt[, shift_id := 1 + cumsum(start_time_sec != shift(start_time_sec, type = "lag", fill = first(start_time_sec))), 
        by = .(route_id, vehicle_id)]

# Add gps_id per vehicle per route
gtfs_rt[, gps_id := seq_len(.N), by = .(route_id, vehicle_id, shift_id)]