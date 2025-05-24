library(data.table)
library(geosphere)
library(lubridate)
library(readxl)
library(dplyr)
library(tidyr)

# Load GTFS_RT
gtfs_rt <- fread('/Users/kelvinlingshyanseng/Desktop/Bus Bunching Study/Raw Data/bus_positions_2025_05-02.csv')
gtfs_rt <- gtfs_rt[, start_time_sec := hour(hms(start_time)) * 3600 +
                     minute(hms(start_time)) * 60 +
                     second(hms(start_time))]
gtfs_rt[, shift_id := 1 + cumsum(start_time_sec != shift(start_time_sec, type = "lag", fill = first(start_time_sec))), 
        by = .(route_id, vehicle_id)]

# Add gps_id per vehicle per route
gtfs_rt[, gps_id := seq_len(.N), by = .(route_id, vehicle_id, shift_id)]

# Load GTFS static data
bus.stop <- fread('/Users/kelvinlingshyanseng/Desktop/Bus Bunching Study/Bus Stop/bus_lanes_to_bus_stop_locs.csv')
routes <- fread('/Users/kelvinlingshyanseng/Desktop/Bus Bunching Study/Route/routes.txt', sep = ",")
stop_id <- fread('/Users/kelvinlingshyanseng/Desktop/Bus Bunching Study/Bus Stop/stops.txt', sep = ",")
bus.stop.sequence <- fread('/Users/kelvinlingshyanseng/Desktop/Bus Bunching Study/Bus Stop/stop_times.txt', sep = ",")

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

routes <- unique(bus.stop$route_id)

# Set base folders
processed_base_folder <- "/Users/kelvinlingshyanseng/Desktop/Bus Bunching Study/Output/Processed data/April/"
output_base_folder <- "/Users/kelvinlingshyanseng/Desktop/Bus Bunching Study/Output/Final Matched Data/April/"

# Create output base folder if not exist
dir.create(output_base_folder, showWarnings = FALSE, recursive = TRUE)

# Set specified date
specified_date <- "2025_05_02"

for (r in routes) {
  
  # Set paths
  processed_file <- file.path(processed_base_folder, r, paste0("route_", r, "_", specified_date, ".csv"))
  
  # Check if file exists
  if (!file.exists(processed_file)) {
    message(paste("⚠️ Processed file not found for route:", r))
    next
  }
  
  processed.data <- fread(processed_file)
  
  # Prepare lookup from processed data
  processed.lookup <- processed.data[, .(
    route_id,
    vehicle_id,
    shift_id,
    gps_id = local_min_gps_id, # Rename column for matching
    stop_id
  )]
  
  # Set keys on Real time GTFS and static GTFS for efficient join.
  setkey(gtfs_rt, route_id, vehicle_id, shift_id, gps_id)
  setkey(bus.stop, route_id, stop_id)
  
  # Join processed lookup with Real Time GFTS
  matched.data <- gtfs_rt[processed.lookup, on = .(route_id, vehicle_id, shift_id, gps_id), nomatch = 0]
  
  # Join processed lookup with Static GFTS
  matched.data <- bus.stop[matched.data, on = .(route_id, stop_id)]
  
  # Ensure malaysia_time is POSIXct
  matched.data[, malaysia_time := ymd_hms(malaysia_time)]
  
  # Sort by malaysia_time
  setorder(matched.data, malaysia_time)
  
  # Select relevant columns for final output
  result <- matched.data[, .(
    route_id,
    start_time,
    malaysia_time,
    vehicle_id,
    shift_id,
    stop_id,
    stop_name,
    bus_stop_id,
    gps_id
  )]
  
  # Create output folder for each route
  route_folder <- file.path(output_base_folder, r)
  dir.create(route_folder, showWarnings = FALSE)
  
  # Save result
  output_file <- file.path(route_folder, paste0("matched_", r, "_", specified_date, ".csv"))
  fwrite(result, output_file)
  
  # Progress indicator
  message(paste("✅ Done processing route:", r))
}
