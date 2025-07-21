library(data.table)
library(geosphere)
library(lubridate)
library(readxl)
library(dplyr)
library(tidyr)

# Start timer
timer_start <- Sys.time()

#  Set processing date only once here
processing_date <- "2025_04-30"

#  Construct GTFS_RT filename dynamically
gtfs_rt_file <- sprintf("GTFS/GTFS_RT/bus_positions_%s.csv", processing_date)

# Load GTFS_RT
gtfs_rt <- fread(gtfs_rt_file)
gtfs_rt <- gtfs_rt[, start_time_sec := hour(hms(start_time)) * 3600 +
                     minute(hms(start_time)) * 60 +
                     second(hms(start_time))]
gtfs_rt[, shift_id := 1 + cumsum(start_time_sec != shift(start_time_sec, type = "lag", fill = first(start_time_sec))), 
        by = .(route_id, vehicle_id)]

# Add gps_id per vehicle per route
gtfs_rt[, gps_id := seq_len(.N), by = .(route_id, vehicle_id, shift_id)]

# Load GTFS static data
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

routes <- unique(bus.stop$route_id)

# Set base folders
processed_base_folder <- "Output/Processed data/Rapid KL/2025_04/"  # Need to change the month here
output_base_folder <- "Output/Final Matched Data/Rapid KL/2025_04/"

# Create output base folder if not exist
dir.create(output_base_folder, showWarnings = FALSE, recursive = TRUE)

# Set specified date
specified_date <- gsub("-", "_", processing_date)

# Create a list to track missing routes
missing_routes <- data.table(route_id = character())

for (r in routes) {
  
  # Set paths
  processed_file <- file.path(processed_base_folder, r, paste0("route_", r, "_", specified_date, ".csv"))
  
  if (!file.exists(processed_file)) {
    message(paste("⚠️ Processed file not found for route:", r))
    missing_routes <- rbind(missing_routes, data.table(route_id = r))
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

if (nrow(missing_routes) > 0) {
  # Add date column to each missing route
  missing_routes[, date := specified_date]
  
  # Path to the log file
  log_file <- "Output/test/missing/missing log/missing_routes_log_2025_04.csv"
  dir.create(dirname(log_file), showWarnings = FALSE, recursive = TRUE)
  
  # Load existing log if it exists
  if (file.exists(log_file)) {
    existing_log <- fread(log_file)
    combined_log <- rbind(existing_log, missing_routes, fill = TRUE)
    
    # Remove duplicates based on (route_id, date)
    combined_log <- unique(combined_log, by = c("route_id", "date"))
  } else {
    combined_log <- missing_routes
  }
  
  # Save updated log
  fwrite(combined_log, log_file)
  
  # Print today's missing routes
  message(sprintf("Updated missing route log for %s:", specified_date))
  print(missing_routes)
  cat("Total missing routes today:", nrow(missing_routes), "\n")
  message(sprintf("Log saved to: %s", log_file))
  
} else {
  message("All routes processed. No missing files today.")
}

#  Stop timer and report
timer_end <- Sys.time()
elapsed_time <- timer_end - timer_start
message(sprintf("🎉 All routes processed in %s seconds", round(elapsed_time, 2)))