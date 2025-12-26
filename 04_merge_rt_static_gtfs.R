# Install libraries
install.libraries("data.table")
install.libraries("geosphere")
install.libraries("readxl")
install.libraries("dplyr")
install.libraries("tidyr")

# Load library
library(data.table)
library(geosphere)
library(lubridate)
library(readxl)
library(dplyr)
library(tidyr)

# Main function
merge_gtfs <- function(operator, processing_date) {

  # Start timer
  timer_start <- Sys.time()

  # Extract YYYY_MM from processing_date
  file_month <- str_extract(processing_date, "^\\d{4}_\\d{2}")

  # GTFS_RT path
  if (operator == "Rapid KL") {

    gtfs_rt_file <- file.path(
      "GTFS", "GTFS_RT", operator, file_month,
      sprintf("bus_positions_%s.csv", processing_date)
    )
  
  } else {

    # MRT Feeder
    gtfs_rt_file <- file.path(
      "GTFS", "GTFS_RT", operator, file_month,
      sprintf("mrt_positions_%s.csv", processing_date)
    )

  }

  # Load GTFS_RT
  gtfs_rt <- fread(gtfs_rt_file)

  # Add shift_id and gps_id
  if (operator == "Rapid KL") {
    gtfs_rt <- gtfs_rt[, start_time_sec := hour(hms(start_time)) * 3600 +
                       minute(hms(start_time)) * 60 + second(hms(start_time))]
    gtfs_rt[, shift_id := 1 + cumsum(start_time_sec != shift(start_time_sec, type = "lag", fill = first(start_time_sec))), 
            by = .(route_id, vehicle_id)]

    # Add gps_id per vehicle per route
    gtfs_rt[, gps_id := seq_len(.N), by = .(route_id, vehicle_id, shift_id)]

  } else {

    # MRT Feeder
    gtfs_rt <- gtfs_rt[
      order(malaysia_time),
      `:=`(
        start_time_sec = as.integer(
          hour(malaysia_time[1]) * 3600 +
          minute(malaysia_time[1]) * 60 +
          second(malaysia_time[1])
        ),
        start_time = format(malaysia_time[1], "%H:%M:%S")
      ),
      by = .(route_id, trip_id)
    ]

    gtfs_rt[, shift_id := 1 + cumsum(start_time_sec != shift(start_time_sec, type = "lag", fill = first(start_time_sec))),
            by = .(route_id, vehicle_id)]

    gtfs_rt[, gps_id := seq_len(.N), by = .(route_id, vehicle_id, shift_id)]
  }

  # Get all bus stop informations
  if (operator == "Rapid KL") {

    # Load GTFS_S file
    bus.stop <- fread('GTFS/GTFS_S/Rapid KL/bus route to bus lane Rapid KL.csv')

    bus.stop <- bus.stop %>%
      rename(bus_stop_id = stop_id)

  } else {

    # MRT Feeder
    # Load GTFS_S file
    bus.stop <- fread('GTFS/GTFS_S/Rapid KL/bus route to bus lane MRT Feeder.csv')

    bus.stop <- bus.stop %>%
      rename(bus_stop_id = stop_id,
             route_code = route_id,
             route_id = route_long_name)

  }

  # Filter to include only stops for routes present in GTFS_RT
  bus.stop <- bus.stop[route_id %in% gtfs_rt$route_id,
                       unique(.SD),
                       by = .(route_id),
                       .SDcols = c("stop_name", "bus_stop_id", "stop_lat", "stop_lon")]
  bus.stop[, stop_id := seq_len(.N), by = route_id]
  bus.stop <- bus.stop %>%
    select(route_id, stop_name, bus_stop_id, stop_id, stop_lat, stop_lon)

  # Base folder path
  processed_base_folder <- file.path("Output", "Processed data", operator, file_month)
  output_base_folder <- file.path("Output", "Final Matched Data", operator, file_month)

  dir.create(output_base_folder, showWarnings = FALSE, recursive = TRUE)

  processing_date <- str_replace_all(processing_date, "-", "_")

  # Create a list to track missing routes
  missing_routes <- data.table(route_id = character())

  for (r in routes) {
  
    # Set paths
    processed_file <- file.path(processed_base_folder, r, paste0("route_", r, "_", processing_date, ".csv"))
  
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
    log_file <- "Output/test/missing/missing log/missing_routes_log_2025_04_Rapid_KL.csv" # change the operator and month here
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

}

# Start timer
timer_start <- Sys.time()

#  Set processing date only once here
processing_date <- "2025_04-30"

# Construct GTFS_RT filename dynamically
# mrt_positions_%s for MRT Feeder (april to june)
# bus_positions_%s for Rapid KL (april to june)
# %s june onwards for both MRT Feeder and Rapid KL
# Change the month accordingly
gtfs_rt_file <- sprintf("GTFS/GTFS_RT/Rapid KL/2025_04/bus_positions_%s.csv", processing_date)

# Load GTFS_RT
gtfs_rt <- fread(gtfs_rt_file)

# For MRT
#gtfs_rt <- gtfs_rt[
#  order(malaysia_time), 
#  `:=`(
#    start_time_sec = as.integer(
#      hour(malaysia_time[1]) * 3600 +
#        minute(malaysia_time[1]) * 60 +
#        second(malaysia_time[1])
#    ),
#    start_time = format(malaysia_time[1], "%H:%M:%S")  # time only
#  ), 
#  by = .(route_id, trip_id)
#]


#gtfs_rt[, shift_id := 1 + cumsum(start_time_sec != shift(start_time_sec, type = "lag", fill = first(start_time_sec))), 
#        by = .(route_id, vehicle_id)]

# Add gps_id per vehicle per route
#gtfs_rt[, gps_id := seq_len(.N), by = .(route_id, vehicle_id, shift_id)]

# For Rapid KL
gtfs_rt <- gtfs_rt[, start_time_sec := hour(hms(start_time)) * 3600 +
                     minute(hms(start_time)) * 60 +
                     second(hms(start_time))]
gtfs_rt[, shift_id := 1 + cumsum(start_time_sec != shift(start_time_sec, type = "lag", fill = first(start_time_sec))), 
        by = .(route_id, vehicle_id)]

# Add gps_id per vehicle per route
gtfs_rt[, gps_id := seq_len(.N), by = .(route_id, vehicle_id, shift_id)]

bus.stop <- fread('GTFS/GTFS_S/Rapid KL/bus_route_to_bus_lane.csv')

# For MRT
#bus.stop <- bus.stop %>%
#  rename(bus_stop_id = stop_id,
#         route_code = route_id,
#         route_id = route_long_name)

# For Rapid KL
bus.stop <- bus.stop %>%
  rename(bus_stop_id = stop_id)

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
  log_file <- "Output/test/missing/missing log/missing_routes_log_2025_04_Rapid_KL.csv" # change the operator and month here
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