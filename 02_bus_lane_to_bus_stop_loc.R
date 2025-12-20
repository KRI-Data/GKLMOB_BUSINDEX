# Install libraries
install.packages("data.table")
install.packages("dplyr")
install.packages("tidyr")

# Load libraries
library(data.table)
library(dplyr)
library(tidyr)

# Main function
generate_bus_route_to_bus_lane <- function(operator) {

  # Path 
  base_path <- file.path("GTFS", "GTFS_S", operator)

  stop_times_path <- file.path(base_path, "stop_times.txt")
  stops_path <- file.path(base_path, "stops.txt")

  # Load static GTFS data
  stop_times <- fread(stop_times_path, sep = ",")
  stops <- fread(stops_path, sep = ",")

  if (operator == "Rapid KL") {

    # Split trip_id into parts
    stop_times <- stop_times %>%
      separate(trip_id, into = c("day_type", "route_id", "trip_suffix", "index"), sep = "_", remove = FALSE)

    # Separate weekday and weekend
    weekday_trips <- stop_times %>% filter(day_type == "weekday")
    weekend_trips <- stop_times %>% filter(day_type == "weekend")

    # Identify routes that appear in weekday
    weekday_routes <- unique(weekday_trips$route_id)

    # Identify weekend trips for routes that are NOT in weekday
    weekend_only_trips <- weekend_trips %>%
      filter(!route_id %in% weekday_routes)

    # Combine weekday and weekend_only (no bus run on weekend only)
    final_trips <- bind_rows(weekday_trips, weekend_only_trips)

    final_trips <- final_trips %>%
      select(day_type, route_id, arrival_time, departure_time, stop_id, stop_sequence)

    # Join stop details (e.g names and coordinates)
    final_trips <- final_trips %>%
      left_join(stops %>% select(stop_id, stop_name, stop_lat, stop_lon), by = "stop_id")

    final_trips <- final_trips %>%
      select(route_id, day_type, stop_id, stop_name, stop_lat, stop_lon, stop_sequence, arrival_time, departure_time)

    # Output file path
    output_file <- file.path(base_path, "bus route to bus lane Rapid KL.csv")

  } else {

    # MRT Feeder
    # Additional GTFS static path
    routes_path <- file.path(base_path, "routes.txt")
    trips_path <- file.path(base_path, "trips.txt")

    # Load additional GTFS static
    routes <- fread(routes_path, sep = ",")
    trips <- fread(trips_path, sep = ",")

    # Identify route id
    stop_times <- stop_times %>%
      left_join(trips %>% select(route_id, trip_id), by = "trip_id")

    # Identify route id 
    stop_times <- stop_times %>%
      left_join(routes %>% select(route_id, route_long_name), by = "route_id") %>%
      select(route_long_name, route_id, trip_id, arrival_time, departure_time, stop_id, stop_sequence, stop_headsign)

    # Obtain bus stop information
    final_trips <- stop_times %>%
      left_join(stops, by = "stop_id") %>%
      select(route_long_name, route_id, trip_id, stop_sequence, stop_code, stop_name, stop_id, stop_lat, stop_lon, arrival_time) %>%
      rename(trip_index = trip_id)

    # Output file path
    output_file <- file.path(base_path, "bus route to bus lane MRT Feeder.csv")
  }

  # Ensure directory exists and write CSV
  dir.create(base_path, showWarnings = FALSE, recursive = TRUE)
  fwrite(final_trips, output_file)
  message("Output saved to: ", output_file)
}

generate_bus_route_to_bus_lane("Rapid KL")
#generate_bus_route_to_bus_lane("MRT Feeder")

# Read data
stop_times <- fread("GTFS/GTFS_S/Rapid KL/stop_times.txt")

# Split trip_id into parts
stop_times <- stop_times %>%
  separate(trip_id, into = c("day_type", "route_id", "trip_suffix", "index"), sep = "_", remove = FALSE)

# Separate weekday and weekend versions
weekday_trips <- stop_times %>% filter(day_type == "weekday")
weekend_trips <- stop_times %>% filter(day_type == "weekend")

# Identify routes that appear in weekday
weekday_routes <- unique(weekday_trips$route_id)

# Get weekend trips for routes that are *not* in weekday
weekend_only_trips <- weekend_trips %>%
  filter(!route_id %in% weekday_routes)

# Combine: weekday + weekend_only
final_trips <- bind_rows(weekday_trips, weekend_only_trips)

final_trips <- final_trips %>%
  select(day_type, route_id, arrival_time, departure_time, stop_id, stop_sequence)

stop <- fread("GTFS/GTFS_S/Rapid KL/stops.txt")

# Join stop details (e.g., name and coordinates)
final_trips <- final_trips %>%
  left_join(stop %>% select(stop_id, stop_name, stop_lat, stop_lon), by = "stop_id")

final_trips <- final_trips %>%
  select(route_id, day_type, stop_id, stop_name, stop_lat, stop_lon, stop_sequence, arrival_time, departure_time)

# Set path
output_dir <- "GTFS/GTFS_S/Rapid KL"
output_file <- file.path(output_dir, "bus_route_to_bus_lane.csv")

# Ensure the directory exists
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

# Write the file
fwrite(final_trips, output_file)

# MRT Feeder
# Extract info from trip_id (e.g., "weekend_S4060_S406002_0") 
stop_times <- stop_times %>%
  left_join(trips %>% select(route_id, trip_id), by = "trip_id")

stop_times <- stop_times %>%
  left_join(routes %>% select(route_id, route_long_name), by = "route_id") %>%
  select(route_long_name, route_id, trip_id, arrival_time, departure_time, stop_id, stop_sequence, stop_headsign)

final_trips <- stop_times %>%
  left_join(stops, by = "stop_id") %>%
  select(route_long_name, route_id, trip_id, stop_sequence, stop_code, stop_name, stop_id, stop_lat, stop_lon, arrival_time) %>%
  rename(trip_index = trip_id)

# Set path
output_dir <- "GTFS/GTFS_S/MRT Feeder"
output_file <- file.path(output_dir, "bus_route_to_bus_lane_MRT_Feeder.csv")

# Ensure the directory exists
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

# Write the file
fwrite(final_trips, output_file)