library(data.table)
library(dplyr)
library(tidyr)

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