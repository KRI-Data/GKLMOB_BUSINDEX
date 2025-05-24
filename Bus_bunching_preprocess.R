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

# Compute distances function

compute_distance_matrix <- function(gps_data, bus_coords) {
  gps_points <- gps_data[, .(latitude, longitude, gps_id)]
  bus_coords <- bus_coords[, .(stop_lat, stop_lon, stop_id)]
  
  distances_matrix <- matrix(NA, nrow = nrow(gps_points), ncol = nrow(bus_coords))
  
  for (i in 1:nrow(gps_points)) {
    gps_lat <- gps_points[i, latitude]
    gps_lon <- gps_points[i, longitude]
    distances_matrix[i, ] <- distVincentySphere(
      cbind(bus_coords$stop_lon, bus_coords$stop_lat), 
      c(gps_lon, gps_lat)
    )
  }
  
  distances_dt <- as.data.table(distances_matrix)
  setnames(distances_dt, as.character(bus_coords$stop_id))
  
  # Also return gps_id to maintain association
  distances_dt[, gps_id := gps_points$gps_id]
  
  return(distances_dt)
}

# Remark: Th function will produce a matrix that shows the distance from the bus to each stop over time. 
#         Each row represents a time point, and each column represents a bus stop. 

# Find best significant local minima function (without last index)
find_best_significant_local_min <- function(distances, threshold = 250, max_fraction = 0.5) {
  n <- length(distances) # n is the number of matrix row
  if (n == 0) return(NA) 
  
  distances[is.na(distances)] <- Inf # Replace NA values with Inf to ignore them in min checks
  cat("\n--- Checking New Column ---\n")
  cat("All distances:\n")
  print(round(distances, 2))
  
  max_index <- floor(n * max_fraction)  # Limit the search for local minima to a fraction of the data
  candidates <- integer(0) # Initialise vector to store indices of candidate local minima
  
  # Check first row
  if (n >= 2 && distances[1] <= distances[2] && distances[1] <= threshold) {
    cat("First row is a candidate: index 1, value:", round(distances[1], 2), "\n")
    candidates <- c(candidates, 1)
  }
  
  # Middle rows
  for (i in 2:(min(n - 1, max_index))) {
    if (
      distances[i] <= distances[i - 1] &&
      distances[i] <= distances[i + 1] &&
      distances[i] <= threshold
    ) {
      cat("Found candidate at index", i, "with distance:", round(distances[i], 2), "\n")
      candidates <- c(candidates, i)
    }
  }
  
  # Check last row
  if (n >= 2 && distances[n] <= distances[n - 1] && distances[n] <= threshold) {
    cat("Last row is a candidate: index", n, "value:", round(distances[n], 2), "\n")
    candidates <- c(candidates, n)
  } 
  
  # Show all candidate indices and their distances found so far
  cat("Candidate indices:", paste(candidates, collapse = ", "), "\n")
  cat("Candidate distances:", paste(round(distances[candidates], 2), collapse = ", "), "\n")
  
  # Return the first candidate if any found, else NA
  if (length(candidates) > 0) {
    best_index <- candidates[1]
    cat("Chosen local min index:", best_index, "Distance:", round(distances[best_index], 2), "\n")
    return(best_index)
  } else {
    cat("No valid local min under threshold.\n")
    return(NA)
  }
}

# Remark: The function selects the earliest time index (row) at which the bus is within the proximity threshold of a bus stop.