# Install libraries
install.packages("data.table")
install.packages("geosphere")
install.packages("lubridate")
install.packages("stringr")
install.packages("readxl")
install.packages("dplyr")
install.packages("tidyr")

# Loading libraries
library(data.table)
library(geosphere)
library(lubridate)
library(stringr)
library(readxl)
library(dplyr)
library(tidyr)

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

process_shift_data <- function(route_data, bus_stop_data) {
  results <- list()
  
  for (route_id in unique(route_data$route_id)) {
    route_data_subset <- route_data[route_id == route_id] # Filter the gtfs_rt according to route
    bus_stop_subset <- bus_stop_data[route_id == route_id] # Filter the gtfs_s (bus stop) according to route
    
    for (vehicle_id in unique(route_data_subset$vehicle_id)) {
      bus_data_subset <- route_data_subset[vehicle_id == vehicle_id] # Filter according to bus (vehicle_id)
      
      for (shift_id_to_process in unique(bus_data_subset$shift_id)) {
        subset_data <- bus_data_subset[shift_id == shift_id_to_process][order(gps_id)] # Filter according to shift of the bus
        
        # Skip if not enough points to analyze (if the shift is less than 5 minutes, then skip that shift and check the next one)
        if (nrow(subset_data) < 20) next
        
        # Calculate distance matrix: rows = GPS points, columns = bus stops
        dist_mat <- compute_distance_matrix(subset_data, bus_stop_subset)
        stop_cols <- setdiff(names(dist_mat), "gps_id")  # stop_ids as column names
        result_by_column_shift <- list()
        current_start_index <- 0  # Index pointer for slicing rows
        
        for (stop_col in stop_cols) {
          # Subset distances and gps_ids starting after the last found point
          distance_vector <- dist_mat[[stop_col]]
          gps_id_vector <- dist_mat$gps_id
          
          remaining_rows <- (current_start_index + 1):nrow(dist_mat)
          
          # If less than 3 rows remain, stop finding the local minima for that shift
          if (length(remaining_rows) < 3) break 
          
          # Extract the distances and GPS ids for the current search window
          distances_to_check <- distance_vector[remaining_rows]
          gps_ids_to_check <- gps_id_vector[remaining_rows]
          
          # Find local minimum in the restricted window
          min_result <- find_best_significant_local_min(distances_to_check, threshold = 250, max_fraction = 0.75)
          
          # Save the found local min info
          if (!is.na(min_result)) {
            global_index <- current_start_index + min_result
            local_min_gps_id <- gps_id_vector[global_index]
            local_min_distance <- distance_vector[global_index]
            
            result_by_column_shift[[stop_col]] <- data.table(
              route_id = route_id,
              vehicle_id = vehicle_id,
              shift_id = shift_id_to_process,
              stop_id = as.integer(stop_col),
              local_min_gps_id = local_min_gps_id,
              local_min_distance = local_min_distance
            )
            
            # Move current_start_index forward to avoid overlapping detections
            current_start_index <- global_index  
          } else {
            next  # No valid local min, skip and processing further stops
          }
        }
        
        # Combine results for this shift if any found
        if (length(result_by_column_shift) > 0) {
          results[[paste(route_id, vehicle_id, shift_id_to_process, sep = "_")]] <- rbindlist(result_by_column_shift)
        }
      }
    }
  }
  
  return(rbindlist(results))
}

# Remark: As time moves forward, this function slices the data starting from the previously found local minimum row (including it), 
#         ensuring sequential detection without overlap.

process_route_all_shifts <- function(route_to_run, gtfs_rt, bus.stop) {
  # Filter relevant bus stops for this route
  filtered_bus_stops <- bus.stop[route_id == route_to_run]
  
  # Initialize result list
  all_results <- list()
  
  # Loop through each unique vehicle_id for the selected route
  for (vehicle_to_run in unique(gtfs_rt[route_id == route_to_run]$vehicle_id)) {
    
    # Filter data for this route and vehicle
    filtered_data <- gtfs_rt[route_id == route_to_run & vehicle_id == vehicle_to_run]
    
    # Loop through each unique shift_id for this vehicle
    for (shift_to_run in unique(filtered_data$shift_id)) {
      
      # Filter data for this shift
      subset_data <- filtered_data[shift_id == shift_to_run]
      
      # Process the data
      result <- process_shift_data(
        route_data = subset_data,
        bus_stop_data = filtered_bus_stops
      )
      
      # Append non-null results
      if (!is.null(result)) {
        all_results[[length(all_results) + 1]] <- result
      }
    }
  }
  
  # Combine all collected results into one data.table
  final_result <- rbindlist(all_results, fill = TRUE)
  
  return(final_result)
}

# Remark: This function processes the entire dataset corresponding to a specific route.

# Main function
bus_preprocess <- function(operator, processing_date) {

  # Start timer
  timer_start <- Sys.time()

  # Replace - to _ in processing_date
  processing_date <- str_replace_all(processing_date, "-", "_")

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

  message("📂 Loading: ", gtfs_rt_file)
  gtfs_rt <- fread(gtfs_rt_file)
  gtfs_rt <- as.data.table(gtfs_rt)

  # Metadata summary
  summary_file <- file.path(
    "Output", "test", "raw metadata",
    paste0("raw_metada_", str_replace_all(operator, " ", "_"), "_", file_month, ".csv")
  )

  gtfs_summary <- data.table(
    file = basename(gtfs_rt_file),
    date = processing_date,
    rows = nrow(gtfs_rt),
    start_time = min(gtfs_rt$malaysia_time, na.rm = TRUE),
    end_time = max(gtfs_rt$malaysia_time, na.rm = TRUE),
    num_routes = uniqueN(gtfs_rt$route_id)
  )

    if (file.exists(summary_file)) {
    summary_dt <- rbind(fread(summary_file), gtfs_summary, fill = TRUE)
  } else {
    summary_dt <- gtfs_summary
  }

  dir.create(dirname(summary_file), recursive = TRUE, showWarnings = FALSE)
  fwrite(summary_dt, summary_file)

  # Add shift id and gps id
  if (operator == "Rapid KL") {

    # Convert start_time to total seconds after 00:00:00 on that day
    gtfs_rt <- gtfs_rt[, start_time_sec := hour(hms(start_time)) * 3600 +
                       minute(hms(start_time)) * 60 +
                       second(hms(start_time))]

    # Add shift_id per vehicle per route
    gtfs_rt[, shift_id := 1 + cumsum(start_time_sec != shift(start_time_sec, type = "lag", fill = first(start_time_sec))), 
      by = .(route_id, vehicle_id)]

    # Add gps_id per vehicle per route
      gtfs_rt[, gps_id := seq_len(.N), by = .(route_id, vehicle_id, shift_id)]

  } else {

    # MRT Feeder
    # Add start_time sec based on the first row on each trip
    gtfs_rt <- gtfs_rt[
      order(malaysia_time),
      start_time_sec: = as.integer(
        hour(malaysia_time[1]*3600 + minute(malaysia_time[1])*60 + second(malaysia_time[1]))
      ),
      by = .(route_id, trip_id)
    ]

    # Add shift_id per vehicle per route
    gtfs_rt[, shift_id := 1 + cumsum(start_time_sec != shift(start_time_sec, type = "lag", fill = first(start_timesec))),
      by = .(route_id, vehicle_id)]

    # Add gps_id per vehicle per route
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

  # Define main output directory
  main_output_dir <- file.path(
    "Output", "Processed data", operator, file_month
  )
  dir.create(main_output_dir, showWarnings = FALSE, recursive = TRUE)

  # Get all valid route IDs present in both bus.stop and gtfs_rt
  filtered_routes <- intersect(unique(bus.stop$route_id),unique(gtfs_rt$route_id))

  # Loop through each valid route
  for (route in filtered_routes) {
    message(sprintf("🚍 Processing route: %s", route))
  
    # Create route-specific subfolder
    route_folder <- file.path(main_output_dir, route)
    dir.create(route_folder, showWarnings = FALSE, recursive = TRUE)
  
    # Run the processing function
    result_dt <- process_route_all_shifts(route, gtfs_rt, bus.stop)
  
    # Save results inside the route folder
    if (nrow(result_dt) > 0) {
      output_file <- file.path(route_folder, paste0("route_", route, "_", specified_date, ".csv"))
      fwrite(result_dt, output_file)
      message(sprintf("✅ Saved to: %s\n", output_file))
    } else {
      message("⚠️ No valid results for this route.\n")
    }
  }

  #  Stop timer and report
  timer_end <- Sys.time()
  elapsed_time <- timer_end - timer_start
  message(sprintf("🎉 All routes processed in %s minutes", round(elapsed_time, 2)))
}

# Start timer
timer_start <- Sys.time()

# Set processing date only once here
processing_date <- "2025_05-30"

# Construct GTFS_RT filename dynamically
# mrt_positions_%s for MRT Feeder (april to june)
# bus_positions_%s for Rapid KL (april to june)
# %s june onwards for both MRT Feeder and Rapid KL
# Change the month accordingly
gtfs_rt_file <- sprintf("GTFS/GTFS_RT/Rapid KL/2025_05/bus_positions_%s.csv", processing_date)

# Load GTFS_RT
gtfs_rt <- fread(gtfs_rt_file)
gtfs_rt <- as.data.table(gtfs_rt)

# For MRT
#gtfs_rt <- gtfs_rt[
#  order(malaysia_time), 
#  start_time_sec := as.integer(
#    hour(malaysia_time[1]) * 3600 +
#      minute(malaysia_time[1]) * 60 +
#      second(malaysia_time[1])
#  ), 
#  by = .(route_id, trip_id)
#]

#gtfs_rt[, shift_id := 1 + cumsum(start_time_sec != shift(start_time_sec, type = "lag", fill = first(start_time_sec))), 
#        by = .(route_id, vehicle_id)]

# Add gps_id per vehicle per route
#gtfs_rt[, gps_id := seq_len(.N), by = .(route_id, vehicle_id, shift_id)]

# Define summary file path
summary_file <- "Output/test/raw metadata/raw_metada_Rapid_KL_07.csv"

# Extract date string from the filename (e.g., 2025_04-02)
date_str <- str_extract(
  basename(gtfs_rt_file),
  "\\d{4}[-_]\\d{2}[-_]\\d{2}"
)

date_str <- str_replace_all(date_str, "[-_]", "_")

# Create a summary row from current gtfs_rt
gtfs_summary <- data.table(
  file        = basename(gtfs_rt_file),
  date        = date_str,
  rows        = nrow(gtfs_rt),
  start_time  = min(gtfs_rt$malaysia_time, na.rm = TRUE),
  end_time    = max(gtfs_rt$malaysia_time, na.rm = TRUE),
  num_routes  = uniqueN(gtfs_rt$route_id)
)

# Check if file exists
if (file.exists(summary_file)) {
  # Read existing data
  summary_dt <- fread(summary_file)
  # Append new row
  summary_dt <- rbind(summary_dt, gtfs_summary, fill = TRUE)
} else {
  # Start new table
  summary_dt <- gtfs_summary
}

# Save updated summary back to CSV
dir.create(dirname(summary_file), recursive = TRUE, showWarnings = FALSE)
fwrite(summary_dt, summary_file)

# For Rapid KL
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
bus.stop <- fread('GTFS/GTFS_S/Rapid_KL/bus_route_to_bus_stop_lane.csv')

# Only for MRT 
#bus.stop <- bus.stop %>%
#  rename(bus_stop_id = stop_id,
#         route_code = route_id,
#         route_id = route_long_name)

# Only for Rapid KL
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

process_shift_data <- function(route_data, bus_stop_data) {
  results <- list()
  
  for (route_id in unique(route_data$route_id)) {
    route_data_subset <- route_data[route_id == route_id] # Filter the gtfs_rt according to route
    bus_stop_subset <- bus_stop_data[route_id == route_id] # Filter the gtfs_s (bus stop) according to route
    
    for (vehicle_id in unique(route_data_subset$vehicle_id)) {
      bus_data_subset <- route_data_subset[vehicle_id == vehicle_id] # Filter according to bus (vehicle_id)
      
      for (shift_id_to_process in unique(bus_data_subset$shift_id)) {
        subset_data <- bus_data_subset[shift_id == shift_id_to_process][order(gps_id)] # Filter according to shift of the bus
        
        # Skip if not enough points to analyze (if the shift is less than 5 minutes, then skip that shift and check the next one)
        if (nrow(subset_data) < 20) next
        
        # Calculate distance matrix: rows = GPS points, columns = bus stops
        dist_mat <- compute_distance_matrix(subset_data, bus_stop_subset)
        stop_cols <- setdiff(names(dist_mat), "gps_id")  # stop_ids as column names
        result_by_column_shift <- list()
        current_start_index <- 0  # Index pointer for slicing rows
        
        for (stop_col in stop_cols) {
          # Subset distances and gps_ids starting after the last found point
          distance_vector <- dist_mat[[stop_col]]
          gps_id_vector <- dist_mat$gps_id
          
          remaining_rows <- (current_start_index + 1):nrow(dist_mat)
          
          # If less than 3 rows remain, stop finding the local minima for that shift
          if (length(remaining_rows) < 3) break 
          
          # Extract the distances and GPS ids for the current search window
          distances_to_check <- distance_vector[remaining_rows]
          gps_ids_to_check <- gps_id_vector[remaining_rows]
          
          # Find local minimum in the restricted window
          min_result <- find_best_significant_local_min(distances_to_check, threshold = 250, max_fraction = 0.75)
          
          # Save the found local min info
          if (!is.na(min_result)) {
            global_index <- current_start_index + min_result
            local_min_gps_id <- gps_id_vector[global_index]
            local_min_distance <- distance_vector[global_index]
            
            result_by_column_shift[[stop_col]] <- data.table(
              route_id = route_id,
              vehicle_id = vehicle_id,
              shift_id = shift_id_to_process,
              stop_id = as.integer(stop_col),
              local_min_gps_id = local_min_gps_id,
              local_min_distance = local_min_distance
            )
            
            # Move current_start_index forward to avoid overlapping detections
            current_start_index <- global_index  
          } else {
            next  # No valid local min, skip and processing further stops
          }
        }
        
        # Combine results for this shift if any found
        if (length(result_by_column_shift) > 0) {
          results[[paste(route_id, vehicle_id, shift_id_to_process, sep = "_")]] <- rbindlist(result_by_column_shift)
        }
      }
    }
  }
  
  return(rbindlist(results))
}

# Remark: As time moves forward, this function slices the data starting from the previously found local minimum row (including it), 
#         ensuring sequential detection without overlap.

process_route_all_shifts <- function(route_to_run, gtfs_rt, bus.stop) {
  # Filter relevant bus stops for this route
  filtered_bus_stops <- bus.stop[route_id == route_to_run]
  
  # Initialize result list
  all_results <- list()
  
  # Loop through each unique vehicle_id for the selected route
  for (vehicle_to_run in unique(gtfs_rt[route_id == route_to_run]$vehicle_id)) {
    
    # Filter data for this route and vehicle
    filtered_data <- gtfs_rt[route_id == route_to_run & vehicle_id == vehicle_to_run]
    
    # Loop through each unique shift_id for this vehicle
    for (shift_to_run in unique(filtered_data$shift_id)) {
      
      # Filter data for this shift
      subset_data <- filtered_data[shift_id == shift_to_run]
      
      # Process the data
      result <- process_shift_data(
        route_data = subset_data,
        bus_stop_data = filtered_bus_stops
      )
      
      # Append non-null results
      if (!is.null(result)) {
        all_results[[length(all_results) + 1]] <- result
      }
    }
  }
  
  # Combine all collected results into one data.table
  final_result <- rbindlist(all_results, fill = TRUE)
  
  return(final_result)
}

# Remark: This function processes the entire dataset corresponding to a specific route.

# Chunked Processing by Route (one folder per route)

# Define main output directory
main_output_dir <- "Output/Processed data/Rapid KL/2025_09"
dir.create(main_output_dir, showWarnings = FALSE, recursive = TRUE)

# Get all valid route IDs present in both bus.stop and gtfs_rt
filtered_routes <- intersect(unique(bus.stop$route_id), unique(gtfs_rt$route_id))

# Set specified date
specified_date <- gsub("-", "_", processing_date)

# Loop through each valid route
for (route in filtered_routes) {
  message(sprintf("🚍 Processing route: %s", route))
  
  # Create route-specific subfolder
  route_folder <- file.path(main_output_dir, route)
  dir.create(route_folder, showWarnings = FALSE, recursive = TRUE)
  
  # Run the processing function
  result_dt <- process_route_all_shifts(route, gtfs_rt, bus.stop)
  
  # Save results inside the route folder
  if (nrow(result_dt) > 0) {
    output_file <- file.path(route_folder, paste0("route_", route, "_", specified_date, ".csv"))
    fwrite(result_dt, output_file)
    message(sprintf("✅ Saved to: %s\n", output_file))
  } else {
    message("⚠️ No valid results for this route.\n")
  }
}

#  Stop timer and report
timer_end <- Sys.time()
elapsed_time <- timer_end - timer_start
message(sprintf("🎉 All routes processed in %s minutes", round(elapsed_time, 2)))