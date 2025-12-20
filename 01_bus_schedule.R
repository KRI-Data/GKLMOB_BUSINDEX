# Install libraries 
install.packages("data.table", "lubridate", "dplyr", "tidyr")

# Load libraries
library(data.table)
library(lubridate)
library(dplyr)
library(tidyr)

# Main function
generate_augmented_schedule <- function(operator) {

  # Path
  base_path <- file.path("GTFS", "GTFS_S", operator)

  routes_path <- file.path(base_path, "routes.txt")
  stops_path <- file.path(base_path, "stops.txt")
  stop_times_path <- file.path(base_path, "stop_times.txt")

  # Load static GTFS data
  routes <- fread(routes_path, sep = ",")
  stops <- fread(stops_path, sep = ",")
  stop_times <- fread(stop_times_path, sep = ",")

  if (operator == "Rapid KL") {

    # Extract information from trip_id (e.g., "weekend_S4060_S406002_0")
    stop_times <- stop_times[, c("day_type", "route_id", "trip_id", "trip_index") := tstrsplit(trip_id, "_")] # Split trip id into several columns.

    # Join stop name and coordinates 
    stop_times <- stop_times %>%
      left_join(stops %>% select(stop_id, stop_name, stop_lat, stop_lon), by = "stop_id") %>% # Retrieve bus stop information as only stop id are in stop_times.
      filter(day_type == "weekday") %>%
      select(route_id, stop_name, stop_id, stop_lat, stop_lon, stop_sequence, arrival_time, trip_index) # Retrieve needed column

  } else {

    # MRT Feeder
    # Load trips.txt as it already uniquely identifies a trip
    trips_path <- file.path(base_path, "trips.txt")
    trips <- fread(trips_path, sep = ",")

    # Extract route_id from trips using trip_id
    stop_times <- stop_times %>%
      left_join(trips %>% select(route_id, trip_id), by = "trip_id")

    # Extract stop_id from routes using route_id
    stop_times <- stop_times %>%
      left_join(routes %>% select(route_id, route_long_name), by = "route_id") %>%
      select(route_long_name, route_id, trip_id, arrival_time, departure_time, stop_id, stop_sequence, stop_headsign)
    
    # Extract needed information of bus stop from stops using stops_id
    stop_times <- stop_times %>%
      left_join(stops, by = "stop_id") %>%
      select(route_long_name, route_id, trip_id, stop_sequence, stop_code, stop_name, stop_id, stop_lat, stop_lon, arrival_time) %>%
      rename(trip_index = trip_id )

  }

  # Sequence correction
  stop_times <- stop_times %>%
    group_by(route_id, trip_index) %>% # Check based on trip index and route id.
    mutate(
      diff_seq = stop_sequence - lag(stop_sequence), # Calculate differences between i-th stop and (i-1)-th stop.
      is_restart = !is.na(diff_seq) & diff_seq < 0, # Assign TRUE if there is reset while ignore NA.
      restart_index = if_else(is_restart, row_number(), NA_integer_) # If TRUE, return the row number, says x. Otherwise, return NA.
    ) %>%
    fill(restart_index, .direction = "downup") %>% # Fill NAs with x.
    group_modify(~{
      df <- .
      if (all(is.na(df$restart_index))) {
        return(df %>%
                mutate(adjusted_stop_sequence = stop_sequence) %>%
                select(-diff_seq, -is_restart, -restart_index))
      } # If all restart_index is NA, then maintain the same stop sequence
      restart_i <- min(df$restart_index, na.rm = TRUE) # Find the restart index and ignore NA.
      max_seq_before <- max(df$stop_sequence[1:(restart_i - 1)]) # Find the maximum stop sequence before reset happened.
      df <- df[-restart_i, ] # Remove that row as its the copies of the bus stop of maximum stop sequence.
      df <- df %>%
        mutate(adjusted_stop_sequence = if_else(
          row_number() >= restart_i,
          stop_sequence + max_seq_before - 1, # Continue counting after the max stop sequence, -1 as we remove the reset row.
          stop_sequence # Maintain the stop sequence before max stop sequence (including it).
        ))
      df %>% select(-diff_seq, -is_restart, -restart_index)
    }) %>% 
    ungroup()

  stop_times <- setDT(stop_times)

  if (operator == "Rapid KL") {
    
    # Ensure trip_id is integer and arrival_time is POSIXct 
    stop_times <- stop_times %>%
      mutate(
        arrival_time = as.POSIXct(arrival_time, format = "%H:%M:%S", tz = "UTC"),
        trip_index = as.integer(trip_index)
      )

  } else {

    # MRT Feeder
    # Ensure arrival_time is POSIXct
    stop_times <- stop_times %>%
      mutate(
        arrival_time = as.POSIXct(arrival_time, format = "%H:%M:%S", tz = "UTC")
      )
  }

  # Compute trip durations and assign normalised_trip
  trip_durations <- stop_times %>%
    group_by(route_id, trip_index) %>%
    summarise(
      start_time = min(arrival_time, na.rm = TRUE),
      end_time = max(arrival_time, na.rm = TRUE),
      trip_duration_sec = as.numeric(difftime(end_time, start_time, units = "secs")),
      .groups = "drop"
    ) %>%
    arrange(route_id, start_time) %>%
    group_by(route_id) %>%
    ungroup()

  # Classify peak group
  trip_durations <- trip_durations %>%
    mutate(
      hour = hour(start_time),
      peak_group = case_when(
        hour >= 6 & hour <= 9 ~ "1",      # Morning Peak
        hour >= 17 & hour <= 20 ~ "2",    # Evening Peak
        TRUE ~ "3"                       # Non-Peak
      )
    ) %>%
    select(-hour)

  # Trip selection logic
  select_trip_summary <- function(data) {
    result_list <- list()
  
    for (route in unique(data$route_id)) {
      route_data <- data %>% filter(route_id == route)
    
      # Prepare list for peak groups: "3" = Non-Peak, "1" = Morning, "2" = Evening
      peak_groups_data <- list()
      for (pg in c("3", "1", "2")) {
        subset_pg <- route_data %>% filter(peak_group == pg)
        if (nrow(subset_pg) == 0) {
          peak_groups_data[[pg]] <- NULL
        } else {
          subset_pg <- subset_pg %>% arrange(trip_duration_sec)
          n <- nrow(subset_pg)
        
          if (n == 1) {
            peak_groups_data[[pg]] <- subset_pg
          } else if (n == 2) {
            peak_groups_data[[pg]] <- subset_pg[which.max(subset_pg$trip_duration_sec), ]
          } else {
            mid <- ceiling(n / 2)
            idx <- mid + (n %% 2 == 0) # +1 if even number of rows
            peak_groups_data[[pg]] <- subset_pg[idx, , drop = FALSE]
          }
        }
      }
    
      # Fill missing peak groups from others or non-peak, preserving peak_group label
      if (is.null(peak_groups_data[["1"]])) {
        peak_groups_data[["1"]] <- peak_groups_data[["2"]] %||% peak_groups_data[["3"]]
        if (!is.null(peak_groups_data[["1"]])) {
          peak_groups_data[["1"]]$peak_group <- "1"
        }
      }
      if (is.null(peak_groups_data[["2"]])) {
        peak_groups_data[["2"]] <- peak_groups_data[["1"]] %||% peak_groups_data[["3"]]
        if (!is.null(peak_groups_data[["2"]])) {
          peak_groups_data[["2"]]$peak_group <- "2"
        }
      }
      if (is.null(peak_groups_data[["3"]])) {
        peak_groups_data[["3"]] <- peak_groups_data[["1"]] %||% peak_groups_data[["2"]]
        if (!is.null(peak_groups_data[["3"]])) {
          peak_groups_data[["3"]]$peak_group <- "3"
        }
      }
    
      # Duration-based replacement only if all peak groups exist
      if (!is.null(peak_groups_data[["1"]]) && 
          !is.null(peak_groups_data[["2"]]) && 
          !is.null(peak_groups_data[["3"]])) {
      
        non_peak_duration <- peak_groups_data[["3"]]$trip_duration_sec
        morning_duration <- peak_groups_data[["1"]]$trip_duration_sec
        evening_duration <- peak_groups_data[["2"]]$trip_duration_sec
      
        # Replace morning peak if shorter than non-peak
        if (morning_duration < non_peak_duration) {
          if (evening_duration >= non_peak_duration) {
            peak_groups_data[["1"]] <- peak_groups_data[["2"]]
            peak_groups_data[["1"]]$peak_group <- "1"
          } else {
            peak_groups_data[["1"]] <- peak_groups_data[["3"]]
            peak_groups_data[["1"]]$peak_group <- "1"
          }
        }
      
        # Replace evening peak if shorter than non-peak
        if (evening_duration < non_peak_duration) {
          if (morning_duration >= non_peak_duration) {
            peak_groups_data[["2"]] <- peak_groups_data[["1"]]
            peak_groups_data[["2"]]$peak_group <- "2"
          } else {
            peak_groups_data[["2"]] <- peak_groups_data[["3"]]
            peak_groups_data[["2"]]$peak_group <- "2"
          }
        }
      }
    
      # Combine summaries for this route
      route_summary <- bind_rows(peak_groups_data)
      result_list[[route]] <- route_summary
    }
  
    final_summary <- bind_rows(result_list)
    return(final_summary)
  }

  trip_summary_table <- setDT(select_trip_summary(trip_durations))

  # Filter stop_times using keys from trip_summary_table
  filtered_stop_times <- stop_times[trip_summary_table, on = .(route_id, trip_index), nomatch = 0]

  filtered_stop_times <- filtered_stop_times %>%
    select(route_id, trip_index, stop_name, stop_id, stop_lat,stop_lon, stop_sequence, adjusted_stop_sequence, arrival_time, peak_group)

  # Output
  output_dir <- "Augmented Schedule"
  output_file <- file.path(
    output_dir,
    paste0("Augmented Schedule ", operator, ".csv")
  )
  
  dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)
  fwrite(filtered_stop_times, output_file)
  
  message("✅ Augmented schedule generated for: ", operator)

}

# Augmenting Rapid KL schedule
generate_augmented_schedule("Rapid KL")

# Augmenting MRT Feeder schedule
generate_augmented_schedule("MRT Feeder")

# Load static GTFS data
routes <- fread('GTFS/GTFS_S/Rapid KL/routes.txt', sep = ",")
stops <- fread('GTFS/GTFS_S/Rapid KL/stops.txt', sep = ",")
stop_times <- fread('GTFS/GTFS_S/Rapid KL/stop_times.txt', sep = ",")

# Extract info from trip_id (e.g., "weekend_S4060_S406002_0")
stop_times <- stop_times[, c("day_type", "route_id", "trip_id", "trip_index") := tstrsplit(trip_id, "_")] # Split trip id into several columns.

# Join stop name and coordinates
stop_times <- stop_times %>%
  left_join(stops %>% select(stop_id, stop_name, stop_lat, stop_lon), by = "stop_id") %>% # Retrieve bus stop information as only stop id are in stop_times.
  filter(day_type == "weekday") %>% 
  select(route_id, stop_name, stop_id, stop_lat, stop_lon, stop_sequence, arrival_time, trip_index) # Retrieve needed column

# Sequence correction
stop_times <- stop_times %>%
  group_by(route_id, trip_index) %>% # Check based on trip index and route id.
  mutate(
    diff_seq = stop_sequence - lag(stop_sequence), # Calculate differences between i-th stop and (i-1)-th stop.
    is_restart = !is.na(diff_seq) & diff_seq < 0, # Assign TRUE if there is reset while ignore NA.
    restart_index = if_else(is_restart, row_number(), NA_integer_) # If TRUE, return the row number, says x. Otherwise, return NA.
  ) %>%
  fill(restart_index, .direction = "downup") %>% # Fill NAs with x.
  group_modify(~{
    df <- .
    if (all(is.na(df$restart_index))) {
      return(df %>%
               mutate(adjusted_stop_sequence = stop_sequence) %>%
               select(-diff_seq, -is_restart, -restart_index))
    } # If all restart_index is NA, then maintain the same stop sequence
    restart_i <- min(df$restart_index, na.rm = TRUE) # Find the restart index and ignore NA.
    max_seq_before <- max(df$stop_sequence[1:(restart_i - 1)]) # Find the maximum stop sequence before reset happened.
    df <- df[-restart_i, ] # Remove that row as its the copies of the bus stop of maximum stop sequence.
    df <- df %>%
      mutate(adjusted_stop_sequence = if_else(
        row_number() >= restart_i,
        stop_sequence + max_seq_before - 1, # Continue counting after the max stop sequence, -1 as we remove the reset row.
        stop_sequence # Maintain the stop sequence before max stop sequence (including it).
      ))
    df %>% select(-diff_seq, -is_restart, -restart_index)
  }) %>% 
  ungroup()

stop_times <- setDT(stop_times)

# Ensure trip_index is integer and arrival_time is POSIXct
stop_times <- stop_times %>%
  mutate(
    arrival_time = as.POSIXct(arrival_time, format = "%H:%M:%S", tz = "UTC"),
    trip_index = as.integer(trip_index)
  )

# Compute trip durations and assign normalised_trip
trip_durations <- stop_times %>%
  group_by(route_id, trip_index) %>%
  summarise(
    start_time = min(arrival_time, na.rm = TRUE),
    end_time = max(arrival_time, na.rm = TRUE),
    trip_duration_sec = as.numeric(difftime(end_time, start_time, units = "secs")),
    .groups = "drop"
  ) %>%
  arrange(route_id, start_time) %>%
  group_by(route_id) %>%
  ungroup()

# Classify peak group
trip_durations <- trip_durations %>%
  mutate(
    hour = hour(start_time),
    peak_group = case_when(
      hour >= 6 & hour <= 9 ~ "1",      # Morning Peak
      hour >= 17 & hour <= 20 ~ "2",    # Evening Peak
      TRUE ~ "3"                       # Non-Peak
    )
  ) %>%
  select(-hour)

select_trip_summary <- function(data) {
  result_list <- list()
  
  for (route in unique(data$route_id)) {
    route_data <- data %>% filter(route_id == route)
    
    # Prepare list for peak groups: "3" = Non-Peak, "1" = Morning, "2" = Evening
    peak_groups_data <- list()
    for (pg in c("3", "1", "2")) {
      subset_pg <- route_data %>% filter(peak_group == pg)
      if (nrow(subset_pg) == 0) {
        peak_groups_data[[pg]] <- NULL
      } else {
        subset_pg <- subset_pg %>% arrange(trip_duration_sec)
        n <- nrow(subset_pg)
        
        if (n == 1) {
          peak_groups_data[[pg]] <- subset_pg
        } else if (n == 2) {
          peak_groups_data[[pg]] <- subset_pg[which.max(subset_pg$trip_duration_sec), ]
        } else {
          mid <- ceiling(n / 2)
          idx <- mid + (n %% 2 == 0) # +1 if even number of rows
          peak_groups_data[[pg]] <- subset_pg[idx, , drop = FALSE]
        }
      }
    }
    
    # Fill missing peak groups from others or non-peak, preserving peak_group label
    if (is.null(peak_groups_data[["1"]])) {
      peak_groups_data[["1"]] <- peak_groups_data[["2"]] %||% peak_groups_data[["3"]]
      if (!is.null(peak_groups_data[["1"]])) {
        peak_groups_data[["1"]]$peak_group <- "1"
      }
    }
    if (is.null(peak_groups_data[["2"]])) {
      peak_groups_data[["2"]] <- peak_groups_data[["1"]] %||% peak_groups_data[["3"]]
      if (!is.null(peak_groups_data[["2"]])) {
        peak_groups_data[["2"]]$peak_group <- "2"
      }
    }
    if (is.null(peak_groups_data[["3"]])) {
      peak_groups_data[["3"]] <- peak_groups_data[["1"]] %||% peak_groups_data[["2"]]
      if (!is.null(peak_groups_data[["3"]])) {
        peak_groups_data[["3"]]$peak_group <- "3"
      }
    }
    
    # Duration-based replacement only if all peak groups exist
    if (!is.null(peak_groups_data[["1"]]) && 
        !is.null(peak_groups_data[["2"]]) && 
        !is.null(peak_groups_data[["3"]])) {
      
      non_peak_duration <- peak_groups_data[["3"]]$trip_duration_sec
      morning_duration <- peak_groups_data[["1"]]$trip_duration_sec
      evening_duration <- peak_groups_data[["2"]]$trip_duration_sec
      
      # Replace morning peak if shorter than non-peak
      if (morning_duration < non_peak_duration) {
        if (evening_duration >= non_peak_duration) {
          peak_groups_data[["1"]] <- peak_groups_data[["2"]]
          peak_groups_data[["1"]]$peak_group <- "1"
        } else {
          peak_groups_data[["1"]] <- peak_groups_data[["3"]]
          peak_groups_data[["1"]]$peak_group <- "1"
        }
      }
      
      # Replace evening peak if shorter than non-peak
      if (evening_duration < non_peak_duration) {
        if (morning_duration >= non_peak_duration) {
          peak_groups_data[["2"]] <- peak_groups_data[["1"]]
          peak_groups_data[["2"]]$peak_group <- "2"
        } else {
          peak_groups_data[["2"]] <- peak_groups_data[["3"]]
          peak_groups_data[["2"]]$peak_group <- "2"
        }
      }
    }
    
    # Combine summaries for this route
    route_summary <- bind_rows(peak_groups_data)
    result_list[[route]] <- route_summary
  }
  
  final_summary <- bind_rows(result_list)
  return(final_summary)
}

trip_summary_table <- select_trip_summary(trip_durations)

# Ensure trip_summary_table is data table
trip_summary_table <- setDT(trip_summary_table)

# Filter stop_times using keys from trip_summary_table
filtered_stop_times <- stop_times[trip_summary_table, on = .(route_id, trip_index), nomatch = 0]

filtered_stop_times <- filtered_stop_times %>%
  select(route_id, trip_index, stop_name, stop_id, stop_lat,stop_lon, stop_sequence, adjusted_stop_sequence, arrival_time, peak_group)

# Set path
output_dir <- "Augmented Schedule"
output_file <- file.path(output_dir, "Augmented Schedule.csv")

# Ensure the directory exists
dir.create(output_dir, showWarnings = FALSE, recursive = TRUE)

# Write the file
fwrite(filtered_stop_times, output_file)