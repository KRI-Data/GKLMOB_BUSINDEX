# Load libraries
library(dplyr)
library(tidyr)
library(lubridate)
library(data.table)
library(stringr)
library(ggplot2)

# Helper functions
# Function to detect "bad" cycle based on abnormal stop_id jumps
is_bad_cycle_fn <- function(stop_ids) {
  stop_ids <- as.numeric(stop_ids)      # Ensure numeric type
  diffs <- abs(diff(stop_ids))          # Calculate differences between consecutive stop IDs
  any(diffs > 5, na.rm = TRUE)          # If any jump > 5, consider it a bad cycle
}

# Function to detect "bad" cycle based on abnormal time gaps
is_bad_time_fn <- function(time_in_between) { 
  time_in_between <- as.numeric(time_in_between)  # Ensure numeric type
  diffs <- abs(diff(time_in_between))             # Calculate differences between time gaps
  any(diffs > 60, na.rm = TRUE)                   # If any time gap > 60 minutes, it's considered bad
}

# Function to categorise each time into peak/off peak period
get_peak_group <- function(datetime) {
  hour <- lubridate::hour(datetime)   # Extract hour from timestamp
  dplyr::case_when(
    hour >= 6 & hour <= 9  ~ 1L,  # AM Peak
    hour >= 17 & hour <= 20 ~ 2L, # PM Peak
    TRUE ~ 3L                    # Off Peak
  )
}

# Main processing function
process_file <- function(file_path, stop_reference) {
  
  # Read the CSV file and prepare the data
  df <- fread(file_path) %>%
    mutate(
      arrival_time = ymd_hms(malaysia_time, quiet = TRUE),     # Parse arrival timestamp
      date = as.Date(arrival_time)                             # Extract date
    ) %>%
    arrange(vehicle_id, shift_id, arrival_time)                # Sort chronologically per vehicle and shift
  
  # If the file is empty, return nothing
  if (nrow(df) == 0) return(list(result = NULL, counts = NULL))
  
  # Initialise empty list
  result_list <- list()
  unique_shifts <- df %>% distinct(vehicle_id, shift_id) # Get all unique shifts
  
  # Counter for cycle quality checks
  bad_cycle_count <- 0
  bad_time_count <- 0
  normal_cycle_count <- 0
  
  # Loop through each shifts
  for (i in seq_len(nrow(unique_shifts))) {
    veh <- unique_shifts$vehicle_id[i]
    sh <- unique_shifts$shift_id[i]
    
    # Filter rows belong to this vehicle + shift
    sub_df <- df %>%
      filter(vehicle_id == veh, shift_id == sh) %>%
      arrange(arrival_time)
    
    # Check for bad stop ID jumps
    is_bad_cycle <- is_bad_cycle_fn(sub_df$stop_id)
    if (is_bad_cycle) {
      bad_cycle_count <- bad_cycle_count + 1
      next 
    }
    
    # Compute time gaps between stop arrivals
    sub_df <- sub_df %>%
      mutate(time_diff = as.numeric(difftime(arrival_time, lag(arrival_time), units = "mins")))
    
    # Check for abnormal time gaps
    if (is_bad_time_fn(na.omit(sub_df$time_diff))) {
      bad_time_count <- bad_time_count + 1
      next 
    }
    
    # Join with stop reference
    joined <- stop_reference %>%
      left_join(sub_df, by = c("stop_id", "stop_name")) %>%
      filter(!is.na(arrival_time)) %>%
      mutate(
        vehicle_id = veh,
        shift_id = sh,
        route_id = unique(sub_df$route_id),
        date = unique(sub_df$date),
        is_bad_cycle = FALSE
      )
    
    # Only count as normal if joined has data
    if (nrow(joined) > 0) {
      normal_cycle_count <- normal_cycle_count + 1
      result_list[[length(result_list) + 1]] <- joined
    }
    
  }
  
  # Combine all processed shifts
  full_result <- bind_rows(result_list)
  
  # If all shifts were bad or filtered, return only the counts
  if (nrow(full_result) == 0) return(list(result = NULL, counts = data.table(
    bad_cycle = bad_cycle_count,
    bad_time = bad_time_count,
    normal_cycle = normal_cycle_count
  )))
  
  # Create shift-level summary
  shift_summary <- full_result %>%
    arrange(vehicle_id, shift_id, arrival_time) %>%
    group_by(vehicle_id, shift_id) %>%
    summarise(
      start_stop = first(stop_id),
      end_stop = last(stop_id),
      start_time = min(arrival_time),
      end_time = max(arrival_time),
      .groups = "drop"
    )
  
  # Link consecutive shifts if close in time and stop id
  shift_links <- shift_summary %>%
    arrange(vehicle_id, shift_id) %>%
    group_by(vehicle_id) %>%
    mutate(
      prev_end_stop = lag(end_stop), # Get previous shift’s last stop
      prev_end_time = lag(end_time), # Get previous shift’s end time
      time_gap = as.numeric(difftime(start_time, prev_end_time, units = "hours")),
      
      # Link if:
      # - Previous shift exists
      # - Current shift continues (small stop difference)
      # - Time gap between shifts is short (<= 1 hour)
      
      link_to_prev = !is.na(prev_end_stop) &
        start_stop > prev_end_stop &
        abs(start_stop - prev_end_stop) < 2 &
        time_gap <= 1,
      
      # Group shifts into sequences: new group if not linked
      merge_group = cumsum(!link_to_prev | is.na(link_to_prev))
    ) %>%
    ungroup()
  
  # Add group info to full data
  full_result <- full_result %>%
    left_join(shift_links %>% select(vehicle_id, shift_id, merge_group), 
              by = c("vehicle_id", "shift_id"))
  
  # Annotate arrival sequence and start time per shift
  full_result <- full_result %>%
    group_by(vehicle_id, shift_id) %>%
    mutate(start_time = min(arrival_time, na.rm = TRUE)) %>%
    ungroup() %>%
    arrange(vehicle_id, shift_id, start_time) %>%
    group_by(vehicle_id, shift_id, date) %>%
    mutate(arrival_seq = dense_rank(start_time)) %>%
    ungroup()
  
  # Return both results and summary counts
  counts_df <- data.table(
    bad_cycle = bad_cycle_count,
    bad_time = bad_time_count,
    normal_cycle = normal_cycle_count
  )
  
  return(list(result = full_result, counts = counts_df))
}
