library(dplyr)
library(tidyr)
library(lubridate)
library(data.table)
library(stringr)
library(ggplot2)
library(gridExtra)
library(matrixStats)
library(ggtern)

# Function to check if a cycle is bad
is_bad_cycle_fn <- function(stop_ids) {
  stop_ids <- as.numeric(stop_ids)
  diffs <- abs(diff(stop_ids)) # compute differences of consecutive stops
  any(diffs > 5, na.rm = TRUE)
}

# Function to check if a cycle (time) is bad
is_bad_time_fn <- function(time_in_between) {
  time_in_between <- as.numeric(time_in_between)
  diffs <- abs(diff(time_in_between)) # compute time differences of consecutive stops
  any(diffs > 60, na.rm = TRUE)
}

# Function to get peak group based on hour
get_peak_group <- function(hour) {
  if (hour >= 6 && hour <= 9) {
    return("1")  # Morning Peak
  } else if (hour >= 17 && hour <= 20) {
    return("2")  # Evening Peak
  } else {
    return("3")  # Non-Peak
  }
}

# Main processing function
process_file <- function(file_path, stop_reference) {
  df <- fread(file_path) %>%
    mutate(
      arrival_time = ymd_hms(malaysia_time, quiet = TRUE),
      date = as.Date(arrival_time)
    ) %>%
    arrange(vehicle_id, shift_id, arrival_time)
  
  # If empty data, return NULL results and counts
  if (nrow(df) == 0) return(list(result = NULL, counts = NULL))
  
  result_list <- list()
  unique_shifts <- df %>% distinct(vehicle_id, shift_id)
  
  # Initialize counters
  bad_cycle_count <- 0
  bad_time_count <- 0
  normal_shift_count <- 0
  
  for (i in seq_len(nrow(unique_shifts))) {
    veh <- unique_shifts$vehicle_id[i]
    sh <- unique_shifts$shift_id[i]
    
    sub_df <- df %>%
      filter(vehicle_id == veh, shift_id == sh) %>%
      arrange(arrival_time)
    
    # Check for bad cycle pattern
    is_bad_cycle <- is_bad_cycle_fn(sub_df$stop_id)
    if (is_bad_cycle) {
      bad_cycle_count <- bad_cycle_count + 1
      next
    }
    
    # Check for bad time pattern
    sub_df <- sub_df %>%
      arrange(arrival_time) %>%
      mutate(time_diff = as.numeric(difftime(arrival_time, lag(arrival_time), units = "mins")))
    
    if (is_bad_time_fn(na.omit(sub_df$time_diff))) {
      bad_time_count <- bad_time_count + 1
      next
    }
    
    # Normal shift
    normal_shift_count <- normal_shift_count + 1
    
    joined <- stop_reference %>%
      left_join(sub_df, by = c("stop_id", "stop_name")) %>%
      filter(!is.na(arrival_time)) %>%
      mutate(
        vehicle_id = veh,
        shift_id = sh,
        date = unique(sub_df$date),
        is_bad_cycle = FALSE
      )
    
    result_list[[length(result_list) + 1]] <- joined
  }
  
  full_result <- bind_rows(result_list)
  
  # If no valid data after filtering, return NULL and counts
  if (nrow(full_result) == 0) return(list(result = NULL, counts = data.table(
    bad_shift = bad_cycle_count,
    bad_time = bad_time_count,
    normal_shift = normal_shift_count
  )))
  
  # Add start and end info per shift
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
  
  # Link/merge shifts if gap ≤ 1 hour and stop continuity preserved
  shift_links <- shift_summary %>%
    arrange(vehicle_id, shift_id) %>%
    group_by(vehicle_id) %>%
    mutate(
      prev_end_stop = lag(end_stop),
      prev_end_time = lag(end_time),
      time_gap = as.numeric(difftime(start_time, prev_end_time, units = "hours")),
      link_to_prev = !is.na(prev_end_stop) &
        start_stop > prev_end_stop &
        abs(start_stop - prev_end_stop) < 2 &
        time_gap <= 1,
      merge_group = cumsum(!link_to_prev | is.na(link_to_prev))
    ) %>%
    ungroup()
  
  # Join merge group info back into full result
  full_result <- full_result %>%
    left_join(shift_links %>% select(vehicle_id, shift_id, merge_group), 
              by = c("vehicle_id", "shift_id"))
  
  # Assign start time and arrival sequence
  full_result <- full_result %>%
    group_by(vehicle_id, shift_id) %>%
    mutate(start_time = min(arrival_time, na.rm = TRUE)) %>%
    ungroup() %>%
    arrange(vehicle_id, shift_id, start_time) %>%
    group_by(vehicle_id, shift_id, date) %>%
    mutate(arrival_seq = dense_rank(start_time)) %>%
    ungroup()
  
  # Return list: processed data and counts of shifts
  counts_df <- data.table(
    bad_shift = bad_cycle_count,
    bad_time = bad_time_count,
    normal_shift = normal_shift_count
  )
  
  return(list(result = full_result, counts = counts_df))
}

# Function to calculate time differences per merge group
calculate_time_differences <- function(sub_df, schedule) {
  if (nrow(sub_df) < 2) return(NULL)
  
  min_row <- sub_df[which.min(arrival_time)]
  max_row <- sub_df[which.max(arrival_time)]
  
  time_diff <- as.numeric(max_row$arrival_time - min_row$arrival_time, units = "mins")
  peak_group_id <- get_peak_group(hour(min_row$arrival_time))
  
  sub_schedule <- schedule[route_id == min_row$route_id & peak_group == peak_group_id]
  
  schedule_min <- sub_schedule[stop_name == min_row$stop_name & stop_id == min_row$bus_stop_id, .SD[1]]
  schedule_max <- sub_schedule[stop_name == max_row$stop_name & stop_id == max_row$bus_stop_id, .SD[1]]
  
  if (nrow(schedule_min) == 0 || nrow(schedule_max) == 0) return(NULL)
  
  schedule_time_diff <- as.numeric(schedule_max$arrival_time - schedule_min$arrival_time, units = "mins")
  if (is.na(schedule_time_diff) || schedule_time_diff == 0) return(NULL)
  
  time_delay <- time_diff - schedule_time_diff
  time_delay_ratio <- time_delay / schedule_time_diff
  
  return(data.table(
    route_id = min_row$route_id,
    peak_group = peak_group_id,
    time_diff = time_diff,
    schedule_time_diff = schedule_time_diff,
    time_delay = time_delay,
    time_delay_ratio = time_delay_ratio
  ))
}