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

# Main Execution
schedule <- fread('Augmented Schedule/Augmented Schedule.csv')
schedule <- setDT(schedule)

# Define folder and list of route subfolders
base_dir <- "Output/Final Matched Data/Rapid KL/2025_04"
route_folders <- list.dirs(path = base_dir, full.names = FALSE, recursive = FALSE)

# Initialize empty list
all_results_list <- list()
all_counts_list <- list()

# Loop through each route folder
for (route in route_folders) {
  message("Processing route: ", route)
  folder_path <- file.path(base_dir, route)
  
  # List all matched data files
  matched_files <- list.files(folder_path, pattern = "^matched_.*\\.csv$", full.names = TRUE)
  
  for (file_path in matched_files) {
    file_name <- basename(file_path)
    
    # Extract route_id and date
    match_info <- str_match(file_name, "^matched_(.+)_(\\d{4}_\\d{2}_\\d{2})\\.csv$")
    
    if (is.na(match_info[1, 2]) || is.na(match_info[1, 3])) next
    
    route_id <- match_info[1, 2]
    date_str <- match_info[1, 3]
    
    # Create stop reference for matching
    stop_reference <- fread(file_path) %>%
      distinct(stop_id, stop_name) %>%
      arrange(stop_id)
    
    # Process the file
    processed <- tryCatch({
      process_file(file_path, stop_reference)
    }, error = function(e) {
      message("Error processing file ", file_path, ": ", e$message)
      return(list(result = NULL, counts = NULL))
    })
    
    result_df <- processed$result
    counts_df <- processed$counts
    
    if (is.null(result_df) || nrow(result_df) == 0) next # Skip if no results
    
    # Append metadata
    result_df <- setDT(result_df)
    result_df$route_id <- route_id
    result_df$date <- as.Date(result_df$arrival_time)
    all_results_list[[length(all_results_list) + 1]] <- result_df
    
    if (!is.null(counts_df)) {
      counts_df[, route_id := route_id]
      counts_df[, date := date_str]
      all_counts_list[[length(all_counts_list) + 1]] <- counts_df
    }
  }
}

# Combine all full results
all_results <- rbindlist(all_results_list, use.names = TRUE, fill = TRUE)

# Combine all counts
all_counts <- rbindlist(all_counts_list, use.names = TRUE, fill = TRUE)

# Schedule Adjustments & Cleaning
# Fix known stop name / ID issues
all_results <- all_results %>%
  mutate(
    stop_name = case_when(
      route_id == "T2220" & stop_name == "WANGSA WALK MALL" ~ "KL747 WANGSA WALK (TIMUR)", # changing name of the bus stop
      route_id == "S1080" & stop_name == "MARDI" ~ "MARDI (OPP)",
      route_id == "T8500" & stop_name == "(M) KL1163 DC MALL (TIMUR)" ~ "KL1162 DC MALL",
      route_id == "S1070" & stop_name == "KJ332 PANGSAPURI SUAKASIH (OPP)" ~ "PANGSAPURI SUAKASIH",
      route_id == "S1070" & stop_name == "PETRONAS BTHO 2 (OPP)" ~ "PETRONAS BTHO 2",
      route_id == "S1070" & stop_name == "SMK BTHO 2 (OPP)" ~ "SMK BTHO 2",
      route_id == "S1070" & stop_name == "SK BTHO 2 (OPP)" ~ "SMK BTHO 2",
      route_id == "U1710" & stop_name == "MONOREL CHOW KIT" ~ "(M) KL52 MONORAIL CHOWKIT",
      TRUE ~ stop_name
    ),
    bus_stop_id = case_when(
      route_id == "S1070" & bus_stop_id == 1003180 ~ 1003179, # changing stop id for apartment netizen
      TRUE ~ bus_stop_id
    )
  )

# Add missing scheduled arrival times
schedule <- schedule %>%
  arrange(route_id, peak_group) %>%  # Ensure logical row order
  group_by(route_id) %>%
  mutate(
    arrival_time = case_when(
      route_id == "T5810" & stop_id == 1005055 & peak_group == 3 ~ lag(arrival_time) + seconds(498), # add time for NA for arrival time
      route_id == "T5810" & stop_id == 1005057 & peak_group == 3 ~ lag(arrival_time, 2) + seconds(540),
      route_id == "U2020" & stop_id == 1000895 & peak_group == 3 ~ lag(arrival_time) + seconds(53),
      route_id == "U2020" & stop_id == 1000141 & peak_group == 3 ~ lag(arrival_time, 2) + seconds(117),
      route_id == "U2020" & stop_id == 1000880 & peak_group == 3 ~ lag(arrival_time, 3) + seconds(196),
      route_id == "U2020" & stop_id == 1002132 & peak_group == 3 ~ lag(arrival_time, 4) + seconds(320),
      TRUE ~ arrival_time
    )
  ) %>%
  ungroup()

# Helper function
# Function to calculate_time_differences between real time cycle and scheduled cycle
calculate_time_differences <- function(sub_df, schedule) {
  if (nrow(sub_df) < 2) return(NULL)
  
  # Identify the last row using gps_id
  max_row <- sub_df[which.max(gps_id)]
  
  # Observed time difference = last arrival - start of trip
  time_diff <- as.numeric(max_row$arrival_time - max_row$start_time, units = "mins")
  
  # Determine peak group using start_time
  peak_group_id <- get_peak_group(hour(max_row$start_time))
  
  # Get relevant schedule subset
  sub_schedule <- schedule[route_id == max_row$route_id & peak_group == peak_group_id]
  
  # Match scheduled max row
  schedule_max <- sub_schedule[stop_id == max_row$bus_stop_id, .SD[1]]
  
  # Check if valid scheduled time exists
  if (nrow(schedule_max) == 0) return(NULL)
  
  schedule_time_diff <- as.numeric(schedule_max$arrival_time - schedule_max$start_time, units = "mins")
  
  # Final delay metrics
  time_delay <- time_diff - schedule_time_diff
  time_delay_ratio <- time_delay / schedule_time_diff
  
  return(data.table(
    route_id = max_row$route_id,
    peak_group = peak_group_id,
    time_diff = time_diff,
    schedule_time_diff = schedule_time_diff,
    time_delay = time_delay,
    time_delay_ratio = time_delay_ratio
  ))
}

# Get all unique route IDs
route_ids <- unique(all_results$route_id)

# Initialise empty list to store joined results for all routes
all_joined_results <- list()

# Function to calculate_time_differences between real time cycle and scheduled cycle
calculate_time_differences <- function(sub_df, schedule) {
  if (nrow(sub_df) < 2) return(NULL)
  
  # Identify the last row using gps_id
  max_row <- sub_df[which.max(gps_id)]
  
  # Observed time difference = last arrival - start of trip
  time_diff <- as.numeric(max_row$arrival_time - max_row$start_time, units = "mins")
  
  # Determine peak group using start_time
  peak_group_id <- get_peak_group(hour(max_row$start_time))
  
  # Get relevant schedule subset
  sub_schedule <- schedule[route_id == max_row$route_id & peak_group == peak_group_id]
  
  # Match scheduled max row
  schedule_max <- sub_schedule[stop_id == max_row$bus_stop_id, .SD[1]]
  
  # Check if valid scheduled time exists
  if (nrow(schedule_max) == 0) return(NULL)
  
  schedule_time_diff <- as.numeric(schedule_max$arrival_time - schedule_max$start_time, units = "mins")
  
  # Final delay metrics
  time_delay <- time_diff - schedule_time_diff
  time_delay_ratio <- time_delay / schedule_time_diff
  
  return(data.table(
    route_id = max_row$route_id,
    peak_group = peak_group_id,
    time_diff = time_diff,
    schedule_time_diff = schedule_time_diff,
    time_delay = time_delay,
    time_delay_ratio = time_delay_ratio
  ))
}

# Get all unique route IDs
route_ids <- unique(all_results$route_id)

# List to store joined results for all routes
all_joined_results <- list()

# Loop over each route
for (r_id in route_ids) {
  message("Processing route: ", r_id)
  
  # Preprocess actual data
  route_data <- all_results %>%
    filter(route_id == r_id) %>%
    mutate(
      time_diff = as.numeric(arrival_time - start_time, units = "mins"),
      peak_group = as.numeric(get_peak_group(start_time)),
      row_id = row_number()
    ) %>%
    group_by(vehicle_id, route_id, merge_group) %>%
    filter(gps_id == (gps_id), time_diff != 0) %>%
    ungroup()
  
  route_data <- all_results %>%
    filter(route_id == r_id) %>%
    mutate(
      time_diff = as.numeric(arrival_time - start_time, units = "mins"),
      peak_group = as.numeric(get_peak_group(start_time)),
      row_id = row_number()
    ) %>%
    group_by(vehicle_id, route_id, merge_group, date) %>%
    slice_tail(n = 1) %>% 
    filter(gps_id == (gps_id), time_diff != 0) %>% # cycle that only have 1 stop will be excluded to avoid confusion on first and last stop.
    ungroup()
  
  # Skip if there's no data
  if (nrow(route_data) == 0) next
  
  # Preprocess schedule
  route_schedule <- schedule %>%
    filter(route_id == r_id) %>%
    group_by(route_id, peak_group) %>%
    mutate(schedule_time_diff = as.numeric(arrival_time - first(arrival_time), units = "mins")) %>%
    ungroup()
  
  # Match best schedule row for each data row
  matched_rows <- vector("list", nrow(route_data))
  
  for (i in seq_len(nrow(route_data))) {
    current_row <- route_data[i, ]
    
    possible_schedule <- route_schedule %>%
      filter(peak_group == current_row$peak_group) %>%
      filter(stop_name == current_row$stop_name | stop_id == current_row$bus_stop_id) %>%
      mutate(
        time_gap = current_row$time_diff - schedule_time_diff,
        row_id = current_row$row_id
      ) %>%
      slice_min(time_gap, with_ties = FALSE)
    
    matched_rows[[i]] <- possible_schedule
  }
  
  # Combine matched rows and join back to original
  schedule_matched <- bind_rows(matched_rows)
  
  route_joined <- route_data %>%
    left_join(
      schedule_matched %>%
        select(row_id, schedule_time_diff_best = schedule_time_diff, time_gap),
      by = "row_id"
    )
  
  # Store for later combining
  all_joined_results[[r_id]] <- route_joined
}

# Combine all routes into one big dataframe
final_joined_results <- bind_rows(all_joined_results)

# Count used cycle for index
used_cycle_counts <- final_joined_results %>%
  group_by(route_id, date) %>%
  summarise(used_cycle = n(), .groups = "drop")

all_counts <- all_counts %>%
  mutate(date = ymd(str_replace_all(date, "_", "-"))) %>%
  left_join(used_cycle_counts, by = c("route_id", "date")) 

all_counts <- all_counts %>%
  select(route_id, date, bad_cycle, bad_time, normal_cycle, used_cycle)

# fwrite(all_counts, "Output/test/Count/count_2025_04.csv")