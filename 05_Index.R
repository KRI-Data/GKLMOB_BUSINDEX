# Install libraries
install.packages("dplyr")
install.packages("tidyr")
install.packages("lubridate")
install.packages("data.table")
install.packages("stringr")
install.packages("ggplot")
install.packages("ggtern")
install.packages("Metrics")

# Load libraries
library(dplyr)
library(tidyr)
library(lubridate)
library(data.table)
library(stringr)
library(ggplot2)
library(Metrics)

# Helper functions
is_bad_cycle_fn <- function(stop_ids) {

  "
    This is a helper function to detect abnormal stop_id jumps between consecutive bus stops

    stop_ids: sequence of each bus stop from first stop

    returns: TRUE if the difference between two stop_ids > 5, otherwise FALSE
  "

  stop_ids <- as.numeric(stop_ids)      # Ensure numeric type
  diffs <- abs(diff(stop_ids))          # Calculate differences between consecutive stop IDs
  any(diffs > 5, na.rm = TRUE)          # If any jump > 5, consider it a bad cycle
}

is_bad_time_fn <- function(time_in_between) { 

  "
    This is a helper function to detect abnormal time gaps between consecutive bus stops

    time_in_between: differences of bus departure time between bus stops

    returns: TRUE if the difference time_in_between > 60 minutes, otherwise FALSE
  "

  time_in_between <- as.numeric(time_in_between)  # Ensure numeric type
  diffs <- abs(diff(time_in_between))             # Calculate differences between time gaps
  any(diffs > 60, na.rm = TRUE)                   # If any time gap > 60 minutes, it's considered bad
}

get_peak_group <- function(datetime) {

  "
    This is a helper function to categorise each cycle according to peak/non-peak hour

    datetime: time

    returns: 1L if its between 06:00:00 and 09:00:00 (morning peak hour), 2L if its between 17:00:00 and 20:00:00 (evening peak hour), otherwise 3L (non-peak hour)
  "

  hour <- lubridate::hour(datetime)   # Extract hour from timestamp
  dplyr::case_when(
    hour >= 6 & hour <= 9  ~ 1L,  # AM Peak
    hour >= 17 & hour <= 20 ~ 2L, # PM Peak
    TRUE ~ 3L                    # Off Peak
  )
}

process_file <- function(file_path, stop_reference) {

  "
    This is a processing function to prepare and filter data for index

    file_path: Final Matched Data path obtained from 04_merge_rt_static_gtfs.R
    stop_reference: stop_id column from matched_{route}_{date}.csv

    returns: full_result (filtered data), count (number of normal cycle and cycle with abnormal time gaps and stop jumps)
  "
  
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

filter_data <- function(operator, months) {

  "
    This is a function that compile and filter all final matched data for each route of the operator (Rapid KL or MRT Feeder)

    operator: Rapid KL or MRT Feeder
    months: a vector list of month to be use for index. e.g: c('2025_04', '2025_05', '2025_06')

    returns: all_result (filtered data for each route), all_count (number of normal cycle and cycle with abnormal time gaps and stop jumps for each route)
  "

  # Prepare schedule based on operator
  if (operator == "Rapid KL") {

    schedule <- fread('Augmented Schedule/Augmented Schedule Rapid KL.csv')
    schedule <- setDT(schedule)

  } else {

    # MRT Feeder
    schedule <- fread('Augmented Schedule/Augmented Schedule MRT Feeder.csv')
    schedule <- setDT(schedule)

    # Obtain route information
    route <- fread('GTFS/GTFS_S/MRT Feeder/routes.txt')

    schedule <- schedule %>%
      left_join(route %>% select(route_id, route_long_name), by = 'route_id') %>%
      select(route_long_name, route_id, trip_index, stop_name, stop_id, stop_lat, stop_lon, stop_sequence,
             adjusted_stop_sequence, arrival_time, peak_group)

    schedule <- schedule %>%
      rename(route_code = route_id,
             route_id = route_long_name)
    
  }

  # Define parent directory 
  parent_dir <- file.path("Output", "Final Matched Data", operator)

  # Initialise empty lists for results and counts
  all_results_list <- list()
  all_counts_list <- list()

  # Loop through each month folder
  for (month_dir in months) {
    base_dir <- file.path(parent_dir, month_dir)
    route_folders <- list.dirs(path = base_dir, full.names = FALSE, recursive = FALSE)
  
    for (route in route_folders) {
      message("Processing ", month_dir, " route: ", route)
      folder_path <- file.path(base_dir, route)
    
      matched_files <- list.files(folder_path, pattern = "^matched_.*\\.csv$", full.names = TRUE)
    
      for (file_path in matched_files) {
        file_name <- basename(file_path)
        match_info <- str_match(file_name, "^matched_(.+)_(\\d{4}_\\d{2}_\\d{2})\\.csv$")
      
        if (is.na(match_info[1, 2]) || is.na(match_info[1, 3])) next
      
        route_id <- match_info[1, 2]
        date_str <- match_info[1, 3]
      
        stop_reference <- fread(file_path) %>%
          distinct(stop_id, stop_name) %>%
          arrange(stop_id)
      
        processed <- tryCatch({
          process_file(file_path, stop_reference)
        }, error = function(e) {
          message("Error processing file ", file_path, ": ", e$message)
          return(list(result = NULL, counts = NULL))
        })
      
        result_df <- processed$result
        counts_df <- processed$counts
      
        if (is.null(result_df) || nrow(result_df) == 0) next
      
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
  }

  # Combine all results and counts
  all_results <- rbindlist(all_results_list, use.names = TRUE, fill = TRUE)
  all_counts <- rbindlist(all_counts_list, use.names = TRUE, fill = TRUE)

  # Schedule adjustments & cleaning
  if (operator == "Rapid KL") {

    # Fix known stop name/ID issues
    all_results <- all_results %>%
      mutate(
        stop_name = case_when(
          route_id == "T2220" & stop_name == "WANGSA WALK MALL" ~ "KL747 WANGSA WALK (TIMUR)", # changing name of the bus stop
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

    # Add missing scheduled arrival times manually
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

  } else {

    # MRT Feeder
    # Get the max stop_sequence per route_id and peak_group
    max_stops <- schedule %>%
      group_by(route_id) %>%
      summarise(max_seq = max(stop_sequence, na.rm = TRUE), .groups = "drop")

    # Join stop_sequence and peak_group information into all_results
    all_with_seq <- all_results %>%
      left_join(max_stops, by = c("route_id"))

    # Keep rows that are strictly before the last scheduled stop
    all_results <- all_with_seq %>%
      filter(stop_id < max_seq | is.na(stop_id)) %>%
      select(colnames(all_results)) # restore only original columns

  }

  # Save globally
  all_results <<- all_results
  all_counts  <<- all_counts
  schedule <<- schedule

}

incomplete_date <- function(operator) {

  "
    This is a function to call list of date with incomplete data

    operator : Rapid KL or MRT Feeder

    return: incomplete date (list of date with incomplete data according to operator)
  "

  file_path <- file.path("Incomplete Data", paste0(str_replace_all(operator, " ", "_", "_date.csv"))
  incomplete_date <<- fread(file_path)
  
}

general_summaries <- function() {
  
  "
    This is a function to summarise bus cycle of the operator based on the all_result obtained previously

    operator: Rapid KL or MRT Feeder

    return: route_median (list of median duration for a bus cycle of each route), 
            operator_median (median duration for the entire operator), 
            per_day (number of buses and route per day)

  "
  
  cycle_time <- all_results %>%
    group_by(route_id, vehicle_id, date, merge_group)%>%
    summarise(
      cycle_duration = sum(time_diff, na.rm= TRUE),
      .groups = "drop"
    ) %>%
    filter(cycle_duration > 0) %>%
    filter(!date %in% incomplete_date$V1)
  
  # Overall median per route (for each day)
  daily_median <- cycle_time %>%
    group_by(route_id, date) %>%
    summarise(
      median_cycle_duration = median(cycle_duration, na.rm = TRUE),
      .groups = "drop"
    )

  daily_median_per_month_per_route <<- daily_median %>%
    mutate(month = floor_date(date, unit = "month")) %>%
    group_by(route_id, month) %>%
    summarise(
      median_cycle_duration = median(median_cycle_duration, na.rm = TRUE),
      .groups = "drop"
    )
  
  # Overall median per route (across all days)
  route_median <<- daily_median %>%
    group_by(route_id) %>%
    summarise(
      overall_median_cycle = median(median_cycle_duration, na.rm = TRUE),
      .groups = "drop"
    )
  
  # Overall median (across all routes)
  operator_median <<- route_median %>%
    summarise(
      overall_median_all_routes = median(overall_median_cycle, na.rm = TRUE)
    )
  
  per_day_per_route <- all_results %>%
    group_by(date, route_id) %>%
    summarise(
      n_buses  = n_distinct(vehicle_id),
      n_cycles = n_distinct(merge_group),
      .groups = "drop"
    )
  
  # Number of buses and routes per day
  per_day <<- per_day_per_route %>%
    group_by(date) %>%
    summarise(
      n_routes = n_distinct(route_id),
      n_buses  = sum(n_buses),
      .groups = "drop"
    ) %>%
    filter(!date %in% incomplete_date$V1)
  
}

prepare_index_data <- function() {

  "
    This is a function to Preprocess filtered final matched data for index.

    return: all_counts (consists of number of bad_cycle, bad_time, normal_cycle, and used cycle for each routes and day)
            data (preprocessed and filtered data for index calculation)
            data_na (preprocessed and filtered data that contain NA for test)
  "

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
        peak_group = as.numeric(get_peak_group(start_time)),
        row_id = row_number()
      ) %>%
      group_by(vehicle_id, route_id, merge_group, date) %>%
      filter(gps_id == (gps_id), time_diff != 0) %>% # cycle that only have 1 stop will be excluded to avoid confusion on first and last stop.
      ungroup()
  
    # Skip if there's no data
    if (nrow(route_data) == 0) next
  
    # Preprocess schedule
    route_schedule <- schedule %>%
      filter(route_id == r_id) %>%
      group_by(route_id, peak_group) %>%
      mutate(schedule_time_diff = as.numeric(difftime(arrival_time, lag(arrival_time), units = "mins"))) %>%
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
    summarise(used_cycle = n_distinct(merge_group), .groups = "drop")

  all_counts <- all_counts %>%
    mutate(date = ymd(str_replace_all(date, "_", "-"))) %>%
    left_join(used_cycle_counts, by = c("route_id", "date")) 

  all_counts <<- all_counts %>%
    select(route_id, date, bad_cycle, bad_time, normal_cycle, used_cycle)

  # Select relevant columns
  full_data <- final_joined_results %>%
    select(date, route_id, stop_name, bus_stop_id, peak_group, arrival_time, time_diff, schedule_time_diff_best, time_gap, merge_group)

  # Split based on whether schedule_time_diff_best is NA
  index_data <<- full_data %>%
    filter(!is.na(schedule_time_diff_best)) %>%
    as.data.table()

  index_data_na <<- full_data %>%
    filter(is.na(schedule_time_diff_best)) %>%
    as.data.table()

}

calculate_index_component <- function() {

  "
    This is a function to calculate BPI component

    return: index_dt (table consisting BPI result for each route and its component)
            reg_data (index component data use for regression)
            new_data (index component data for latest month)
  "

  dt <- index_data %>%
    select(date, route_id, merge_group, stop_name, peak_group,
      arrival_time, time_diff, schedule_time_diff_best, time_gap) %>%
    filter(schedule_time_diff_best > 0) %>%
    mutate(
      d_i = case_when(
        time_gap < -1 ~ -1 - time_gap,
        time_gap > 5 ~ time_gap - 5,
        time_gap >= -1 & time_gap <= 5 ~ 0
      ),
      status = case_when(
        time_gap < -1 ~ "early",
        time_gap > 5 ~ "late",
        time_gap >= -1 & time_gap <= 5 ~ "on time"
      )
    )

  dt_summary <- index_data %>%
    group_by(route_id, date, merge_group) %>%
    summarise(
      on_time_count = sum(status == "on time", na.rm = TRUE),
      late_count    = sum(status == "late", na.rm = TRUE),
      early_count   = sum(status == "early", na.rm = TRUE),
      total_schedule_duration = sum(schedule_time_diff_best, na.rm = TRUE), #max for cummulative, sum for relative
      total_d_i = sum(d_i, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      d_over_s = total_d_i/total_schedule_duration
    ) %>%
    mutate(
      dominant_status = case_when(
        on_time_count > late_count & on_time_count > early_count ~ "on time",
        late_count > early_count & late_count > on_time_count    ~ "late",
        early_count > late_count & early_count > on_time_count   ~ "early",
        TRUE ~ "tie"
      ),
      overall_status = if_else(dominant_status == "on time", "on_time", "not_on_time")
    )

  index_dt <<- dt_summary %>%
    group_by(date, route_id) %>%
    summarise(
      n_on_time = sum(on_time_count, na.rm = TRUE),
      n_late    = sum(late_count, na.rm = TRUE),
      n_early   = sum(early_count, na.rm = TRUE),
      mae_ratio = mean(d_over_s, na.rm = TRUE),
      total_schedule_duration = max(total_schedule_duration, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(
      n = n_on_time + n_late + n_early,   # total events
      otp = n_on_time / n,                # proportion on-time
      normalised_mae = if_else(mae_ratio >= 1, 1, mae_ratio)
    ) %>% # to avoid log(0)
    filter(!date %in% incomplete_date$V1)

  reg_data <<- index_dt %>%
    filter(date < as.Date("2025-07-01"))

  new_data <<- index_dt %>%
    filter(date >= as.Date("2025-07-01")) %>%
    mutate(
      BPI = otp * (1 - normalised_mae)
    )

}

regression <- function(holdout) {

  "
    This is a function for regression and validation depending on method

    holdout: Random (Random Holdout Validation: Split data 60/40 randomly) or Temporal (Temporal Holdout Validation: Split data based on month - April and May as train and Jun as test)

    return: reg_model (result of the regression)
            results (result from validation)
  "


  reg_dt <- reg_data %>%
    mutate(
      x1 = otp,
      x2 = 1- normalised_mae,
      I = x1 * x2
    ) %>%
    filter(I > 0) %>% # to avoid log(0)
    mutate(
      log_x1 = log(x1),
      x2_sq = x2^(2),
      log_I = log(I)
    ) %>%
    dplyr::select(date, route_id,n,total_schedule_duration, x1, x2, I, log_x1, x2_sq, log_I)

  if (holdout == "Random") {

    # Random Holdout Validation
    set.seed(123)  # For reproducibility

    # Shuffle and assign row indices
    reg_dt <- reg_dt %>%
      mutate(row_id = row_number())

    n <- nrow(reg_dt)
    n_train <- floor(0.6 * n)

    # Sample row indices
    train_indices <- sample(reg_dt$row_id, n_train)
    test_indices <- setdiff(reg_dt$row_id, train_indices)

    # Split the data
    train_reg <- reg_dt %>% filter(row_id %in% train_indices)
    test_reg  <- reg_dt %>% filter(row_id %in% test_indices)

  } else {

    # Temporal Holdout Validation
    train_reg <- reg_dt %>%
      filter(month(date) %in% c(4, 5))

    test_reg <- reg_dt %>%
      filter(month(date) == 6)

  }

  reg_model <<- lm(log_I ~ log_x1 + x2_sq + x2, data = train_reg)
  summary(reg_model)
  par(mfrow = c(2, 2))  # 2 rows, 2 columns
  plot(reg_model)

  # Predict log_I and I on test data
  test_reg <- test_reg %>%
    mutate(log_I_hat = predict(reg_model, newdata = test_reg),
      I_hat = exp(log_I_hat)
    )

  # Predicted log_I vs Actual log_I
  ggplot(test_reg, aes(x = log_I, y = log_I_hat)) +
    geom_point(alpha = 0.5) +
    geom_abline(slope = 1, intercept = 0, color = "red", linetype = "dashed") +
    labs(title = "Predicted vs Actual (Test Set)", x = "Actual log_I", y = "Predicted log_I") +
    theme_minimal()

  mae(test_reg$log_I, test_reg$log_I_hat)
  rmse(test_reg$log_I, test_reg$log_I_hat)

  # Remove zero actuals
  test_nonzero <- test_reg %>% filter(log_I != 0)

  # Now calculate MAPE
  mape(test_nonzero$log_I, test_nonzero$log_I_hat) * 100

  summary(lm(log_I ~ log_I_hat, data = test_reg))$r.squared

  # Predicted I vs Actual I
  ggplot(test_reg, aes(x = I, y = I_hat)) +
    geom_point(alpha = 0.5) +
    geom_abline(slope = 1, intercept = 0, color = "blue", linetype = "dashed") +
    labs(
      title = "Predicted vs Actual Bus Efficiency Index (I)",
      x = "Actual I",
      y = "Predicted Î"
    ) +
    theme_minimal()

  results <<- data.frame(
    Metric = c("MAE", "RMSE", "MAPE (%)", "R-squared"),
    Value = c(
      mae(test_reg$I, test_reg$I_hat),
      rmse(test_reg$I, test_reg$I_hat),
      mape(test_reg$I, test_reg$I_hat) * 100,
      summary(lm(I ~ I_hat, data = test_reg))$r.squared
    )
  )
}

# Main Execution
schedule <- fread('Augmented Schedule/Augmented Schedule.csv')
schedule <- setDT(schedule)

#--------- Only for MRT ------------#
#route <- fread("GTFS/GTFS_S/MRT Feeder/routes.txt")

#schedule <- schedule %>%
#  left_join(route %>% select(route_id, route_long_name), by = "route_id") %>%
#  select(route_long_name, route_id, trip_index, stop_name, stop_id, stop_lat, stop_lon, stop_sequence
#         , adjusted_stop_sequence, arrival_time, peak_group)

#schedule <- schedule %>%
#  rename(route_code = route_id,
#         route_id = route_long_name)

#-----------------------------------#

# Define the parent directory and the list of months to process
parent_dir <- "Output/Final Matched Data/Rapid KL"
months <- c("2025_04", "2025_05", "2025_06") # Add new month dataset if needed

# Initialize empty list
all_results_list <- list()
all_counts_list <- list()

# Loop through each month folder
for (month_dir in months) {
  base_dir <- file.path(parent_dir, month_dir)
  route_folders <- list.dirs(path = base_dir, full.names = FALSE, recursive = FALSE)
  
  # Loop through each route folder
  for (route in route_folders) {
    message("Processing ", month_dir, " route: ", route)
    folder_path <- file.path(base_dir, route)
    
    matched_files <- list.files(folder_path, pattern = "^matched_.*\\.csv$", full.names = TRUE)
    
    for (file_path in matched_files) {
      file_name <- basename(file_path)
      match_info <- str_match(file_name, "^matched_(.+)_(\\d{4}_\\d{2}_\\d{2})\\.csv$")
      
      if (is.na(match_info[1, 2]) || is.na(match_info[1, 3])) next
      
      route_id <- match_info[1, 2]
      date_str <- match_info[1, 3]
      
      stop_reference <- fread(file_path) %>%
        distinct(stop_id, stop_name) %>%
        arrange(stop_id)
      
      processed <- tryCatch({
        process_file(file_path, stop_reference)
      }, error = function(e) {
        message("Error processing file ", file_path, ": ", e$message)
        return(list(result = NULL, counts = NULL))
      })
      
      result_df <- processed$result
      counts_df <- processed$counts
      
      if (is.null(result_df) || nrow(result_df) == 0) next
      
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
}

# Combine all full results
all_results <- rbindlist(all_results_list, use.names = TRUE, fill = TRUE)

# Combine all counts
all_counts <- rbindlist(all_counts_list, use.names = TRUE, fill = TRUE)

# Schedule Adjustments & Cleaning
# For Rapid KL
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

# For MRT
# Get the max stop_sequence per route_id and peak_group
#max_stops <- schedule %>%
#  group_by(route_id) %>%
#  summarise(max_seq = max(stop_sequence, na.rm = TRUE), .groups = "drop")

# Join stop_sequence and peak_group info into all_results
#all_with_seq <- all_results %>%
#  left_join(max_stops, by = c("route_id" ))

# Keep rows that are strictly before the last scheduled stop
#all_results <- all_with_seq %>%
#  filter(stop_id < max_seq | is.na(stop_id)) %>%
#  select(colnames(all_results))   # restore only original columns

# Add cycle time for each route to check duration
cycle_time <- all_results %>%
  group_by(route_id, vehicle_id, date, merge_group) %>%
  summarise(
    cycle_duration = sum(time_diff, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  filter(cycle_duration > 0) %>%
  filter(!date %in% rapid_date) # Rapid KL
#  filter(!date %in% mrt_date) # MRT

# --------- General summaries --------------#
daily_median <- cycle_time %>%
  group_by(route_id, date) %>%
  summarise(
    median_cycle_duration = median(cycle_duration, na.rm = TRUE),
    .groups = "drop"
  )

# 2. Overall median per route (across all days)
route_median <- daily_median %>%
  group_by(route_id) %>%
  summarise(
    overall_median_cycle = median(median_cycle_duration, na.rm = TRUE),
    .groups = "drop"
  )

# 3. Grand overall median (across all routes)
grand_median <- route_median %>%
  summarise(
    overall_median_all_routes = median(overall_median_cycle, na.rm = TRUE)
  )

buses_per_day_route <- all_results %>%
  group_by(date, route_id) %>%
  summarise(n_buses = n_distinct(vehicle_id), .groups = "drop")

routes_per_day <- all_results %>%
  group_by(date) %>%
  summarise(n_routes = n_distinct(route_id), .groups = "drop")

per_day_per_route <- all_results %>%
  group_by(date, route_id) %>%
  summarise(
    n_buses  = n_distinct(vehicle_id),
    n_cycles = n_distinct(merge_group),
    .groups = "drop"
  )

per_day <- per_day_per_route %>%
  group_by(date) %>%
  summarise(
    n_routes = n_distinct(route_id),
    n_buses  = sum(n_buses),
    .groups = "drop"
  ) %>%
  filter(!date %in% rapid_date) # Rapid KL
#  filter(!date %in% mrt_date) # MRT

#write.csv(per_day,
#          "Output/test/Count/summary_Rapid_KL.csv",
#          row.names = FALSE)

#---------------------------------#

# Get all unique route IDs
route_ids <- unique(all_results$route_id)

# Initialise empty list to store joined results for all routes
all_joined_results <- list()

# Loop over each route
for (r_id in route_ids) {
  message("Processing route: ", r_id)
  
  # Preprocess actual data
  route_data <- all_results %>%
    filter(route_id == r_id) %>%
    mutate(
      #time_diff = as.numeric(arrival_time - start_time, units = "mins"), # cummulative, hide if relative time gap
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
    #mutate(schedule_time_diff = as.numeric(arrival_time - first(arrival_time), units = "mins")) %>% # cummulative
    mutate(schedule_time_diff = as.numeric(difftime(arrival_time, lag(arrival_time), units = "mins"))) %>% # relative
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

# fwrite(all_counts, "Output/test/Count/count_rapid_kl.csv")

# Select relevant columns
full_data <- final_joined_results %>%
  select(date, route_id, stop_name, bus_stop_id, peak_group, arrival_time, time_diff, schedule_time_diff_best, time_gap, merge_group)

# Split based on whether schedule_time_diff_best is NA
data <- full_data %>%
  filter(!is.na(schedule_time_diff_best)) %>%
  as.data.table()

data_na <- full_data %>%
  filter(is.na(schedule_time_diff_best)) %>%
  as.data.table()

# fwrite(data_na, "Output/test/NA/na_schedule_time_rapid_kl.csv")

# Index Calculations
# Preprocess full dataset
# Preprocess full dataset with row-wise mae_ratio_i
# Preprocess full dataset and compute d_i and d_i / s_i
index_data <- data %>%
  select(date, route_id, stop_name, peak_group, arrival_time, time_diff, schedule_time_diff_best, time_gap) %>%
  filter(schedule_time_diff_best) %>%
  mutate(
    d_i = case_when(
      time_gap < -1 ~ -1 - time_gap,
      time_gap > 5 ~ time_gap - 5,
      time_gap >= -1 & time_gap <= 5 ~ 0
    ),
    status = case_when(
      time_gap < -1 ~ "early",
      time_gap > 5 ~ "late",
      time_gap >= -1 & time_gap <= 5 ~ "on time"
    )
  )

index_data_summary <- index_data %>%
  group_by(route_id, date, merge_group) %>%
  summarise(
    on_time_count = sum(status == "on time", na.rm = TRUE),
    late_count    = sum(status == "late", na.rm = TRUE),
    early_count   = sum(status == "early", na.rm = TRUE),
    total_schedule_duration = sum(schedule_time_diff_best, na.rm = TRUE),
    total_d_i = sum(d_i, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    d_over_s = total_d_i/total_schedule_duration
  ) %>%
  mutate(
    dominant_status = case_when(
      on_time_count > late_count & on_time_count > early_count ~ "on time",
      late_count > early_count & late_count > on_time_count    ~ "late",
      early_count > late_count & early_count > on_time_count   ~ "early",
      TRUE ~ "tie"
    ),
    overall_status = if_else(dominant_status == "on time", "on_time", "not_on_time")
  )

index_dt <- index_data_summary %>%
  group_by(date, route_id) %>%
  summarise(
    n_on_time = sum(on_time_count, na.rm = TRUE),
    n_late = sum(late_count, na.rm = TRUE),
    n_early = sum(early_count, na.rm = TRUE),
    mae_ratio = mean(d_over_s, na.rm = TRUE),
    total_schedule_duration = max(total_schedule_duration, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    n = n_on_time + n_late + n_early, # total arrivals
    otp = n_on_time / n, # proportion on-time
    normalised_mae = if_else(mae_ratio >= 1, 1, mae_ratio)
  ) %>%
  filter(
    !date %in% rapid_date
  ) # Rapid KL
# filter(
#   !date %in% mrt_date) # MRT

# Preparing dataset for regression
reg_dt <- index_dt %>%
  mutate(
    x1 = otp,
    x2 = 1- normalised_mae,
    I = x1 * x2
  ) %>%
  filter(I > 0) %>% # to avoid log(0)
  mutate(
    log_x1 = log(x1),
    x2_sq = x2^(2),
    log_I = log(I)
  ) %>%
  dplyr::select(date, route_id,n, total_schedule_duration, x1, x2, I, log_x1, x2_sq, log_I)

# split data for regression and the latest data for dashboard

reg_dt_train_test <- index_dt %>%
  filter(date < as.Date("2025-07-01"))

reg_dt_new <- index_dt %>%
  filter(date >= as.Date("2025-07-01"))

# Preparing dataset for regression
reg_dt <- reg_dt_train_test %>%
  mutate(
    x1 = otp,
    x2 = 1- normalised_mae,
    I = x1 * x2
  ) %>%
  filter(I > 0) %>% # to avoid log(0)
  mutate(
    log_x1 = log(x1),
    x2_sq = x2^(2),
    log_I = log(I)
  ) %>%
  dplyr::select(date, route_id,n,total_schedule_duration, x1, x2, I, log_x1, x2_sq, log_I)

# Random Holdout Validation

set.seed(123)  # For reproducibility

# Shuffle and assign row indices
reg_dt <- reg_dt %>%
  mutate(row_id = row_number())

n <- nrow(reg_dt)
n_train <- floor(0.6 * n)

# Sample row indices
train_indices <- sample(reg_dt$row_id, n_train)
test_indices <- setdiff(reg_dt$row_id, train_indices)

# Split the data
train_reg <- reg_dt %>% filter(row_id %in% train_indices)
test_reg  <- reg_dt %>% filter(row_id %in% test_indices)

reg_model <- lm(log_I ~ log_x1 + x2_sq + x2, data = train_reg)
rapid_model <- reg_model
summary(reg_model)
par(mfrow = c(2, 2))  # 2 rows, 2 columns
plot(reg_model)

library(stargazer)

stargazer(reg_model,
          type = "html",
          out = "Output/Result/Regression_Relative_Rapid_KL.html",
          dep.var.labels = "log(f(x1, x2))")

# Predicted I vs Actual I
ggplot(test_reg, aes(x = I, y = I_hat)) +
  geom_point(alpha = 0.5) +
  geom_abline(slope = 1, intercept = 0, color = "blue", linetype = "dashed") +
  labs(
    title = "Predicted vs Actual Bus Efficiency Index (I)",
    x = "Actual I",
    y = "Predicted Î"
  ) +
  theme_minimal()

# Predicted log_I vs Actual log_I
ggplot(test_reg, aes(x = log_I, y = log_I_hat)) +
  geom_point(alpha = 0.5) +
  geom_abline(slope = 1, intercept = 0, color = "red", linetype = "dashed") +
  labs(title = "Predicted vs Actual (Test Set)", x = "Actual log_I", y = "Predicted log_I") +
  theme_minimal()

#------ Temporal Holdout Validation ----------------#
train_reg <- reg_dt %>%
  filter(month(date) %in% c(4, 5))

test_reg <- reg_dt %>%
  filter(month(date) == 6)

reg_model <- lm(log_I ~ log_x1 + x2_sq + x2, data = train_reg)
rapid_model <- reg_model
summary(reg_model)
par(mfrow = c(2, 2))  # 2 rows, 2 columns
plot(reg_model)

stargazer(reg_model,
  type = "latex",
  out = "Output/Result/Temporal_Regression_Cummulative_MRT_Feeder.tex",
  dep.var.labels = "$\\log(f(OTP, \\tilde{r}_{\\mathrm{MAE}}))$",
  covariate.labels = c("$\\log(OTP)$", 
                       "$\\tilde{r}_{\\mathrm{MAE}}^{2}$", 
                       "$\\tilde{r}_{\\mathrm{MAE}}$"),
  escape = FALSE)

# Predict log_I and I on test data
test_reg <- test_reg %>%
  mutate(log_I_hat = predict(reg_model, newdata = test_reg),
         I_hat = exp(log_I_hat)
  )

# Predicted log_I vs Actual log_I
ggplot(test_reg, aes(x = log_I, y = log_I_hat)) +
  geom_point(alpha = 0.5) +
  geom_abline(slope = 1, intercept = 0, color = "red", linetype = "dashed") +
  labs(title = "Predicted vs Actual (Test Set)", x = "Actual log_I", y = "Predicted log_I") +
  theme_minimal()

#---------------------------------#

library(Metrics)

results <- data.frame(
  Metric = c("MAE", "RMSE", "MAOE (%)", "R-squared"),
  Value = c(
    mae(test_reg$I, test_reg$I_hat),
    rmse(test_reg$I, test_reg$I_hat),
    mape(test_reg$I, test_reg$I_hat) * 100,
    summary(lm(I ~ I_hat, data = test_reg))$r.squared
  )
)

rapid_results <- results

stargazer(results, summary = FALSE, type = "html",
          out = "Output/Result/test_metrics_Rapid_KL_relative.html")

#--------#
# combine reg result and test results

stargazer(
  rapid_model,
  mrt_model,
  type = "latex",
  out = "Output/Result/temporal_Regression_Relative.tex",
  dep.var.labels = "log(f(OTP, \\tilde{r}_{\\mathrm{MAE}}))",
  covariate.labels = c("log(OTP)", "\\tilde{r}_{\\mathrm{MAE}}^{2}", "\\tilde{r}_{\\mathrm{MAE}}"),
  column.labels = c("Rapid KL Bus service", "Rapid KL MRT Feeder service"),
  model.numbers = FALSE
)

# assuming rapid_results and mrt_results each have columns: Metric, Value
combined <- data.frame(
  Metric = rapid_results$Metric,
  "Rapid KL Bus service" = rapid_results$Value,
  "Rapid KL MRT Feeder service" = mrt_results$Value,
  stringsAsFactors = FALSE
)

# print with stargazer (Metric will appear as a normal column)
library(stargazer)
stargazer(
  combined,
  summary = FALSE,
  type = "latex",
  out = "Output/Result/temporal_Model_test_relative.tex",
  digits = 3
)

#-------#

# Prepare route representation 
route_representation <- index_dt %>%
  mutate(
    x1 = otp,
    x2 = 1- normalised_mae
  ) %>%
  select(date, route_id,n, n_on_time, total_schedule_duration, x1, x2, mae_ratio)

route_representation <- route_representation %>%
  mutate(
    log_x1 = log(x1),
    x2_sq  = x2^2
  ) %>%
  mutate(
    across(c(x1, x2, log_x1, x2_sq, mae_ratio),
           ~ ifelse(is.na(.), NA, round(., 4)))
  )

route_representation <- route_representation %>%
  mutate(
    log_I_hat = ifelse(x1 == 0 | x2 == 0, NA,
                       predict(reg_model, newdata = .))
  ) %>%
  mutate(
    across(c(log_I_hat),
           ~ ifelse(is.na(.), NA, round(., 4)))
  )

route_representation <- route_representation %>%
  mutate(
    I_hat = ifelse(x1 == 0 | x2 == 0, 0, exp(log_I_hat))
  ) %>%
  mutate(
    across(c(I_hat),
           ~ ifelse(is.na(.), NA, round(., 4)))
  )

# Add month column first
route_representation <- route_representation %>%
  mutate(month = format(as.Date(date), "%Y-%m"))

library(cluster)

# Compute medoid per group and keep full row
medoid_by_route_month <- route_representation %>%
  group_by(route_id, month) %>%
  group_modify(~ {
    values <- .x$I_hat
    if (length(values) == 1) {
      return(.x)  # Only one row, return it
    } else {
      medoid_idx <- pam(as.matrix(values), k = 1)$id.med
      return(.x[medoid_idx, ])
    }
  }) %>%
  ungroup() %>%
  select(route_id, month, date, n, n_on_time, total_schedule_duration, x1, mae_ratio, x2, I_hat)

# Compute the standard deviation of mae_ratio
monthly_route_sd_mae_ratio <- route_representation %>%
  group_by(route_id, month) %>%
  summarise(
    sd_mae_ratio = sd(mae_ratio, na.rm = TRUE)
  ) %>%
  ungroup()  # <- add () here

# left join the standard deviation to each route
medoid_by_route_month <- medoid_by_route_month %>%
  left_join(
    monthly_route_sd_mae_ratio %>%
      select(route_id, month, sd_mae_ratio),
    by = c("route_id", "month")
  )

# rename x1 and x2 as otp and normalised mae ratio
medoid_by_route_month <- medoid_by_route_month %>%
  select(route_id, total_schedule_duration, month, n, n_on_time, x1, mae_ratio, sd_mae_ratio, x2, I_hat) %>%
  rename(
    otp = x1,
    `normalised mae ratio` = x2
  )

#----------- Apply lm on the reg_dt_new ---------------- #

new_dt <- reg_dt_new %>%
  mutate(
    x1 = otp,
    x2 = 1- normalised_mae
  ) %>%
  select(date, route_id,n, n_on_time, n_early, n_late, total_schedule_duration, x1, x2, mae_ratio)

new_dt <- new_dt %>%
  mutate(
    log_x1 = log(x1),
    x2_sq  = x2^2
  ) %>%
  mutate(
    across(c(x1, x2, log_x1, x2_sq, mae_ratio),
           ~ ifelse(is.na(.), NA, round(., 4)))
  )

new_dt <- new_dt %>%
  mutate(
    log_I_hat = ifelse(x1 == 0 | x2 == 0, NA,
                       predict(reg_model, newdata = .))
  ) %>%
  mutate(
    across(c(log_I_hat),
           ~ ifelse(is.na(.), NA, round(., 4)))
  )

new_dt <- new_dt %>%
  mutate(
    I_hat = ifelse(x1 == 0 | x2 == 0, 0, exp(log_I_hat))
  ) %>%
  mutate(
    across(c(I_hat),
           ~ ifelse(is.na(.), NA, round(., 4)))
  )

# Add month column first
new_dt <- new_dt %>%
  mutate(month = format(as.Date(date), "%Y-%m"))

library(cluster)

# Compute medoid per group and keep full row
medoid_by_route_month_new <- new_dt %>%
  group_by(route_id, month) %>%
  group_modify(~ {
    values <- .x$I_hat
    if (length(values) == 1) {
      return(.x)  # Only one row, return it
    } else {
      medoid_idx <- pam(as.matrix(values), k = 1)$id.med
      return(.x[medoid_idx, ])
    }
  }) %>%
  ungroup() %>%
  select(route_id, month, date, n, n_on_time, n_early, n_late, total_schedule_duration, x1, log_x1, mae_ratio, x2, log_I_hat, I_hat)

monthly_route_sd_mae_ratio_new <- new_dt %>%
  group_by(route_id, month) %>%
  summarise(
    sd_mae_ratio = sd(mae_ratio, na.rm = TRUE)
  ) %>%
  ungroup()  # <- add () here

medoid_by_route_month_new <- medoid_by_route_month_new %>%
  left_join(
    monthly_route_sd_mae_ratio_new %>%
      select(route_id, month, sd_mae_ratio),
    by = c("route_id", "month")
  )

medoid_by_route_month_new <- medoid_by_route_month_new %>%
  select(route_id, total_schedule_duration, date, month, n, n_on_time, n_early, n_late, x1, log_x1, mae_ratio, sd_mae_ratio, x2, log_I_hat, I_hat) %>%
  rename(
    otp = x1,
    `1 - normalised mae ratio` = x2
  )

#------------------------------------------ #

#---------------- Dashboard/storytelling purposes (add route name) ------------------#

route <- fread("GTFS/GTFS_S/Rapid KL/routes.txt") # Applicable for Rapid KL only

medoid_by_route_month <- medoid_by_route_month %>%
  left_join(
    route %>% select(route_id, route_short_name, route_long_name),
    by = "route_id"
  )

medoid_by_route_month <- medoid_by_route_month %>%
  relocate(route_short_name, route_long_name, .before = route_id)

medoid_by_route_month_new <- medoid_by_route_month_new %>%
  left_join(
    route %>%
      mutate(route_id = as.character(route_id)) %>%
      select(route_id, route_short_name, route_long_name),
    by = "route_id"
  )

medoid_by_route_month_new <- medoid_by_route_month_new %>%
  relocate(route_short_name, route_long_name, .before = route_id)

# Save BPI data
write.csv(medoid_by_route_month_new, "Output/Result/BPI_Rapid_KL_2025_07_to_2025_11.csv", row.names = FALSE)

# Extract the date and route from medoid_by_route_month
route_date <- medoid_by_route_month %>%
  select(date, route_id)

filtered_index_data <- index_data %>%
  semi_join(route_date, by = c("date", "route_id"))

status_summary <- filtered_index_data %>%
  mutate(month = format(as.Date(date), "%Y-%m")) %>%
  count(month, route_id, stop_name, status) %>%
  pivot_wider(
    names_from = status,
    values_from = n,
    values_fill = 0
  )

route_date_new <- medoid_by_route_month_new %>%
  select(date, route_id)

filtered_index_data_new <- index_data %>%
  filter(date >= as.Date("2025-07-01")) %>%
  semi_join(route_date_new, by = c("date", "route_id"))

status_summary_new <- filtered_index_data_new %>%
  mutate(month = format(as.Date(date), "%Y-%m")) %>%
  count(month, route_id, stop_name, status) %>%
  pivot_wider(
    names_from = status,
    values_from = n,
    values_fill = 0
  )

# For Rapid KL only
status_summary <- status_summary %>%
  left_join(
    route %>% select(route_id, route_short_name, route_long_name),
    by = "route_id"
  )

status_summary <- status_summary %>%
  relocate(route_short_name, route_long_name, .before = route_id)

# Save Stop OTP
write.csv(status_summary_new, "Output/Result/Stop_OTP_MRT_Feeder_2025_07_to_2025_11.csv", row.names = FALSE)

# For Rapid KL only (MRT just need to save new)
route_representation <- route_representation %>%
  left_join(
    route %>% select(route_id, route_short_name, route_long_name),
    by = "route_id"
  )

route_representation <- route_representation %>%
  relocate(route_short_name, route_long_name, .before = route_id)

# Save daily BPI
write.csv(route_representation, "Output/Result/Daily_BPI_Rapid_KL_relative_new.csv", row.names = FALSE)

# Save 2 April result
data_02_04 <- route_representation %>%
  filter(date == "2025-04-02")

data_02_04 <- data_02_04 %>%
  left_join(
    route %>% select(route_id, route_short_name, route_long_name),
    by = "route_id"
  )

data_02_04 <- data_02_04 %>%
  relocate(route_short_name, route_long_name, .before = route_id)

data_02_04 <- data_02_04 %>%
  select(route_id,route_short_name, route_long_name, total_schedule_duration, date, n, n_on_time, n_early, n_late, x1, log_x1, mae_ratio, x2, log_I_hat, I_hat) %>%
  rename(
    `route ID` = route_id,
    `route short name` = route_short_name,
    `route long name` = route_long_name,
    otp = x1,
    `1 - normalised mae ratio` = x2,
    `log(BPI)` = log_I_hat,
    `BPI` = I_hat
  )

# Save 04/02 result
#write.csv(data_02_04, "Output/Result/Rapid_KL_relative_04_02.csv", row.names = FALSE)

#-----------------------------------------------------#

# prepare I for route by month
medoid_by_route_month_wide <- medoid_by_route_month %>%
  select(route_id, month, I_hat) %>%
  pivot_wider(
    names_from = month,
    values_from = I_hat
  )

#write.csv(medoid_by_route_month_wide, "Output/Result/I_table_Rapid_KL_relative.csv", row.names = FALSE)

library(scales)

# prepare dataset for stack bar chart for zero I vs non zero I.
p1 <- medoid_by_route_month %>%
  group_by(month) %>%
  summarise(
    `Zero I` = sum(I_hat == 0, na.rm = TRUE),
    `Non-Zero I` = sum(I_hat > 0, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  tidyr::pivot_longer(
    cols = c("Zero I", "Non-Zero I"),
    names_to = "I_type",
    values_to = "count"
  ) %>%
  group_by(month) %>%
  mutate(
    total = sum(count),
    percent = round(100 * count / total, 1),
    #label = paste0(comma(count), "\n(", percent, "%)") # For Rapid KL
    label = paste0(comma(count), " (", percent, "%)") # For MRT
  ) %>%
  ungroup() %>%
  mutate(month = factor(month, levels = sort(unique(month))),
         I_type = factor(I_type, levels = c("Non-Zero I", "Zero I")) 
  )

# save data to create combined plot
#write.csv(p1, "Output/Result/Zero_vs_NonZero_I_RapidKL_relative.csv", row.names = FALSE)

# Stack bar chart for zero I vs non zero I.
ggplot(p1, aes(x = month, y = count, fill = I_type)) +
  geom_bar(stat = "identity", color = "white", width = 0.85,
           position = position_stack(reverse = TRUE)) +
  geom_text(
    data = subset(p1), #I_type != "Zero I"),   # exclude Zero I
    aes(label = label, x = month, y = count, fill = I_type),
    position = position_stack(vjust = 0.5, reverse = TRUE),
    color = "white", size = 3.5, fontface = "bold"
  ) + 
  scale_fill_manual(values = c(
    "Zero I" = "#004876",
    "Non-Zero I" = "#FF671F"
  )) +
  scale_y_continuous(expand = c(0, 0)) +
  scale_x_discrete(expand = expansion(add = c(0.02, 0))) +
  labs(
    x = "Month",
    y = NULL,
    title = NULL
  ) +
  guides(fill = guide_legend(title = NULL)) +
  theme_minimal() +
  theme(
    axis.line.x = element_line(color = "black", linewidth = 0.6),
    axis.line.y = element_blank(),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.text.x = element_text(color = "black"),
    axis.ticks.x = element_line(color = "black"),
    axis.ticks.length = unit(3, "pt"),
    panel.grid = element_blank()
  )

# Calculate median per month
medians <- medoid_by_route_month %>%
  filter(I_hat > 0) %>%
  group_by(month) %>%
  summarise(med = round(median(I_hat), 4), .groups = "drop")

# Detect outliers per month
outliers <- medoid_by_route_month %>%
  filter(I_hat > 0) %>%
  group_by(month) %>%
  mutate(
    Q1 = quantile(I_hat, 0.25),
    Q3 = quantile(I_hat, 0.75),
    IQR = Q3 - Q1,
    is_outlier = I_hat < (Q1 - 1.5 * IQR) | I_hat > (Q3 + 1.5 * IQR)
  ) %>%
  filter(is_outlier) %>%
  ungroup()

# Boxplot with median and outlier labels
p2 <- medoid_by_route_month %>%
  filter(I_hat > 0) %>%
  ggplot(aes(x = factor(month), y = I_hat)) +
  geom_boxplot(fill = "#8FAAE5", colour = "#004876") +
  geom_text(
    data = medians,
    aes(x = factor(month), y = med, label = round(med, 4)),
    vjust = -0.5,
    colour = "black",
    fontface = "bold"
  ) +
  geom_text(
  data = outliers,
  aes(label = route_id),
  hjust = -0.3,
  size = 3,
  colour = "black",
  fontface = "bold",
  ) +
  labs(
    title = NULL,
    x = "Month",
    y = "I"
  ) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  theme_minimal() +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    axis.line.x = element_line(colour = "black"),
    axis.ticks.x = element_line(colour = "black")
  )

# Ternary Plot for "on-time" Ratio
index_dt <- setDT(index_dt)
index_dt <- index_dt[, month := format(date, "%Y-%m")]

# Ternary plot for each day
# Get all unique dates in order
all_dates <- sort(unique(index_dt$date))
date_lookup <- data.table(index = seq_along(all_dates), date = all_dates)

# Store daily total summaries
all_summary_points <- list()

# These indicate unreliable OTP region based on TCQSM
# Region where On-Time < 0.7 (red shade)
low_on_time_region <- data.frame(
  early_freq_ratio = c(100, 0, 0, 30),
  late_freq_ratio  = c(0, 100, 30, 0),
  on_time_freq_ratio = c(0, 0, 70, 70)
)

# These indicate reliable OTP region based on TCQSM
# Region where On-Time >= 0.7 (green shade)
high_on_time_region <- data.frame(
  early_freq_ratio = c(0, 30, 0),
  late_freq_ratio  = c(30, 0, 0),
  on_time_freq_ratio = c(70, 70, 100)
)

for (i in seq_along(all_dates)) {
  d <- all_dates[i]
  day_dt <- index_dt[date == d]
  
  # Summarize counts per route by summing frequencies
  per_route_counts <- day_dt[, .(
    early = sum(n_early, na.rm = TRUE),
    late = sum(n_late, na.rm = TRUE),
    on_time = sum(n_on_time, na.rm = TRUE)
  ), by = route_id]
  
  # Calculate per-route ratios
  per_route_counts[, total := early + late + on_time]
  per_route_counts[, `:=`(
    early_freq_ratio = early / total,
    late_freq_ratio = late / total,
    on_time_freq_ratio = on_time / total
  )]
  
  # Calculate daily total summary (network-wide)
  daily_totals <- day_dt[, .(
    early = sum(n_early, na.rm = TRUE),
    late = sum(n_late, na.rm = TRUE),
    on_time = sum(n_on_time, na.rm = TRUE)
  )]
  
  daily_totals[, total := early + late + on_time]
  daily_totals[, `:=`(
    early_freq_ratio = early / total,
    late_freq_ratio = late / total,
    on_time_freq_ratio = on_time / total,
    day_index = i,
    date = d
  )]
  
  # Save daily total summary
  all_summary_points[[i]] <- daily_totals
  
  # Prepare for plotting
  per_route_df <- as.data.frame(per_route_counts)
  daily_totals_df <- as.data.frame(daily_totals)
  
  # Plot ternary plot for routes + daily total
  p <- ggtern(per_route_df, aes(x = early_freq_ratio, y = late_freq_ratio, z = on_time_freq_ratio)) +
    # Red shaded area
    geom_polygon(data = low_on_time_region,
                 aes(x = early_freq_ratio, y = late_freq_ratio, z = on_time_freq_ratio),
                 inherit.aes= FALSE, fill = "red", alpha = 0.2, color = NA) +
    # Green shaded area
    geom_polygon(data = high_on_time_region,
                 aes(x = early_freq_ratio, y = late_freq_ratio, z = on_time_freq_ratio),
                 inherit.aes= FALSE, fill = "green", alpha = 0.2, color = NA) +
    geom_point(aes(color = "Route", shape = "Route"), alpha = 0.7, size = 3, show.legend = TRUE) +
    geom_point(data = daily_totals_df,
               aes(x = early_freq_ratio, y = late_freq_ratio, z = on_time_freq_ratio,
                   color = "Daily Summary", shape = "Daily Summary"),
               size = 4, show.legend = TRUE) +
    scale_color_manual(name = "Type", values = c("Route" = "#004876", "Daily Summary" = "#FF671B")) +
    scale_shape_manual(name = "Type", values = c("Route" = 16, "Daily Summary" = 8)) +  # circle and star
    theme_minimal() +
    labs(
      title = paste("Ternary Plot of Delay Ratios", d),
      T = "Late",
      L = "Early",
      R = "On-Time"
    ) +
    theme(
      legend.position = "bottom",
      plot.title = element_text(hjust = 0.5)  # centers the title
    )
  
  print(p)
  
}


# Combine all_summary_points into one data frame and add 'type'
daily_summary_df <- rbindlist(all_summary_points)
daily_summary_df$type <- "Daily"

overall_ratios <- daily_summary_df %>%
  summarise(
    early    = sum(early, na.rm = TRUE),
    late     = sum(late, na.rm = TRUE),
    on_time  = sum(on_time, na.rm = TRUE),
    total    = sum(total, na.rm = TRUE)
  ) %>%
  mutate(
    early_freq_ratio   = early / total,
    late_freq_ratio    = late / total,
    on_time_freq_ratio = on_time / total,
    date = NA,
    type = "Overall"
  )


# Select only the relevant columns
daily_summary_df <- daily_summary_df %>%
  select(early_freq_ratio, late_freq_ratio, on_time_freq_ratio, type, date)

# Combine both
combined_df <- bind_rows(daily_summary_df, overall_ratios)

p_month <- ggtern(combined_df, aes(x = early_freq_ratio,
                                   y = late_freq_ratio,
                                   z = on_time_freq_ratio,
                                   color = type,
                                   shape = type)) +
  # Red shaded area
  geom_polygon(data = low_on_time_region,
               aes(x = early_freq_ratio, y = late_freq_ratio, z = on_time_freq_ratio),
               inherit.aes= FALSE, fill = "red", alpha = 0.2, color = NA) +
  
  # Green shaded area
  geom_polygon(data = high_on_time_region,
               aes(x = early_freq_ratio, y = late_freq_ratio, z = on_time_freq_ratio),
               inherit.aes= FALSE, fill = "green", alpha = 0.2, color = NA) +
  geom_point(size = 3, alpha = 0.8) +
  scale_shape_manual(
    name = "Type",
    values = c("Daily" = 16, "Overall" = 8),
    labels = c("Daily", "Overall")
  ) +
  scale_color_manual(
    name = "Type",
    values = c("Daily" = "#FF671B", "Overall" = "#004876"),
    labels = c("Daily", "Overall")
  ) +
  theme_minimal() +
  labs(
    title = "Ternary Plot of Delay Ratios (Daily vs Overall)",
    T = "Late",
    L = "Early",
    R = "On-Time"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )

print(p_month)

# Prepare data for otp result, otp + mae
# Compute SD of mae_ratio per route & month
mae_sd_by_route_month_OTP <- index_dt[
  , .(sd_mae_ratio = sd(mae_ratio, na.rm = TRUE)),
  by = .(route_id, month)
]

# Find medoid day based on on_time_freq_ratio per route & month
medoid_by_route_month_OTP <- index_dt[
  , .SD[which.min(abs(otp - median(otp, na.rm = TRUE)))],
  by = .(route_id, month)
]

# Create the On-Time Performance table
otp_table <- medoid_by_route_month_OTP %>%
  select(route_id, month, otp) %>%
  pivot_wider(
    names_from = month,
    values_from = otp
  )

# Save the OTP table
write.csv(otp_table, "Output/Result/on_time_performance_table_Rapid_KL_relative.csv", row.names = FALSE)

# Merge SD values into medoid table
medoid_by_route_month_OTP <- mae_sd_by_route_month_OTP[medoid_by_route_month_OTP, on = .(route_id, month)]

medoid_by_route_month_OTP <- medoid_by_route_month_OTP %>%
  select(month, route_id, total_schedule_duration, n_on_time, n_early, n_late, otp, mae_ratio, normalised_mae) %>%
  mutate(
    total = n_on_time + n_early + n_late,
    early_freq_ratio   = n_early / total,
    late_freq_ratio    = n_late / total,
    on_time_freq_ratio = n_on_time / total
  ) %>%
  select(month, route_id, total_schedule_duration, n_on_time, n_early, n_late, total, early_freq_ratio, late_freq_ratio, on_time_freq_ratio, otp, mae_ratio, normalised_mae, sd_mae_ratio.)

# Compute overall total frequencies across all routes
# Compute total early, late, and on-time counts by route
route_summary <- index_dt[, .(
  early = sum(n_early),
  late = sum(n_late),
  on_time = sum(n_on_time)
), by = route_id]
overall_route_total <- route_summary[, .(
  early = sum(early),
  late = sum(late),
  on_time = sum(on_time)
)]
overall_route_total[, total := early + late + on_time]
overall_route_total[, `:=`(
  early_freq_ratio = early / total,
  late_freq_ratio = late / total,
  on_time_freq_ratio = on_time / total
)]

# Convert for plotting
overall_point <- as.data.frame(overall_route_total)

# Make sure month is character so comparisons work
medoid_by_route_month_OTP[, month := as.character(month)]

write.csv(medoid_by_route_month_OTP, "Output/Result/otp_mae_table_Rapid_KL_relative.csv", row.names = FALSE)

# Get unique months
months_list <- unique(medoid_by_route_month_OTP$month)

# Ternary plot (monthly)
# Loop over months
for (m in months_list) {
  
  # Filter medoid points for the month
  medoid_month <- medoid_by_route_month_OTP[month == m]
  
  # Plot
  p_route_ratio <- ggtern() +
    # Red shaded area
    geom_polygon(data = low_on_time_region,
                 aes(x = early_freq_ratio, y = late_freq_ratio, z = on_time_freq_ratio),
                 fill = "red", alpha = 0.2, color = NA) +
    
    # Green shaded area
    geom_polygon(data = high_on_time_region,
                 aes(x = early_freq_ratio, y = late_freq_ratio, z = on_time_freq_ratio),
                 fill = "green", alpha = 0.2, color = NA) +

    geom_point(data = medoid_month,
               aes(x = early_freq_ratio,
                   y = late_freq_ratio,
                   z = on_time_freq_ratio,
                   color = "Route",
                   shape = "Route"),
               alpha = 0.7,
               size = 3) +
    geom_point(data = overall_point,
               aes(x = early_freq_ratio,
                   y = late_freq_ratio,
                   z = on_time_freq_ratio,
                   color = "Overall",
                   shape = "Overall"),
               size = 4) +
    scale_color_manual(name = "Type",
                       values = c("Route" = "#004876", "Overall" = "#FF671B")) +
    scale_shape_manual(name = "Type",
                       values = c("Route" = 16, "Overall" = 8)) +
    theme_minimal() +
    labs(
      title = paste("Ternary Plot of Daily Ratios by Route -", m),
      T = "Late",
      L = "Early",
      R = "On-Time"
    ) +
    theme(
      legend.position = "right",
      plot.title = element_text(hjust = 0.5)
    )
  
  print(p_route_ratio)
}

# Prepare index_dt for peak group
index_data_summary_peak <- index_data %>%
  group_by(route_id, date, merge_group, peak_group) %>%  # include peak_group
  summarise(
    on_time_count = sum(status == "on time", na.rm = TRUE),
    late_count    = sum(status == "late", na.rm = TRUE),
    early_count   = sum(status == "early", na.rm = TRUE),
    total_schedule_duration = sum(schedule_time_diff_best, na.rm = TRUE),
    total_d_i = sum(d_i, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    d_over_s = total_d_i / total_schedule_duration,
    dominant_status = case_when(
      on_time_count > late_count & on_time_count > early_count ~ "on time",
      late_count    > early_count & late_count    > on_time_count ~ "late",
      early_count   > late_count & early_count   > on_time_count ~ "early",
      TRUE ~ "tie"
    ),
    overall_status = if_else(dominant_status == "on time", "on_time", "not_on_time")
  )

#peak-grouped table
index_dt_peak <- index_data_summary_peak %>%
  group_by(date, route_id, peak_group) %>%
  summarise(
    n_on_time = sum(on_time_count, na.rm = TRUE),
    n_late    = sum(late_count, na.rm = TRUE),
    n_early   = sum(early_count, na.rm = TRUE),
    mae_ratio = mean(d_over_s, na.rm = TRUE),
    total_schedule_duration = max(total_schedule_duration, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(
    n = n_on_time + n_late + n_early,
    otp = n_on_time / n,
    normalised_mae = if_else(mae_ratio >= 1, 1, mae_ratio)
  ) %>%
  filter(!date %in% rapid_date) # Rapid KL
#  filter(!date %in% mrt_date)

# Split into three separate tables
index_dt_peak_morning <- index_dt_peak %>% filter(peak_group == 1)
index_dt_peak_evening <- index_dt_peak %>% filter(peak_group == 2)
index_dt_peak_off <- index_dt_peak %>% filter(peak_group == 3)

# Function to compute index only
compute_index <- function(df, model) {
  df %>%
    mutate(
      x1 = otp,
      x2 = 1 - normalised_mae,
      log_x1 = log(x1),
      x2_sq  = x2^2
    ) %>%
    mutate(
      log_I_hat = ifelse(x1 == 0 | x2 == 0, NA,
                         predict(model, newdata = .)),
      I_hat = ifelse(x1 == 0 | x2 == 0, 0, exp(log_I_hat))
    ) %>%
    select(date, route_id, n, n_on_time, total_schedule_duration, I_hat) %>%
    mutate(I_hat = round(I_hat, 4))
}

# Apply to each peak group
route_representation_morning <- compute_index(index_dt_peak_morning, reg_model)
route_representation_off     <- compute_index(index_dt_peak_off, reg_model)
route_representation_evening <- compute_index(index_dt_peak_evening, reg_model)

# Helper function to compute medoid
compute_medoid <- function(df) {
  df %>%
    group_by(route_id, month = format(date, "%Y-%m")) %>%
    group_modify(~ {
      values <- .x$I_hat
      if (length(values) == 1) {
        return(.x)  # only one row
      } else {
        medoid_idx <- pam(as.matrix(values), k = 1)$id.med
        return(.x[medoid_idx, ])
      }
    }) %>%
    ungroup() %>%
    select(route_id, month, date, n, n_on_time, total_schedule_duration, I_hat)
}

# Apply for each peak group
medoid_morning <- compute_medoid(route_representation_morning)
medoid_off     <- compute_medoid(route_representation_off)
medoid_evening <- compute_medoid(route_representation_evening)

# The box plot for each peak group
# Morning
p_morning <- medoid_morning %>%
  filter(I_hat > 0) %>%
  ggplot(aes(x = factor(month), y = I_hat)) +
  geom_boxplot(fill = "#8FAAE5", colour = "#004876") +
  stat_summary(fun = median, geom = "text", aes(label = round(..y.., 4)),
               vjust = -0.5, colour = "black", fontface = "bold") +
  labs(
    title = "Morning Peak",
    x = "Month",
    y = "I"
  ) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  theme_minimal() +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    axis.line.x = element_line(colour = "black"),
    axis.ticks.x = element_line(colour = "black")
  )

# Off-peak
p_off <- medoid_off %>%
  filter(I_hat > 0) %>%
  ggplot(aes(x = factor(month), y = I_hat)) +
  geom_boxplot(fill = "#8FAAE5", colour = "#004876") +
  stat_summary(fun = median, geom = "text", aes(label = round(..y.., 4)),
               vjust = -0.5, colour = "black", fontface = "bold") +
  labs(
    title = "Off Peak",
    x = "Month",
    y = "I"
  ) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  theme_minimal() +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    axis.line.x = element_line(colour = "black"),
    axis.ticks.x = element_line(colour = "black")
  )

# Evening
p_evening <- medoid_evening %>%
  filter(I_hat > 0) %>%
  ggplot(aes(x = factor(month), y = I_hat)) +
  geom_boxplot(fill = "#8FAAE5", colour = "#004876") +
  stat_summary(fun = median, geom = "text", aes(label = round(..y.., 4)),
               vjust = -0.5, colour = "black", fontface = "bold") +
  labs(
    title = "Evening Peak",
    x = "Month",
    y = "I"
  ) +
  scale_y_continuous(limits = c(0, 1), breaks = seq(0, 1, 0.2)) +
  theme_minimal() +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    axis.line.x = element_line(colour = "black"),
    axis.ticks.x = element_line(colour = "black")
  )

print(p2)
print(p_morning)
print(p_evening)
print(p_off)

# download all the result
write.csv(medoid_morning, "Output/Result/medoid_morning_Rapidkl_cummulative.csv")
write.csv(medoid_off, "Output/Result/medoid_off_Rapidkl_cummulative.csv")
write.csv(medoid_evening, "Output/Result/medoid_evening_Rapidkl_cummulative.csv")