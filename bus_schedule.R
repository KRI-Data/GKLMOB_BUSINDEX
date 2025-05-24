library(data.table)
library(lubridate)
library(dplyr)
library(tidyr)

# Load static GTFS data
routes <- fread('GTFS/GTFS_S/routes.txt', sep = ",")
stops <- fread('GTFS/GTFS_S/stops.txt', sep = ",")
stop_times <- fread('GTFS/GTFS_S/stop_times.txt', sep = ",")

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