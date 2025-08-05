library(data.table)
library(dplyr)
library(tidyr)

# Read data
stop_times <- fread("GTFS/GTFS_S/stop_times.txt")

# Split trip_id into parts
stop_times <- stop_times %>%
  separate(trip_id, into = c("day_type", "route_id", "trip_suffix", "index"), sep = "_", remove = FALSE)

# Separate weekday and weekend versions
weekday_trips <- stop_times %>% filter(day_type == "weekday")
weekend_trips <- stop_times %>% filter(day_type == "weekend")