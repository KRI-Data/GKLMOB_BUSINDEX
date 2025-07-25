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

