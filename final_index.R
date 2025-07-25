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