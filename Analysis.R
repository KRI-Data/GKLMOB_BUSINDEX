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
is_bad_shift_fn <- function(stop_ids) {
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