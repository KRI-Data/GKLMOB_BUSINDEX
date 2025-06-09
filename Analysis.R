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
  normal_cycle_count <- 0
  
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
    normal_cycle_count <- normal_cycle_count + 1
    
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
    bad_cycle = bad_cycle_count,
    bad_time = bad_time_count,
    normal_cycle = normal_cycle_count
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
    bad_cycle = bad_cycle_count,
    bad_time = bad_time_count,
    normal_cycle = normal_cycle_count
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

# Main Execution
# Load schedule once
schedule <- fread('Augmented Schedule/Augmented Schedule.csv')
schedule <- setDT(schedule)

# Base directory for all route folders
base_dir <- "Output/Final Matched Data/Rapid KL/April"

# Get list of route folders inside base_dir (not recursive)
route_folders <- list.dirs(path = base_dir, full.names = FALSE, recursive = FALSE)

# Initialize lists to collect all differences and counts per file
all_differences_list <- list()
all_counts_list <- list()

for (route in route_folders) {
  message("Processing route: ", route) # Indicate which route are being processed.
  
  folder_path <- file.path(base_dir, route)
  matched_files <- list.files(folder_path, pattern = "^matched_.*\\.csv$", full.names = TRUE)
  
  for (file_path in matched_files) {
    file_name <- basename(file_path)
    match_info <- str_match(file_name, "^matched_(.*)_(\\d{4}_\\d{2}_\\d{2})\\.csv$")
    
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
    
    differences <- result_df[
      , calculate_time_differences(.SD, schedule),
      by = .(vehicle_id, merge_group)
    ]
    
    if (!is.null(differences) && nrow(differences) > 0) {
      differences <- merge(
        differences,
        unique(result_df[, .(vehicle_id, merge_group, date)]),
        by = c("vehicle_id", "merge_group"),
        all.x = TRUE
      )
      differences$route_id <- route_id
      all_differences_list[[length(all_differences_list) + 1]] <- differences
    }
    
    # Add route_id and date info to counts and store
    if (!is.null(counts_df)) {
      counts_df[, route_id := route_id]
      counts_df[, date := date_str]
      all_counts_list[[length(all_counts_list) + 1]] <- counts_df
    }
  }
}

# Combine all differences into one data.table
all_differences <- rbindlist(all_differences_list, use.names = TRUE, fill = TRUE)

# Combine all counts into one summary table
all_counts <- rbindlist(all_counts_list, use.names = TRUE, fill = TRUE)

# Data Visualisation

# Stacked bar plot for bad time, bad shift, and normal shift
# Sum the counts across all rows
total_counts <- all_counts[, .(
  bad_time = sum(bad_time, na.rm = TRUE),
  bad_cycle = sum(bad_cycle, na.rm = TRUE),
  normal_cycle = sum(normal_cycle, na.rm = TRUE)
)]

# Melt the data into long format for ggplot
plot_data <- melt(total_counts, 
                  measure.vars = c("bad_time", "bad_cycle", "normal_cycle"),
                  variable.name = "type", 
                  value.name = "count")


# Replace columns with readable labels
plot_data[, type := factor(type, levels = c("bad_time","bad_cycle", "normal_cycle"),
                           labels = c("Bad Time", "Bad Cycle", "Normal Cycle"))]

# Define matching custom colors
custom_colors <- c(
  "Bad Cycle" = "#004876",     
  "Bad Time" = "#555759",   
  "Normal Cycle" = "#FF671B"       
)

# Plot
ggplot(plot_data, aes(x = "", y = count, fill = type)) +
  geom_bar(stat = "identity", width = 0.4) +
  geom_text(aes(label = count), 
            position = position_stack(vjust = 0.5), 
            color = "white", 
            size = 3) +
  scale_fill_manual(values = custom_colors) +
  labs(fill = "Type") +
  theme_void() +
  theme(legend.position = "right")

# Filter delay stats based on peak group
on_time <- all_differences %>%
  filter(time_delay >= 0 & time_delay <= 5)

early <- all_differences %>%
  filter(time_delay < 0)

late <- all_differences %>%
  filter(time_delay >5)

# Histogram graph for early bus
ggplot(early, aes(x = time_delay)) +
  geom_histogram(binwidth = 5, boundary = 0, fill = "#004876", color = "black") +  # added boundary = 0
  stat_bin(binwidth = 5, boundary = 0, geom = "text", aes(label = ..count..), vjust = -0.3, size = 2.8) +  # boundary = 0 here too
  scale_y_continuous(breaks = seq(0, 3500, by = 500), expand = expansion(mult = c(0, 0.1))) +
  scale_x_continuous(breaks = seq(-80, 0, by = 5), limits = c(-80, 0)) +             # explicitly set limits
  labs(title = "Histogram of Early Bus Occurrence",
       x = "Time Delay (in minutes)", y = "Occurence") +
  theme( 
    axis.ticks.length = unit(5, "pt"),
    axis.ticks = element_line(color = "black"),
    axis.line.x = element_line(color = "black"),   # keep x-axis line
    axis.line.y = element_blank(),                 # remove y-axis line
    panel.grid.major.x = element_blank(),          
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_line(color = "grey80"),
    panel.grid.minor.y = element_blank(),
    panel.background = element_blank(),
    plot.title = element_text(hjust = 0.5)
  )

# Histogram graph for late bus
ggplot(late, aes(x = time_delay)) +
  geom_histogram(binwidth = 5, boundary = 5, fill = "#004876", color = "black") +
  stat_bin(binwidth = 5, boundary = 5, geom = "text", aes(label = ..count..), vjust = -0.3, size = 2.8) +
  scale_y_continuous(breaks = seq(0, 3500, by = 500), expand = expansion(mult = c(0, 0.1))) +
  scale_x_continuous(breaks = seq(5, 150, by = 5), limits = c(5, 150)) +
  labs(title = "Histogram of Late Bus Occurrence",
       x = "Time Delay (in minutes)", y = "Occurence") +
  theme(
    axis.ticks.length = unit(5, "pt"),
    axis.ticks = element_line(color = "black"),
    axis.line.x = element_line(color = "black"),   # keep x-axis line
    axis.line.y = element_blank(),                 # remove y-axis line
    panel.grid.major.x = element_blank(),          
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_line(color = "grey80"),
    panel.grid.minor.y = element_blank(),
    panel.background = element_blank(),
    plot.title = element_text(hjust = 0.5)
  )

# Histogram graph for all delay
ggplot(all_differences, aes(x = time_delay)) +
  geom_histogram(binwidth = 5, boundary = 5, fill = "#004876", color = "black") +
  scale_x_continuous(limits = c(-100, 150)) +  # limit x-axis range
  labs(title = "Histogram of Bus Delay",
       x = "Time Delay (in minutes)", y = "Occurrence") +
  theme(
    axis.ticks.length = unit(5, "pt"),
    axis.ticks = element_line(color = "black"),
    axis.line.x = element_line(color = "black"),
    axis.line.y = element_blank(),
    panel.grid.major.x = element_blank(),          
    panel.grid.minor.x = element_blank(),
    panel.grid.major.y = element_line(color = "grey80"),
    panel.grid.minor.y = element_blank(),
    panel.background = element_blank(),
    plot.title = element_text(hjust = 0.5)
  )

# Overall Summary from all_differences
all_differences <- all_differences %>%
  mutate(
    group = case_when(
      time_delay < 0 ~ "Early",
      time_delay <= 5 & time_delay >= 0 ~ "On Time",
      time_delay > 5 ~ "Late"
    )
  )

status_ratios <- all_differences %>%
  group_by(status = group) %>%
  summarise(count = n()) %>%
  ungroup() %>%
  mutate(ratio = count / sum(count))

# data table for early, late, and on-time cycle
delay_stats <- all_differences[, .(
  total_trips = .N,
  peak_1 = sum(peak_group == "1"),
  peak_2 = sum(peak_group == "2"),
  peak_3 = sum(peak_group == "3"),
  negative_delay_freq = sum(time_delay < 0, na.rm = TRUE),
  positve_delay_freq = sum(time_delay > 5, na.rm = TRUE),
  on_time_freq = sum(time_delay >= 0 & time_delay <= 5, na.rm = TRUE),
  early_freq_ratio =  sum(time_delay < 0, na.rm = TRUE)/.N,
  late_freq_ratio = sum(time_delay > 5, na.rm = TRUE) /.N,
  on_time_freq_ratio =  sum(time_delay >= 0 & time_delay <= 5, na.rm = TRUE)/.N,
  mean_delay = mean(time_delay, na.rm = TRUE),
  median_delay = median(time_delay, na.rm = TRUE),
  sd_delay = sd(time_delay, na.rm = TRUE),
  mad_delay = mad(time_delay, constant = 1, na.rm = TRUE)
), by = .(route_id, date)][order(route_id, date)]

delay_stats <- setDT(delay_stats)

# Ternary plot for each day
# Get all unique dates in order
all_dates <- sort(unique(delay_stats$date))
date_lookup <- data.table(index = seq_along(all_dates), date = all_dates)

# Store daily total summaries
all_summary_points <- list()

for (i in seq_along(all_dates)) {
  d <- all_dates[i]
  day_dt <- delay_stats[date == d]
  
  # Summarize counts per route by summing frequencies
  per_route_counts <- day_dt[, .(
    early = sum(negative_delay_freq, na.rm = TRUE),
    late = sum(positve_delay_freq, na.rm = TRUE),
    on_time = sum(on_time_freq, na.rm = TRUE)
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
    early = sum(negative_delay_freq, na.rm = TRUE),
    late = sum(positve_delay_freq, na.rm = TRUE),
    on_time = sum(on_time_freq, na.rm = TRUE)
  )]
  
  daily_totals[, total := early + late + on_time]
  daily_totals[, `:=`(
    early_freq_ratio = early / total,
    late_freq_ratio = late / total,
    on_time_freq_ratio = on_time / total,
    day_index = i
  )]
  
  # Save daily total summary
  all_summary_points[[i]] <- daily_totals
  
  # Prepare for plotting
  per_route_df <- as.data.frame(per_route_counts)
  daily_totals_df <- as.data.frame(daily_totals)
  
  # Plot ternary plot for routes + daily total
  p <- ggtern(per_route_df, aes(x = early_freq_ratio, y = late_freq_ratio, z = on_time_freq_ratio)) +
    geom_point(aes(color = "Route", shape = "Route"), alpha = 0.7, size = 3, show.legend = TRUE) +
    geom_point(data = daily_totals_df,
               aes(x = early_freq_ratio, y = late_freq_ratio, z = on_time_freq_ratio,
                   color = "Daily Summary", shape = "Daily Summary"),
               size = 4, show.legend = TRUE) +
    scale_color_manual(name = "Type", values = c("Route" = "#004876", "Daily Summary" = "#FF671B")) +
    scale_shape_manual(name = "Type", values = c("Route" = 16, "Daily Summary" = 8)) +  # circle and star
    theme_minimal() +
    labs(
      title = paste("Ternary Plot of Delay Ratios (Day", i, "-", d, ")"),
      T = "Late",
      L = "Early",
      R = "On-Time"
    ) +
    theme(
      legend.position = "right",
      plot.title = element_text(hjust = 0.5)  # centers the title
    )
  
  print(p)
  
}

# Ternary plot for the month
# Convert status_ratios to wide format
overall_ratios <- status_ratios %>%
  select(status, ratio) %>%
  pivot_wider(names_from = status, values_from = ratio, values_fill = 0) %>%
  transmute(
    early_freq_ratio = Early,
    late_freq_ratio = Late,
    on_time_freq_ratio = `On Time`,
    type = "Overall"
  )

# Combine all_summary_points into one data frame and add 'type'
daily_summary_df <- rbindlist(all_summary_points)
daily_summary_df$type <- "Daily"

# Select only the relevant columns
daily_summary_df <- daily_summary_df %>%
  select(early_freq_ratio, late_freq_ratio, on_time_freq_ratio, type)

# Combine both
combined_df <- bind_rows(daily_summary_df, overall_ratios)

p_month <- ggtern(combined_df, aes(x = early_freq_ratio,
                                   y = late_freq_ratio,
                                   z = on_time_freq_ratio,
                                   color = type,
                                   shape = type)) +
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

# stack barplot for each day against the overall
# Define custom colors for status types
custom_colors <- c(
  "Early" = "#555759",     
  "On Time" = "#FF671B",   
  "Late" = "#004876"       
)


# Add 'day_label' column: Day 1–21 for daily, 'Overall' for overall row
combined_df <- combined_df %>%
  mutate(day_label = c(paste0("Day ", 1:(n() - 1)), "Overall"))

# Pivot to long format
plot_data <- combined_df %>%
  pivot_longer(
    cols = c(early_freq_ratio, late_freq_ratio, on_time_freq_ratio),
    names_to = "status",
    values_to = "ratio"
  ) %>%
  mutate(
    status = recode(status,
                    early_freq_ratio = "Early",
                    late_freq_ratio = "Late",
                    on_time_freq_ratio = "On Time"
    ),
    day_label = factor(day_label, levels = c(paste0("Day ", 1:21), "Overall"))
  )

ggplot(plot_data, aes(x = day_label, y = ratio, fill = status)) +
  geom_bar(stat = "identity", width = 0.4) +
  geom_text(
    aes(label = paste0(round(ratio * 100), "%")),
    position = position_stack(vjust = 0.5),
    color = "white",
    size = 3.5,
    angle = 90,
    hjust = 0.5
  ) +
  scale_fill_manual(values = custom_colors) +
  labs(fill = "Status") +
  theme_void() +
  theme(
    axis.text.x = element_text(
      angle = 0,
      hjust = 0.5,
      size = 8.5,
      margin = margin(t = -10)  # Move labels closer to the bars
    ),
    axis.line.x = element_line(color = "black"),  # Add x-axis line for reference
    plot.title = element_text(hjust = 0.5),
    legend.position = "right"
  ) +
  ggtitle("Daily vs Overall Status Ratios")

# Ternary plot for route
# Compute total early, late, and on-time counts by route
route_summary <- delay_stats[, .(
  early = sum(negative_delay_freq),
  late = sum(positve_delay_freq),
  on_time = sum(on_time_freq)
), by = route_id]

# Compute total and convert to ratios
route_summary[, total := early + late + on_time]
route_summary[, `:=`(
  early_freq_ratio = early / total,
  late_freq_ratio = late / total,
  on_time_freq_ratio = on_time / total
)]

# Compute overall total frequencies across all routes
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

# Plot
p_route_ratio <- ggtern() +
  geom_point(data = route_summary,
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
    title = "Ternary Plot of Delay Ratios by Route",
    T = "Late",
    L = "Early",
    R = "On-Time"
  ) +
  theme(
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )

print(p_route_ratio)

# Find the bus route name
route_names_dt <- fread('/Users/kelvinlingshyanseng/Desktop/Bus Bunching Study/Route/routes.txt', sep = ",")
route_names_dt <- route_names_dt %>%
  select(route_id, route_long_name)

# Wrap long route names and combine with route_id
route_summary_named <- route_summary %>%
  left_join(route_names_dt, by = "route_id") %>%
  mutate(
    route_long_name = str_wrap(route_long_name, width = 20),
    route_label = paste0(route_id, "\n", route_long_name)
  )

# Top 5 routes with highest Early Ratio
top_early <- route_summary_named[order(-early_freq_ratio)][1:5]

top_early %>%
  mutate(route_label = factor(route_label, levels = route_label[order(-early_freq_ratio)])) %>%
  pivot_longer(
    cols = c(early_freq_ratio, late_freq_ratio, on_time_freq_ratio),
    names_to = "status",
    values_to = "ratio"
  ) %>%
  mutate(
    status = case_when(
      status == "early_freq_ratio" ~ "Early",
      status == "late_freq_ratio" ~ "Late",
      status == "on_time_freq_ratio" ~ "On Time"
    )
  ) %>%
  ggplot(aes(x = route_label, y = ratio, fill = status)) +
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(
    data = . %>% filter(status == "Early"),
    aes(label = paste0(round(ratio * 100), "%")),
    position = position_stack(vjust = 0.5),
    color = "white",
    size = 3
  ) +
  scale_fill_manual(values = custom_colors) +
  labs(
    title = "Top 5 Routes with Highest Early Ratio",
    x = NULL,
    y = NULL,
    fill = "Status"
  ) +
  theme_minimal() +
  theme(
    panel.background = element_blank(),
    plot.background = element_blank(),
    panel.grid = element_blank(),
    axis.line = element_blank(),
    axis.ticks = element_blank(),
    axis.text.y = element_blank(),
    axis.text.x = element_text(angle = 0, hjust = 0.5),
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )

# Top 5 routes with highest Late Ratio
top_late <- route_summary_named[order(-late_freq_ratio)][1:5]

top_late %>%
  mutate(route_label = factor(route_label, levels = route_label[order(-late_freq_ratio)])) %>%
  pivot_longer(
    cols = c(early_freq_ratio, late_freq_ratio, on_time_freq_ratio),
    names_to = "status",
    values_to = "ratio"
  ) %>%
  mutate(
    status = case_when(
      status == "early_freq_ratio" ~ "Early",
      status == "late_freq_ratio" ~ "Late",
      status == "on_time_freq_ratio" ~ "On Time"
    )
  ) %>%
  ggplot(aes(x = route_label, y = ratio, fill = status)) +
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(
    data = . %>% filter(status == "Late"),
    aes(label = paste0(round(ratio * 100), "%")),
    position = position_stack(vjust = 0.5),
    color = "white",
    size = 3
  ) +
  scale_fill_manual(values = custom_colors) +
  labs(
    title = "Top 5 Routes with Highest Late Ratio",
    x = NULL,
    y = NULL,
    fill = "Status"
  ) +
  theme_minimal() +
  theme(
    panel.background = element_blank(),
    plot.background = element_blank(),
    panel.grid = element_blank(),
    axis.line = element_blank(),
    axis.ticks = element_blank(),
    axis.text.y = element_blank(),
    axis.text.x = element_text(angle = 0, hjust = 0.5),
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )

# Top 5 routes with highest On Time Ratio
top_on_time <- route_summary_named[order(-on_time_freq_ratio)][1:5]

top_on_time %>%
  mutate(route_label = factor(route_label, levels = route_label[order(-on_time_freq_ratio)])) %>%
  pivot_longer(
    cols = c(early_freq_ratio, late_freq_ratio, on_time_freq_ratio),
    names_to = "status",
    values_to = "ratio"
  ) %>%
  mutate(
    status = case_when(
      status == "early_freq_ratio" ~ "Early",
      status == "late_freq_ratio" ~ "Late",
      status == "on_time_freq_ratio" ~ "On Time"
    )
  ) %>%
  ggplot(aes(x = route_label, y = ratio, fill = status)) +
  geom_bar(stat = "identity", width = 0.6) +
  geom_text(
    aes(label = paste0(round(ratio * 100), "%")),
    position = position_stack(vjust = 0.5),
    color = "white",
    size = 3
  ) +
  scale_fill_manual(values = custom_colors) +
  labs(
    title = "Top 5 Routes with Highest On-Time Ratio",
    x = NULL,
    y = NULL,
    fill = "Status"
  ) +
  theme_minimal() +
  theme(
    panel.background = element_blank(),
    plot.background = element_blank(),
    panel.grid = element_blank(),
    axis.line = element_blank(),
    axis.ticks = element_blank(),
    axis.text.y = element_blank(),
    axis.text.x = element_text(angle = 0, hjust = 0.5),
    legend.position = "right",
    plot.title = element_text(hjust = 0.5)
  )