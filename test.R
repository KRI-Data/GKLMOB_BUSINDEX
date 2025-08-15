library(data.table)
library(stringr)
library(lubridate)

# Test to check gtfs_rt metadata
# Set the base directory
dir_path <- "GTFS/GTFS_RT/RapidKL"

# Recursively list all CSV files in subdirectories (e.g., 2025_04, 2025_05)
csv_files <- list.files(dir_path, pattern = "\\.csv$", full.names = TRUE, recursive = TRUE)

# Initialise list
summary_list <- list()

# Loop through files
for (file_path in csv_files) {
  message("Processing: ", file_path)
  
  try({
    gtfs <- fread(file_path)
    
    # Extract date string from the filename (e.g., 2025_04-02)
    date_str <- str_extract(basename(file_path), "\\d{4}_\\d{2}-\\d{2}") |> 
      str_replace("-", "_")
    
    n_rows <- nrow(gtfs)
    
    if ("malaysia_time" %in% names(gtfs)) {
      gtfs[, malaysia_time := ymd_hms(malaysia_time, tz = "Asia/Kuala_Lumpur")]
      start_time <- format(head(gtfs$malaysia_time, 1), "%H:%M:%S")
      end_time <- format(tail(gtfs$malaysia_time, 1), "%H:%M:%S")
    } else {
      start_time <- NA
      end_time <- NA
    }
    
    summary_list[[length(summary_list) + 1]] <- data.table(
      file = basename(file_path),
      date = date_str,
      rows = n_rows,
      start_time = start_time,
      end_time = end_time
    )
  })
}

# Combine results
summary_dt <- rbindlist(summary_list, fill = TRUE)

# Save results
output_path <- "Output/test/raw_metadata.csv"
fwrite(summary_dt, output_path)

# Test to check number of bus route in gtfs and in processed files output
# Function to extract route presence
extract_route_presence <- function(dir_path) {
  csv_files <- list.files(dir_path, pattern = "\\.csv$", full.names = TRUE, recursive = TRUE)
  route_list <- list()
  
  for (file_path in csv_files) {
    message("Processing: ", file_path)
    
    try({
      gtfs <- fread(file_path, select = "route_id")
      
      date_str <- str_extract(basename(file_path), "\\d{4}_\\d{2}-\\d{2}") |>
        str_replace("-", "_")
      
      if ("route_id" %in% names(gtfs)) {
        unique_routes <- unique(gtfs$route_id)
        
        route_list[[length(route_list) + 1]] <- data.table(
          route_id = unique_routes,
          date = date_str,
          present = 1
        )
      }
    })
  }
  
  routes_long <- rbindlist(route_list, fill = TRUE)
  
  routes_wide <- dcast(
    routes_long,
    route_id ~ date,
    value.var = "present",
    fun.aggregate = length,
    drop = FALSE
  )
  
  summary_row <- as.list(colSums(routes_wide[, -1]))
  summary_row <- c(route_id = "Total Routes", summary_row)
  routes_wide <- rbind(routes_wide, summary_row)
  
  return(routes_wide)
}

# Run on both folders
dir1 <- "GTFS/GTFS_RT/RapidKL/2025_04" # change this according to the month
dir2 <- "Output/Processed data/Rapid KL/2025_04" # change this according to the month

routes_wide_1 <- extract_route_presence(dir1)
routes_wide_2 <- extract_route_presence(dir2)

# Remove "Total Routes" row for comparison
routes_only_1 <- routes_wide_1[route_id != "Total Routes"]
routes_only_2 <- routes_wide_2[route_id != "Total Routes"]

# Remove "Total Routes" row
routes_only_1 <- routes_wide_1[route_id != "Total Routes", .(route_id)]
routes_only_2 <- routes_wide_2[route_id != "Total Routes", .(route_id)]

# Add presence flags
routes_only_1[, in_GTFS := TRUE]
routes_only_2[, in_Processed := TRUE]

# Merge with all = TRUE to capture all differences
merged <- merge(
  routes_only_1, 
  routes_only_2, 
  by = "route_id", 
  all = TRUE
)

# Fill NA with FALSE for flags
merged[is.na(in_GTFS), in_GTFS := FALSE]
merged[is.na(in_Processed), in_Processed := FALSE]

# Add a status column
merged[, match_status := fifelse(
  in_GTFS & in_Processed, "Present in Both",
  fifelse(in_GTFS, "Only in GTFS", "Only in Processed")
)]

# Mismatches only
mismatches <- merged[match_status != "Present in Both"]