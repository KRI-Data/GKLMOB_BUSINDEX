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