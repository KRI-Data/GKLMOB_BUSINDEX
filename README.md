# GKLMOB_BUSINDEX

## 🚌 Bus Performance Index (BPI)

This project aims to detect, analyze, and visualize bus performance in Greater Kuala Lumpur using real-time and static General Transit Feed Specification (GTFS) data for Rapid KL Buses and Rapid KL MRT Feeder services.

Using the results obtained from the analysis, both an interactive dashboard and a scrollytelling narrative were developed to present and communicate the findings effectively.

------------------------------------------------------------------------

## Project Structure

The project is organised as follow:

```bash
GKLMOB-BUS-BUSINDEX/
├── Augmented Schedule/         # Schedules augmented from GTFS-S data
├── GTFS/                       # All GTFS files for Rapid KL buses and MRT Feeder buses
├── Output/                     # Preprocessed data and analysis results
├── 03_bus_preprocess.R         # Preprocess bus movement and extract arrival timestamps at each stop
├── 02_bus_lane_to_bus_stop.R   # Link each bus route with its corresponding bus stops
├── 01_bus_schedule.R           # Generate augmented schedules from GTFS-S
├── 05_index.R                  # Construct the Bus Performance Index (BPI) and visualize results
├── 04_merge_rt_static_gtfs.R   # Combine real-time preprocessing output with static bus stop information
├── README.md                   # Project documentation
└── Test.R                      # Utility script for debugging and validation
```

------------------------------------------------------------------------

## Author : Kelvin Ling Shyan Seng, Gregory Ho Wai Son
