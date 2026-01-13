# GKLMOB_BUSINDEX
 
## 🚌 Bus Performance Index (BPI)
 
This project aims to detect, analyze, and visualize bus performance in Greater Kuala Lumpur using real-time and static General Transit Feed Specification (GTFS) data for Rapid KL Buses and Rapid KL MRT Feeder services.
 
Using the results obtained from the analysis, both an interactive dashboard and a scrollytelling narrative were developed to present and communicate the findings effectively.
 
------------------------------------------------------------------------
 
## Getting Started
 
### Prerequisites

- R (≥ 4.2 recommended).
- Install all required packages by running:

  ```bash
  Rscript 00_requirements.R
 
### Input data layout
 
- Static GTFS feeds live under `GTFS/GTFS_S/<operator>/` and should include `routes.txt`, `stops.txt`, `stop_times.txt`, and (for MRT Feeder) `trips.txt`.
- Real-time feeds live under `GTFS/GTFS_RT/<operator>/<YYYY_MM>/` and should include files such as `bus_positions_YYYY_MM-DD.csv` or `mrt_positions_YYYY_MM-DD.csv`.
 
### Running the workflow
 
The scripts are designed to be run sequentially. A typical end-to-end run looks like this:
 
1. **Generate augmented schedules** (from static GTFS)  
   ```bash
   Rscript -e 'source("01_bus_schedule.R"); generate_augmented_schedule("Rapid KL"); generate_augmented_schedule("MRT Feeder")'
   ```  
   Output: `Augmented Schedule/Augmented Schedule <operator>.csv`.
 
2. **Link routes to stops** (create clean stop/route lanes)  
   ```bash
   Rscript -e 'source("02_bus_lane_to_bus_stop_loc.R"); generate_bus_route_to_bus_lane("Rapid KL"); generate_bus_route_to_bus_lane("MRT Feeder")'
   ```  
   Output: `GTFS/GTFS_S/<operator>/bus route to bus lane <operator>.csv`.
 
3. **Preprocess vehicle telemetry** (clean and order real-time bus positions)  
   ```bash
   Rscript -e 'source("03_bus_preprocess.R"); bus_preprocess("Rapid KL", "2022_05-01")'
   ```  
   Output: per-route arrivals under `Output/Processed data/<operator>/<YYYY_MM>/<route>/route_<route>_<date>.csv`. Replace the date with the processing day you wish to analyze.
 
4. **Merge real-time and static data** (align real_time bus positions to stops)  
   ```bash
   Rscript -e 'source("04_merge_rt_static_gtfs.R"); merge_gtfs("Rapid KL", "2022_05-01")'
   ```  
   Output: `Output/matched_<route>_<date>.csv` containing per-stop arrivals with metadata.
 
5. **Build the Bus Performance Index (BPI)** (filter, score, and visualize)  
   Source `05_Index.R` and run the helper functions to compute scores and plots. A typical sequence is: `filter_data("Rapid KL", c("2025_04", "2025_05", "2025_06))`, `prepare_index_data()`, `calculate_index_component()`, `monthly_bpi_median(reg_dt)`, then `zero_I_vs_non_zero_I_graph("Rapid KL")` and `ternary_plot()`. The bottom of the script shows example calls you can reuse. Outputs include BPI summaries and ternary plots.
 
Each script can be rerun independently. If you are iterating on a single day/operator, rerun steps 3–5 after updating GTFS_RT or cleaning parameters.

Note that for this project, only non-public holiday weekday are used, hence any latest GTFS should exclude non-public holiday and GTFS_RT with incomplete data (in incomplete_date).
 
## Project Structure
 
The project is organised as follow:
 
```bash
GKLMOB-BUS-BUSINDEX/
├── Augmented Schedule/         # Schedules augmented from GTFS-S data
├── GTFS/                       # All GTFS files for Rapid KL buses and MRT Feeder buses
├── Incomplete Data/            # date with incomplete GTFS_RT is updated here
├── Output/                     # Preprocessed data and analysis results
├── 00_requirements.R           # All needed packages can be install here
├── 01_bus_schedule.R           # Generate augmented schedules from GTFS-S
├── 02_bus_lane_to_bus_stop_loc.R   # Link each bus route with its corresponding bus stops
├── 03_bus_preprocess.R         # Preprocess bus movement and extract arrival timestamps at each stop
├── 04_merge_rt_static_gtfs.R   # Combine real-time preprocessing output with static bus stop information
├── 05_Index.R                  # Construct the Bus Performance Index (BPI) and visualize results
├── README.md                   # Project documentation
└── test.R                      # Utility script for debugging and validation
```
 
------------------------------------------------------------------------
 
## Author : Kelvin Ling Shyan Seng, Gregory Ho Wai Son