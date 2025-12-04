# GKLMOB_BUSINDEX

## 🚌 Bus Performance Index (BPI)

This project aims to detect, analyze, and visualize bus performance in Greater Kuala Lumpur using real-time and static General Transit Feed Specification (GTFS) data for Rapid KL Buses and Rapid KL MRT Feeder services.

Using the results obtained from the analysis, both an interactive dashboard and a scrollytelling narrative were developed to present and communicate the findings effectively.

------------------------------------------------------------------------

## Getting Started
### 1. Install Dependencies

To install Next.js framework, run:

```bash
npm install
```

### 2. Run the App

From the project directory, run:

```bash
npm run dev
```
------------------------------------------------------------------------

## Project Structure

The project is organised as follow:

```bash
GKLMOB-BUS-DASHBOARD/
├── Augmented Schedule/        # Schedule augmented from the GTFS-S.
├── GTFS/                      # Contain all GTFS file for Rapid KL buses and MRT Feeder buses
├── Output/                    # Contain all preprocess and analysis result
├── Bus_preprocess.R           # Preprocess all buses movement and obtain the timestamp when it arrived to designated bus stop
├── Bus_lane_to_bus_stop.R     # Bind all bus routes information and its bus stop
├── Bus_schedule.R             # Augment the schedule from GTFS-S
├── Index.R                    # Construct BPI index and visualise the data    
├── Merge_rt_static_gtfs.R     # Bind Bus Preprocess result and the bus stop information
├── README.md                  # Documentation
└── Test.R                     # Test to check bug

```

------------------------------------------------------------------------

## Author : Kelvin Ling Shyan Seng, Gregory Ho Wai Son
