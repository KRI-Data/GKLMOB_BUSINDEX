library(shiny)
library(plotly)
library(dplyr)
library(tidyr)
library(lubridate)
library(ggplot2)
library(DT)
library(data.table)
library(scales)

# Load data
delay_stats <- fread('Output/Result/delay_stats.csv')
delay_stats <- setDT(delay_stats)

routes <- fread('Route/routes.txt', sep = ",")
routes <- routes[, .(route_id, route_long_name)]

delay_stats$date <- as.Date(delay_stats$date)