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

# Create a named vector for route choices
route_choices <- setNames(
  routes$route_id,
  paste0(routes$route_id, " - ", routes$route_long_name)
)

# Define a function to wrap long text for HTML display
wrap_text <- function(text, width = 20) {
  sapply(text, function(x) {
    paste(strwrap(x, width = width), collapse = "<br>")
  })
}