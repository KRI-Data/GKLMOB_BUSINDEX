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

ui <- fluidPage(
  # Theme toggle button
  div(style = "text-align:center; margin-bottom: 10px;",
      checkboxInput("dark_mode", "Enable Dark Mode", value = TRUE)
  ),
  
  # Dynamic CSS based on theme
  uiOutput("theme_css"),
  
  # Title panel
  div(id = "titlePanel", "Bus Service Punctuality Dashboard"),
  
  # Page layout with a sidebar and main area
  sidebarLayout(
    sidebarPanel(
      selectizeInput(
        "all_routes", "Select Routes to Filter Data:",
        choices = route_choices,
        selected = routes$route_id[1],
        multiple = TRUE
      ),
      dateRangeInput("date_range", "Select Date Range:",
                     start = min(delay_stats$date),
                     end = max(delay_stats$date)),
      checkboxGroupInput("ratios", "Select Ratios to Display:",
                         choices = c("Early" = "early_freq_ratio", 
                                     "Late" = "late_freq_ratio", 
                                     "On-Time" = "on_time_freq_ratio"),
                         selected = c("early_freq_ratio", "late_freq_ratio", "on_time_freq_ratio")),
      checkboxInput("network_summary", "Network-wide Daily Summary", FALSE),
      uiOutput("compare_routes_ui")
    ),
    
    # Main content area (right side)
    mainPanel(
      tabsetPanel(
        tabPanel("Time Series Plot", plotlyOutput("time_series_plot", height = "700px")), # First tab: Time series plot
        tabPanel("Summary Table", DTOutput("summary_table")), # Sec tab: summary table
        tabPanel("Route Matrix Table", DTOutput("route_matrix_table")) # Third tab: Daily route level table
      )
    )
  )
)
