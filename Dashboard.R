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

routes <- fread('GTFS/GTFS_S/routes.txt', sep = ",")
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

server <- function(input, output, session) {
  
  # Theme for the UI (Dark/Light)
  output$theme_css <- renderUI({
    if (isTRUE(input$dark_mode)) {
      # Dark mode CSS
      tags$style(HTML("
        body, .container-fluid { background-color: #000000 !important; color: #FFFFFF !important; }
        .well, .panel, .sidebar, .well-lg, .box {
          background-color: #000000 !important; color: #FFFFFF !important; border-color: #222222 !important;
        }
        .nav-tabs > li > a {
          color: #FFFFFF !important; background-color: #222222 !important;
        }
        .nav-tabs > li.active > a {
          background-color: #444444 !important; color: #FFFFFF !important; font-weight: bold;
        }
        #titlePanel {
          text-align: center; font-size: 28px; font-weight: bold; margin-bottom: 20px;
        }
        table.dataTable {
          color: white !important; background-color: #111111 !important;
        }
        table.dataTable thead th {
          background-color: #222222 !important; color: white !important; border-bottom: 1px solid #444444 !important;
        }
        table.dataTable tbody td {
          border-bottom: 1px solid #333333 !important;
        }
        table.dataTable tbody tr:nth-child(even) {
          background-color: #1a1a1a !important;
        }
        table.dataTable tbody tr:hover {
          background-color: #333333 !important;
        }
        .dataTables_length label, .dataTables_filter label, .dataTables_info, .dataTables_paginate {
          color: #CCCCCC !important;
        }
        .paginate_button {
          background-color: #222222 !important; color: #CCCCCC !important;
        }
        .paginate_button.current {
          background-color: #444444 !important; color: white !important;
        }
      "))
    } else {
      # Light mode CSS
      tags$style(HTML("
        body, .container-fluid { background-color: #FFFFFF !important; color: #000000 !important; }
        .well, .panel, .sidebar, .well-lg, .box {
          background-color: #FFFFFF !important; color: #000000 !important; border-color: #CCCCCC !important;
        }
        .nav-tabs > li > a {
          color: #000000 !important; background-color: #EEEEEE !important;
        }
        .nav-tabs > li.active > a {
          background-color: #DDDDDD !important; color: #000000 !important; font-weight: bold;
        }
        #titlePanel {
          text-align: center; font-size: 28px; font-weight: bold; margin-bottom: 20px;
        }
        table.dataTable {
          color: black !important; background-color: #FFFFFF !important;
        }
        table.dataTable thead th {
          background-color: #DDDDDD !important; color: black !important; border-bottom: 1px solid #CCCCCC !important;
        }
        table.dataTable tbody td {
          border-bottom: 1px solid #EEEEEE !important;
        }
        table.dataTable tbody tr:nth-child(even) {
          background-color: #F9F9F9 !important;
        }
        table.dataTable tbody tr:hover {
          background-color: #E0E0E0 !important;
        }
        .dataTables_length label, .dataTables_filter label, .dataTables_info, .dataTables_paginate {
          color: #333333 !important;
        }
        .paginate_button {
          background-color: #EEEEEE !important; color: #333333 !important;
        }
        .paginate_button.current {
          background-color: #CCCCCC !important; color: black !important;
        }
      "))
    }
  })
  
  # Filter delay stats based on routes and date
  filtered_data <- reactive({
    req(input$all_routes, input$date_range)
    delay_stats %>%
      filter(route_id %in% input$all_routes,
             date >= input$date_range[1],
             date <= input$date_range[2])
  })
  
  # UI output for route comparison checkboxes
  # Ensure up to 3 selected routes for time series plot.
  output$compare_routes_ui <- renderUI({
    req(input$all_routes)
    filtered_choices <- route_choices[route_choices %in% input$all_routes]
    current_selected <- isolate(input$compare_routes)
    valid_selected <- intersect(current_selected, names(filtered_choices))
    if(length(valid_selected) == 0){
      valid_selected <- head(names(filtered_choices), 3)
    } else if(length(valid_selected) > 3){
      valid_selected <- head(valid_selected, 3)
    }
    checkboxGroupInput("compare_routes",
                       "Select up to 3 Routes to Plot:",
                       choices = filtered_choices,
                       selected = valid_selected)
  })
  
  observeEvent(input$compare_routes, {
    if(length(input$compare_routes) > 3){
      updateCheckboxGroupInput(session, "compare_routes",
                               selected = head(input$compare_routes, 3))
    }
  })
  
  # Render time series plot of delay ratios
  output$time_series_plot <- renderPlotly({
    req(input$ratios)
    if (is.null(input$compare_routes) || length(input$compare_routes) == 0) return(NULL)
    data_long <- filtered_data() %>%
      filter(route_id %in% input$compare_routes) %>%
      select(route_id, date, all_of(input$ratios)) %>%
      pivot_longer(cols = input$ratios, names_to = "type", values_to = "ratio") %>%
      mutate(type = recode(type,
                           "early_freq_ratio" = "early",
                           "on_time_freq_ratio" = "on time",
                           "late_freq_ratio" = "late"),
             type = factor(type, levels = c("early", "on time", "late"))) %>%
      left_join(routes, by = "route_id") %>%
      mutate(route_label = paste0(route_id, " - ", route_long_name),
             route_label_wrapped = wrap_text(route_label, width = 20))
    route_labels_wrapped <- unique(data_long$route_label_wrapped)
    
    # Define line types and colors (add defaults if missing)
    line_types <- c("solid", "dashed", "dotted", "dotdash", "longdash", "twodash")
    color_map <- c("early" = "#004876", "on time" = "#555759", "late" = "#FF671B")
    
    line_type_map <- setNames(line_types[seq_along(route_labels_wrapped)], route_labels_wrapped)
    data_long <- data_long %>% arrange(date, desc(ratio))
    
    # Change plot background based on dark_mode input
    plot_bg <- ifelse(isTRUE(input$dark_mode), "black", "white")
    text_color <- ifelse(isTRUE(input$dark_mode), "white", "black")
    
    p <- ggplot(data_long, aes(
      x = date,
      y = ratio,
      group = interaction(route_label_wrapped, type),
      color = type,
      linetype = route_label_wrapped,
      text = paste("Date:", date,
                   "<br>Ratio:", round(ratio, 3),
                   "<br>Route:", route_label)
    )) +
      geom_line(size = 1) +
      scale_color_manual(values = color_map, name = NULL) +
      scale_linetype_manual(values = line_type_map, name = NULL) +
      scale_x_date(date_labels = "%d %b %y") +
      labs(title = "Daily Ratio Time Series", x = "Date", y = "Ratio") +
      theme_minimal(base_size = 16) +
      theme(
        panel.background = element_rect(fill = plot_bg, color = NA),
        plot.background = element_rect(fill = plot_bg, color = NA),
        legend.background = element_rect(
          fill = plot_bg,
          colour = ifelse(isTRUE(input$dark_mode), "white", "black"),
          size = 0.
        ),
        legend.key = element_rect(fill = plot_bg),
        legend.text = element_text(color = text_color, size = 10),
        legend.title = element_text(color = text_color),
        axis.text = element_text(color = text_color),
        axis.title = element_text(color = text_color),
        plot.title = element_text(color = text_color, face = "bold", size = 14, hjust = 0.5),
        panel.grid.major = element_line(color = ifelse(isTRUE(input$dark_mode), "gray30", "gray80")),
        panel.grid.minor = element_line(color = ifelse(isTRUE(input$dark_mode), "gray20", "gray90"))
      )
    
    
    ggplotly(p, tooltip = "text") %>%
      layout(
        plot_bgcolor = plot_bg,
        paper_bgcolor = plot_bg,
        font = list(color = text_color)
      )
  })
  
  # Render summary table of delay ratios
  output$summary_table <- renderDT({
    if (is.null(input$all_routes) || length(input$all_routes) == 0) {
      return(datatable(data.frame(Message = "Please select at least one route.")))
    }
    
    data <- filtered_data()
    
    if (input$network_summary) {
      day_dt <- as.data.table(data)
      daily_totals <- day_dt[, .(
        early = sum(negative_delay_freq, na.rm = TRUE),
        late = sum(positve_delay_freq, na.rm = TRUE),
        on_time = sum(on_time_freq, na.rm = TRUE)
      ), by = date]
      
      daily_totals[, total := early + late + on_time]
      daily_totals[, `:=`(
        early_freq_ratio = early / total,
        late_freq_ratio = late / total,
        on_time_freq_ratio = on_time / total
      )]
      
      summary <- daily_totals[, .(
        Date = date,
        Early = percent(early_freq_ratio, accuracy = 0.1),
        On_Time = percent(on_time_freq_ratio, accuracy = 0.1),
        Late = percent(late_freq_ratio, accuracy = 0.1)
      )]
      
      datatable(summary, options = list(pageLength = 10))
      
    } else {
      data %>%
        group_by(route_id) %>%
        summarise(
          avg_early = mean(early_freq_ratio, na.rm = TRUE),
          avg_late = mean(late_freq_ratio, na.rm = TRUE),
          avg_on_time = mean(on_time_freq_ratio, na.rm = TRUE),
          .groups = 'drop'
        ) %>%
        mutate(across(starts_with("avg_"), scales::percent)) %>%
        left_join(routes, by = "route_id") %>%
        select(route_id, route_long_name, avg_early, avg_on_time, avg_late) %>%
        rename(
          'Route ID' = route_id,
          'Route Name' = route_long_name,
          'Early' = avg_early,
          'On Time' = avg_on_time,
          'Late' = avg_late
        ) %>%
        datatable(options = list(pageLength = 10))
    }
  })
  
  # Render daily delay ratios of the selected routes
  output$route_matrix_table <- renderDT({
    req(input$all_routes)
    data <- filtered_data() %>%
      left_join(routes, by = "route_id") %>%
      mutate(route_label = paste0(route_id, " - ", route_long_name))
    
    data_long <- data %>%
      select(route_label, date, early_freq_ratio, on_time_freq_ratio, late_freq_ratio) %>%
      pivot_longer(cols = c(early_freq_ratio, on_time_freq_ratio, late_freq_ratio),
                   names_to = "type", values_to = "ratio") %>%
      mutate(type = recode(type,
                           "early_freq_ratio" = "Early",
                           "on_time_freq_ratio" = "On Time",
                           "late_freq_ratio" = "Late"))
    
    data_wide <- data_long %>%
      group_by(route_label, type, date) %>%
      summarise(ratio = mean(ratio, na.rm = TRUE), .groups = "drop") %>%
      pivot_wider(names_from = date, values_from = ratio) %>%
      arrange(route_label, factor(type, levels = c("Early", "On Time", "Late")))
    
    data_wide_fmt <- data_wide %>%
      mutate(across(where(is.numeric), ~ percent(.x, accuracy = 0.1)))
    
    datatable(
      data_wide_fmt,
      rownames = FALSE,
      options = list(
        pageLength = 15,
        scrollX = TRUE  # Enables horizontal scrolling
      ),
      caption = htmltools::tags$caption(
        style = 'caption-side: top; text-align: left; font-weight: bold;',
        'Daily Route-Level Matrix: Early / On Time / Late Percentages by Date'
      )
    )
  })
}

# Run the Shiny app
shinyApp(ui, server)