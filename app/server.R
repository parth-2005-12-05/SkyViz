# app/server.R
library(shiny)
library(dplyr)
library(ggplot2)
library(plotly)
library(data.table)
library(lubridate)
library(DT)

# Adjust path in case app is run from inside the app/ directory directly
data_dir_prefix <- if(dir.exists("data")) "" else "../"

# Read in outputs pipeline
weather_clean <- fread(paste0(data_dir_prefix, "data/processed/weather_clean.csv"), data.table = FALSE) %>% mutate(datetime = ymd_hms(datetime, truncated = 3))
eda_summary <- fread(paste0(data_dir_prefix, "outputs/eda_summary.csv"), data.table = FALSE)
forecast_data <- fread(paste0(data_dir_prefix, "outputs/forecast.csv"), data.table = FALSE) %>% mutate(datetime = ymd_hms(datetime, truncated = 3))
anomalies_data <- fread(paste0(data_dir_prefix, "outputs/anomalies.csv"), data.table = FALSE) %>% mutate(datetime = ymd_hms(datetime, truncated = 3))
metrics_data <- fread(paste0(data_dir_prefix, "outputs/model_metrics.csv"), data.table = FALSE)

function(input, output, session) {
  
  # --- Dynamic UI Elements ---
  output$citySelectUI <- renderUI({
    cities <- sort(unique(weather_clean$city))
    selectInput("city", "Select City:", choices = cities, selected = cities[1])
  })
  
  output$dateRangeUI <- renderUI({
    min_date <- min(as.Date(weather_clean$datetime))
    max_date <- max(as.Date(weather_clean$datetime))
    
    # Default to last 30 days of data for a clearer initial plot
    start_date <- max_date - 30
    
    dateRangeInput("dateRange", "Select Date Range:",
                   start = start_date, end = max_date,
                   min = min_date, max = max_date)
  })
  
  # --- Reactive Data Processing ---
  filtered_weather <- reactive({
    req(input$city, input$dateRange)
    weather_clean %>%
      filter(city == input$city,
             as.Date(datetime) >= input$dateRange[1],
             as.Date(datetime) <= input$dateRange[2])
  })
  
  filtered_anomalies <- reactive({
    req(input$city, input$dateRange)
    anomalies_data %>%
      filter(city == input$city,
             as.Date(datetime) >= input$dateRange[1],
             as.Date(datetime) <= input$dateRange[2],
             anomaly_flag == 1)
  })
  
  # --- Summary & Alerts ---
  output$summaryMetricsUI <- renderUI({
    req(input$city)
    city_summary <- eda_summary %>% filter(city == input$city)
    
    HTML(paste0(
      "<b>Avg Temp:</b> ", city_summary$avg_temp, " °C<br/>",
      "<b>Max Temp:</b> ", city_summary$max_temp, " °C<br/>",
      "<b>Min Temp:</b> ", city_summary$min_temp, " °C<br/>",
      "<b>Avg Humidity:</b> ", city_summary$avg_humidity, " %"
    ))
  })
  
  output$alertsUI <- renderUI({
    req(input$city)
    anoms <- filtered_anomalies()
    n_anoms <- nrow(anoms)
    
    if(n_anoms > 0) {
      div(class = "alert alert-danger",
          HTML(paste("<b>Alert:</b>", n_anoms, "temperature anomalies detected in the selected period!")))
    } else {
      div(class = "alert alert-success",
          "All clear. No anomalies detected.")
    }
  })
  
  # --- Plots ---
  # Main Trend & Anomaly Plot
  output$trendPlot <- renderPlotly({
    df <- filtered_weather()
    anoms <- filtered_anomalies()
    
    p <- ggplot() +
      geom_line(data = df, aes(x = datetime, y = temperature), color = "steelblue", alpha = 0.8) +
      theme_minimal() +
      labs(x = "Date", y = "Temperature (°C)", title = paste("Temperature in", input$city))
    
    if(nrow(anoms) > 0) {
      p <- p + geom_point(data = anoms, aes(x = datetime, y = temperature, text = "Anomaly"), color = "red", size = 2)
    }
    
    ggplotly(p)
  })
  
  # Humidity Plot
  output$humidityPlot <- renderPlotly({
    df <- filtered_weather()
    p <- ggplot(df, aes(x = datetime, y = humidity)) +
      geom_line(color = "darkgreen", alpha = 0.7) +
      theme_minimal() +
      labs(x = "Date", y = "Humidity (%)")
    ggplotly(p)
  })
  
  # Rainfall Plot
  output$rainfallPlot <- renderPlotly({
    df <- filtered_weather()
    p <- ggplot(df, aes(x = datetime, y = rainfall)) +
      geom_col(color = "darkblue", fill = "lightblue", alpha = 0.7) +
      theme_minimal() +
      labs(x = "Date", y = "Rainfall (mm)")
    ggplotly(p)
  })
  
  # Forecast Plot
  output$forecastPlot <- renderPlotly({
    req(input$city)
    
    # Actual historical context (last 30 days)
    max_date_hist <- max(as.Date(weather_clean$datetime))
    df_hist <- weather_clean %>% 
      filter(city == input$city, as.Date(datetime) >= (max_date_hist - 30))
      
    # Downsample historical to daily average to match forecast granularity visually
    df_hist_daily <- df_hist %>%
      mutate(date = as.Date(datetime)) %>%
      group_by(date) %>%
      summarise(predicted_temperature = mean(temperature, na.rm=TRUE)) %>%
      ungroup() %>%
      mutate(datetime = as.POSIXct(paste(date, "12:00:00")))
    
    df_fc <- forecast_data %>% filter(city == input$city)
    
    p <- ggplot() +
      geom_line(data = df_hist_daily, aes(x = datetime, y = predicted_temperature, color = "Actual (Daily Avg)"), size = 1) +
      geom_line(data = df_fc, aes(x = datetime, y = predicted_temperature, color = "Forecast"), size = 1, linetype = "dashed") +
      scale_color_manual(values = c("Actual (Daily Avg)" = "steelblue", "Forecast" = "orange")) +
      theme_minimal() +
      labs(x = "Date", y = "Temperature (°C)", color = "Legend", 
           title = paste("14-Day Forecast for", input$city))
           
    ggplotly(p)
  })
  
  # Metrics Table
  output$metricsTable <- renderTable({
    req(input$city)
    metrics_data %>% filter(city == input$city) %>% select(Model = model, RMSE = rmse, MAE = mae)
  })
  
  # Data Explorer
  output$dataTable <- renderDT({
    datatable(filtered_weather(), options = list(pageLength = 10, scrollX = TRUE))
  })
}
