# scripts/forecasting.R
# Responsibilities:
# * Build time-series models
# * Generate forecasts
# * Detect anomalies using statistical thresholds

suppressPackageStartupMessages({
  library(dplyr)
  library(lubridate)
  library(data.table)
  library(forecast)
})

cat("Reading cleaned data for forecasting & analysis...\n")
weather_clean <- fread("data/processed/weather_clean.csv", data.table = FALSE)

# Convert datetime
weather_clean <- weather_clean %>%
  mutate(datetime = ymd_hms(datetime, truncated = 3)) %>%
  arrange(city, datetime)

cities <- unique(weather_clean$city)

# Output accumulators
forecast_list <- list()
anomaly_list <- list()
metrics_list <- list()

# Process each city
for(c in cities) {
  cat("Processing forecasting for:", c, "\n")
  
  # For forecasting, daily granularity is much better suited for 14 day forecasts 
  daily_data <- weather_clean %>%
    filter(city == c) %>%
    mutate(date = as.Date(datetime)) %>%
    group_by(date) %>%
    summarise(temperature = mean(temperature, na.rm=TRUE)) %>%
    ungroup() %>%
    arrange(date)
    
  # Create time series object
  ts_data <- ts(daily_data$temperature, frequency = 365)
  
  # Train ARIMA
  fit <- tryCatch({
    auto.arima(ts_data)
  }, error = function(e) {
    cat("ARIMA failed for", c, "- using naive.\n")
    naive(ts_data)
  })
  
  # Forecast next 14 days
  fc <- forecast(fit, h = 14)
  
  last_date <- max(daily_data$date)
  future_dates <- seq(last_date + 1, by = "day", length.out = 14)
  
  # Store forecasts
  forecast_list[[c]] <- data.frame(
    datetime = format(as.POSIXct(paste(future_dates, "12:00:00")), "%Y-%m-%d %H:%M:%S"),
    city = c,
    predicted_temperature = round(as.numeric(fc$mean), 2),
    stringsAsFactors = FALSE
  )
  
  # Store Metrics
  acc <- accuracy(fit)
  metrics_list[[c]] <- data.frame(
    model = "ARIMA",
    rmse = round(acc[1, "RMSE"], 3),
    mae = round(acc[1, "MAE"], 3),
    city = c,
    stringsAsFactors = FALSE
  )
  
  cat("Processing anomalies for:", c, "\n")
  # Anomaly Detection
  # Using standard threshold: Mean ± 2.5 * SD by month to capture seasonal baselines
  hourly_data <- weather_clean %>% filter(city == c)
  
  hourly_data <- hourly_data %>%
    mutate(month = month(datetime)) %>%
    group_by(month) %>%
    mutate(
      month_mean = mean(temperature, na.rm=TRUE),
      month_sd = sd(temperature, na.rm=TRUE),
      anomaly_flag = ifelse(abs(temperature - month_mean) > (2.5 * month_sd), 1, 0)
    ) %>%
    ungroup()
    
  anomaly_list[[c]] <- hourly_data %>%
    select(datetime, city, temperature, anomaly_flag) %>%
    mutate(datetime = format(datetime, "%Y-%m-%d %H:%M:%S"))
}

# Combine and write
cat("Writing forecast and anomaly outputs...\n")
forecast_df <- bind_rows(forecast_list)
anomaly_df <- bind_rows(anomaly_list)
metrics_df <- bind_rows(metrics_list)

fwrite(forecast_df, "outputs/forecast.csv")
fwrite(anomaly_df, "outputs/anomalies.csv")
fwrite(metrics_df, "outputs/model_metrics.csv")

cat("Forecasting and Anomaly Detection completed.\n")
