# scripts/data_ingestion.R
# Responsibilities:
# * Fetch weather data from API or CSV (Simulating here for robust reproducibility without API limits)
# * Convert raw data into standardized schema

suppressPackageStartupMessages({
  library(dplyr)
  library(lubridate)
})

# Create directory if it doesn't exist
dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)

# Parameters
set.seed(42)
cities <- c("New York", "London", "Tokyo", "Sydney", "Mumbai")
n_days <- 365 * 2 # 2 years of historical data
hours_per_day <- 24

# Generate datetimes
start_date <- as.POSIXct("2024-01-01 00:00:00", tz = "UTC")

# Generate sequences for each city
df_list <- lapply(cities, function(city) {
  dt_seq <- seq(from = start_date, by = "hour", length.out = n_days * hours_per_day)
  
  # Base distributions tailored per city
  if(city == "New York") { base_temp = 12; temp_var = 15; hum=60; rain_prob=0.1; wind=10 }
  else if(city == "London") { base_temp = 10; temp_var = 8; hum=75; rain_prob=0.2; wind=15 }
  else if(city == "Tokyo") { base_temp = 16; temp_var = 12; hum=70; rain_prob=0.15; wind=12 }
  else if(city == "Sydney") { base_temp = 18; temp_var = 7; hum=65; rain_prob=0.08; wind=14 }
  else { base_temp = 27; temp_var = 5; hum=80; rain_prob=0.25; wind=8 } # Mumbai
  
  # Generate seasonal effect (sine wave over a year)
  day_of_year <- yday(dt_seq)
  seasonal_effect <- -cos(2 * pi * day_of_year / 365.25) * temp_var
  
  # Daily cycle effect
  hour_of_day <- hour(dt_seq)
  daily_effect <- -cos(2 * pi * (hour_of_day - 4) / 24) * 3 # coolest at 4am
  
  temps <- base_temp + seasonal_effect + daily_effect + rnorm(length(dt_seq), sd = 2)
  
  # Adding a few random NA values to test cleaning pipeline
  na_indices <- sample(1:length(temps), size = floor(0.005 * length(temps)))
  temps[na_indices] <- NA
  
  humidities <- pmin(100, pmax(20, hum + rnorm(length(dt_seq), sd = 10)))
  
  # rainfall mostly 0
  is_raining <- runif(length(dt_seq)) < rain_prob
  rainfalls <- ifelse(is_raining, rexp(length(dt_seq), rate=0.2), 0)
  
  winds <- pmax(0, wind + rnorm(length(dt_seq), sd = 4))
  
  data.frame(
    datetime = format(dt_seq, "%Y-%m-%d %H:%M:%S"),
    city = city,
    temperature = round(temps, 1),
    humidity = round(humidities, 1),
    rainfall = round(rainfalls, 2),
    wind_speed = round(winds, 1),
    stringsAsFactors = FALSE
  )
})

weather_raw <- bind_rows(df_list)

# Add some duplicate rows to test cleaning pipeline
weather_raw <- bind_rows(weather_raw, weather_raw[sample(1:nrow(weather_raw), 50), ])

# Schema validation exactly matching specifications
stopifnot(is.character(weather_raw$datetime))
stopifnot(is.character(weather_raw$city))
stopifnot(is.numeric(weather_raw$temperature))
stopifnot(is.numeric(weather_raw$humidity))
stopifnot(is.numeric(weather_raw$rainfall))
stopifnot(is.numeric(weather_raw$wind_speed))

# Write to CSV
write.csv(weather_raw, "data/raw/weather_raw.csv", row.names = FALSE)
cat("Successfully generated data/raw/weather_raw.csv with", nrow(weather_raw), "rows.\n")
