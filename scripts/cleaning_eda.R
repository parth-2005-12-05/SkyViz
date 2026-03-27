# scripts/cleaning_eda.R
# Responsibilities:
# * Clean dataset: handling missing values & outliers, remove duplicates
# * EDA Summary calculation

suppressPackageStartupMessages({
  library(dplyr)
  library(lubridate)
  library(data.table)
  library(tidyr)
})

# Create directory
dir.create("data/processed", recursive = TRUE, showWarnings = FALSE)
dir.create("outputs", recursive = TRUE, showWarnings = FALSE)

cat("Reading raw data...\n")
weather_raw <- fread("data/raw/weather_raw.csv", data.table = FALSE)

cat("Running data cleaning pipeline...\n")
# 1. Cleaning Pipeline
weather_clean <- weather_raw %>%
  # Remove duplicates
  distinct() %>%
  # Ensure correct datatypes
  mutate(
    datetime = ymd_hms(datetime, truncated = 3),
    city = as.character(city),
    temperature = as.numeric(temperature),
    humidity = as.numeric(humidity),
    rainfall = as.numeric(rainfall),
    wind_speed = as.numeric(wind_speed)
  ) %>%
  # Sort by datetime within city
  arrange(city, datetime)

# 2. Handling Missing Values using forward-fill then backward-fill
weather_clean <- weather_clean %>%
  group_by(city) %>%
  fill(temperature, humidity, rainfall, wind_speed, .direction = "downup") %>%
  ungroup()

# 3. Outlier handling
# Removing physiologically impossible temperature anomalies or bounds
weather_clean <- weather_clean %>%
  filter(
    temperature >= -50 & temperature <= 60,
    humidity >= 0 & humidity <= 100,
    rainfall >= 0,
    wind_speed >= 0
  )

# 4. EDA Summary Generation
cat("Generating EDA Summary...\n")
eda_summary <- weather_clean %>%
  group_by(city) %>%
  summarise(
    avg_temp = round(mean(temperature, na.rm = TRUE), 2),
    max_temp = round(max(temperature, na.rm = TRUE), 2),
    min_temp = round(min(temperature, na.rm = TRUE), 2),
    avg_humidity = round(mean(humidity, na.rm = TRUE), 2)
  )

# Formulate format to standard schema before writing
weather_out <- weather_clean %>%
  mutate(datetime = format(datetime, "%Y-%m-%d %H:%M:%S"))

# 5. Output
fwrite(weather_out, "data/processed/weather_clean.csv")
fwrite(eda_summary, "outputs/eda_summary.csv")

cat("Successfully cleaned dataset and wrote summaries.\n")
cat("Rows remaining:", nrow(weather_out), "\n")
