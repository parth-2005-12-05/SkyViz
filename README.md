# Intelligent Weather Data Visualization & Forecast Analytics System

This project is an end-to-end data science system in R providing data ingestion, cleaning, forecasting, and a Shiny dashboard for visualization.

## Architecture Guidelines

The system strictly adheres to the schema: `datetime`, `city`, `temperature`, `humidity`, `rainfall`, `wind_speed`.

### Project Scaffolding
- `data/raw/`: Contains raw simulation outputs (or API dumps)
- `data/processed/`: Cleaned dataset
- `scripts/`: Data pipeline processors
- `app/`: Shiny web application files
- `outputs/`: Aggregations, forecasts, and anomalies
- `models/`: Sub-artifacts related to the machine-learning pipeline (if saved)

## Execution Instructions

Run these pipeline stages in sequence.

### Step 1: Data Ingestion
Generate or fetch the raw dataset:
```R
source('scripts/data_ingestion.R')
```
*Outputs: `data/raw/weather_raw.csv`*

### Step 2: Data Cleaning & EDA
Execute EDA script:
```R
source('scripts/cleaning_eda.R')
```
*Outputs: `data/processed/weather_clean.csv`, `outputs/eda_summary.csv`*

### Step 3: Forecasting
Run ARIMA modeling and Anomaly detection logic:
```R
source('scripts/forecasting.R')
```
*Outputs: `outputs/forecast.csv`, `outputs/anomalies.csv`, `outputs/model_metrics.csv`*

### Step 4: Run the Dashboard
Run the dashboard in your console using:
```R
shiny::runApp('app')
```
# SkyViz
