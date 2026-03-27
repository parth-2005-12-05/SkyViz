# app/ui.R
library(shiny)
library(shinythemes)
library(plotly)
library(DT)

fluidPage(
  theme = shinytheme("flatly"),
  
  titlePanel("Intelligent Weather System"),
  
  sidebarLayout(
    sidebarPanel(
      h4("Filters"),
      uiOutput("citySelectUI"),
      uiOutput("dateRangeUI"),
      hr(),
      h4("Summary Station Metrics"),
      uiOutput("summaryMetricsUI"),
      br(),
      h4("Active Alerts"),
      uiOutput("alertsUI")
    ),
    
    mainPanel(
      tabsetPanel(
        tabPanel("Overview & Anomalies",
                 br(),
                 h4("Temperature Trends & Anomalies"),
                 plotlyOutput("trendPlot", height = "400px"),
                 hr(),
                 fluidRow(
                   column(6, h4("Humidity Trends"), plotlyOutput("humidityPlot")),
                   column(6, h4("Rainfall Trends"), plotlyOutput("rainfallPlot"))
                 )
        ),
        tabPanel("Forecast",
                 br(),
                 h4("14-Day Temperature Forecast"),
                 plotlyOutput("forecastPlot", height = "400px"),
                 hr(),
                 h4("Forecast Metrics"),
                 tableOutput("metricsTable")
        ),
        tabPanel("Data Explorer",
                 br(),
                 DTOutput("dataTable")
        )
      )
    )
  )
)
