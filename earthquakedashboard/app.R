# app.R
library(shiny)
library(httr)
library(jsonlite)
library(dplyr)
library(leaflet)
library(DT)

# Function to fetch and process data
get_earthquake_data <- function() {
  url <- "https://earthquake.usgs.gov/earthquakes/feed/v1.0/summary/2.5_day.geojson"
  res <- httr::GET(url)
  data <- jsonlite::fromJSON(httr::content(res, "text"), flatten = TRUE)
  
  # data = fromJSON(rawToChar(res$content))
  # data$features$geometry
  
  
  
  
  # Convert features to dataframe
  df <- data$features %>%
    mutate(
      mag = properties.mag,
      place = properties.place,
      time = as.POSIXct(properties.time / 1000, origin = "1970-01-01", tz = "UTC"),
      lon = sapply(geometry.coordinates, function(x) x[1]),
      lat = sapply(geometry.coordinates, function(x) x[2]),
      depth = sapply(geometry.coordinates, function(x) x[3]),
      url = properties.url
    ) %>%
    select(time, mag, place, lat, lon, depth, url) %>%
    arrange(desc(mag))
  
  
  return(df)
}

ui <- fluidPage(
  titlePanel("Earthquake Dashboard"),
  fluidRow(
    column(4,
           h3("Summary Stats"),
           verbatimTextOutput("summary")
    ),
    column(8,
           leafletOutput("map", height = 400)
    )
  ),
  fluidRow(
    column(12,
           DTOutput("table")
    )
  )
)

server <- function(input, output, session) {
  
  eq_data <- reactive({
    get_earthquake_data()
  })
  
  output$summary <- renderPrint({
    df <- eq_data()
    list(
      Total_Earthquakes = nrow(df),
      Largest_Magnitude = max(df$mag, na.rm = TRUE),
      Average_Magnitude = round(mean(df$mag, na.rm = TRUE), 2)
    )
  })
  
  output$map <- renderLeaflet({
    df <- eq_data()
    leaflet(df) %>%
      addTiles() %>%
      addCircleMarkers(~lon, ~lat,
                       radius = ~mag * 2,
                       popup = ~paste0("<b>", place, "</b><br>",
                                       "Magnitude: ", mag, "<br>",
                                       "Depth: ", depth, " km<br>",
                                       "<a href='", url, "' target='_blank'>More info</a>"),
                       color = "red", fillOpacity = 0.7)
  })
  
  output$table <- renderDT({
    df <- eq_data()
    datatable(df, escape = FALSE, options = list(pageLength = 10))
  })
}

shinyApp(ui, server)
