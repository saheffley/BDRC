library(tidyverse)
library(shiny)
library(leaflet)
library(readxl)
library(bslib)

runners <- read_excel("data/rundata2026.xlsx")
  
race_distances <- runners %>%
  group_by(race, date, race_type, distance_km, distance_mi, city, state, country, lat, long) %>%
  summarise(
    n_runners = n_distinct(name),
    runner_names = paste(sort(unique(name)), collapse = ", "),
    .groups = "drop"
  )

races <- race_distances %>%
  group_by(race, date, city, state, country, lat, long) %>%
  summarise(
    n_entries = sum(n_runners),
    race_details = paste0(
      "<b>", race_type, " (", n_runners, ")</b><br>",
      runner_names,
      collapse = "<br><br>"
    ),
    .groups = "drop"
  )

leaflet(races) %>%
  addTiles() %>%
  addCircleMarkers(
    lng = ~long,
    lat = ~lat,
    radius = ~5 + 3 * sqrt(n_entries),
    popup = ~paste0(
      "<b>", race, "</b><br>",
      format(date, "%B %d, %Y"), "<br><br>",
      race_details
    ),
    clusterOptions = markerClusterOptions(
      spiderfyOnMaxZoom = TRUE
    )
  )

ui <- page_fillable(
  title = "BDRC Race Dashboard",
  
  leafletOutput("race_map", height = "100%")
)

server <- function(input, output, session) {
  
  output$race_map <- renderLeaflet({
    
    leaflet(races) %>%
      addTiles() %>%
      addCircleMarkers(
        lng = ~long,
        lat = ~lat,
        radius = ~5 + 3 * sqrt(n_entries),
        popup = ~paste0(
          "<b>", race, "</b><br>",
          city, ", ", state, "<br><br>",
          race_details
        ),
        clusterOptions = markerClusterOptions(
          spiderfyOnMaxZoom = TRUE
        )
      )
  })
}

shinyApp(ui, server)