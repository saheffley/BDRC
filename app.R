library(tidyverse)
library(shiny)
library(leaflet)
library(readxl)
library(bslib)

runners <- read_excel("data/rundata2026.xlsx")
  
race_distances <- runners %>%
  group_by(race, date, race_type, distance_km, distance_mi, city, state, country, lat, long, venue) %>%
  summarise(
    n_runners = n_distinct(name),
    runner_names = paste(sort(unique(name)), collapse = "<br>"),
    .groups = "drop"
  )

races <- race_distances %>%
  group_by(race, date, city, state, country, lat, long, venue) %>%
  summarise(
    n_entries = sum(n_runners),
    race_details = paste0(
      "<b>", race_type, " (", n_runners, ")</b><br>",
      runner_names,
      collapse = "<br><br>"
    ),
    .groups = "drop"
  )

race_locations <- races %>%
  arrange(date) %>%
  group_by(lat, long, city, state, country, venue) %>%
  summarise(
    n_races = n(),
    n_entries = sum(n_entries),
    location_details = paste0(
      "<b>", race, "</b><br>",
      format(date, "%B %d, %Y"), "<br>",
      race_details,
      collapse = "<hr>"
    ),
    .groups = "drop"
  )


ui <- page_fillable(
  title = "BDRC Race Dashboard",
  
  leafletOutput("race_map", height = "100%")
)

server <- function(input, output, session) {
  
  output$race_map <- renderLeaflet({
    
    leaflet(race_locations) %>%
      addTiles() %>%
      addCircleMarkers(
        lng = ~long,
        lat = ~lat,
        radius = ~5 + 3 * sqrt(n_entries),
        popup = ~paste0(
          "<b>",
          ifelse(is.na(venue), "", paste0(venue, "<br>")),
          city, ", ", state, "</b><br>",
          n_races, ifelse(n_races == 1, " race", "races"),
          "<hr>",
          location_details
        ),
        popupOptions = popupOptions(
          maxHeight = 300,
          maxWidth = 300
        )
      )
  })
}

shinyApp(ui, server)