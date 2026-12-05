library(tidyverse)
library(shiny)
library(leaflet)
library(readxl)
library(bslib)

runners <- read_excel("data/rundata2026.xlsx") %>%
  mutate(
    across(
      c(name, race, race_type, venue, city),
      ~ str_replace_all(.x, "_", " ")
    )
  )
  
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


ui <- page_sidebar(
  title = "BDRC Race Dashboard",
  fillable_mobile = TRUE,
  
  theme = bs_theme(
    bg = "#111111",
    fg = "#FFFFFF",
    primary = "#FFC512"
  ),
  
  sidebar = sidebar(
    title = "BDRC By The Numbers",
    open = "closed",
    width = 300,
    
    h5("Races"),
    h2(nrow(races)),
    
    h5("Runners"),
    h2(n_distinct(runners$name)),
    
    h5("Countries"),
    h2(n_distinct(runners$country)),
    
    h5("Total Miles Raced"),
    h2(round(sum(runners$distance_mi, na.rm = TRUE)))
  ),
  
  tags$style(HTML("
                  .bdrc-map{
                  position: relative;
                  height: 100%;
                  }
                  
                  .bdrc-logo {
                  position: absolute;
                  top: 20px;
                  left: 50%;
                  transform: translateX(-50%);
                  z-index: 1000;
                  pointer-events: none;
                  }
                  ")),
  
  div(class = "bdrc-map",
  
  tags$img(
    src = "bdrc_flower_back.png",
    class = "bdrc-logo",
    width = "150px"
  ),
  leafletOutput("race_map", height = "100%")
)
)

server <- function(input, output, session) {
  
  output$race_map <- renderLeaflet({
    
    leaflet(race_locations) %>%
      addTiles(
        urlTemplate = paste0(
          "https://basemaps.cartocdn.com/rastertiles/light_all/{z}/{x}/{y}.png?key=", Sys.getenv("CARTO_API_KEY")
        ),
        attribution = "&copy; OpenStreetMap contributors & copy; CARTO"
      ) %>%
      addCircleMarkers(
        lng = ~long,
        lat = ~lat,
        radius = ~6 + 2 * sqrt(n_entries),
        color = "#111111",
        fillColor = "#FFC512",
        fillOpacity = 0.95,
        weight = 2,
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