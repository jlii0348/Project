if (!require(shiny)) install.packages("shiny", repos = "http://cran.us.r-project.org")
if (!require(shinyalert)) install.packages("shinyalert", repos = "http://cran.us.r-project.org")
if (!require(leaflet)) install.packages("leaflet", repos = "http://cran.us.r-project.org")
if (!require(sf)) install.packages("sf", repos = "http://cran.us.r-project.org")
if (!require(DBI)) install.packages("DBI", repos = "http://cran.us.r-project.org")
if (!require(RMySQL)) install.packages("RMySQL", repos = "http://cran.us.r-project.org")

# read geojson
cities <- st_read("cities_map.geojson")

# connect database
db <- dbConnect(
  RMySQL::MySQL(),
  host = "localhost",
  user = "root",
  password = "Li13971615433", #enter your password
  dbname = "fit3161_3163_proj08"
)

# read weather data from databse 
weather_data <- dbGetQuery(db, "SELECT location, AVG(temperature_max) as temperature_avg, AVG(rainfall) as rainfall_avg FROM daily_weather GROUP BY location")

#Add geographic information for each city
weather_data <- merge(weather_data, cities, by.x = "location", by.y = "lga_name")

# server logic
server <- function(input, output, session) {
  # Show welcome alert
  shinyalert(
    title = "Welcome to Australian Weather Visualisation!",
    text = "Utilise our interactive tool to investigate the dynamics of Australia's climates.\nUsing datasets from the Australia Bureau of Meteorology.\nYou will be able to compare rainfall and temperature in different Australian cities across multiple years.\n\nEnjoy!", 
    closeOnEsc = FALSE,
    closeOnClickOutside = TRUE,
    html = FALSE,
    showConfirmButton = TRUE,
    confirmButtonText = "Go Explore!",
    confirmButtonCol = "#3085d6",
    timer = 0,
    animation = TRUE,
    size = "m"
  )

  # Render the leaflet map
  output$map <- renderLeaflet({
    leaflet(cities, options = leafletOptions(
      dragging = TRUE, zoomControl = TRUE, minZoom = 4, maxZoom = 6
    )) %>%
      addTiles() %>%
      addPolygons(
        data = cities,
        color = "lightblue",
        weight = 1,
        opacity = 1,
        fillOpacity = 0.5,
        highlightOptions = highlightOptions(
          color = "white", weight = 2,
          bringToFront = TRUE
        ),
        label = ~paste(lga_name, "\n",
                       "Avg Max Temp:", round(weather_data$temperature_avg[match(lga_name, weather_data$location)], 1), "°C\n",
                       "Avg Rainfall:", round(weather_data$rainfall_avg[match(lga_name, weather_data$location)], 1), "mm"),
        labelOptions = labelOptions(
          style = list("color" = "purple"),
          textsize = "12px",
          direction = "auto"
        )
      ) %>%
      setView(lng = 133.7751, lat = -25.2744, zoom = 4) %>%
      setMaxBounds(lng1 = 112.9211, lat1 = -43.6346, lng2 = 153.6397, lat2 = -10.6682)
  })
  
  # Update city choices for selectizeInput
  updateSelectizeInput(session, 'city', choices = cities$lga_name, server = TRUE)
  
  # Observe the search button
  observeEvent(input$search, {
    city <- input$city
    city_data <- cities[cities$lga_name == city, ]
    
    if (nrow(city_data) > 0) {
      coords <- st_coordinates(city_data)[1, ]
      lng <- coords["X"]
      lat <- coords["Y"]
      leafletProxy("map") %>% 
        clearMarkers() %>%
        setView(lng = lng, lat = lat, zoom = 10) %>%
        addMarkers(lng = lng, lat = lat, popup = city)
    } else {
      shinyalert("City not found", "Please select a valid city from the dropdown.", type = "error")
    }
  })
}


shinyApp(ui = ui, server = server)
