if (!require(shiny)) install.packages("shiny", repos = "http://cran.us.r-project.org")
if (!require(shinyalert)) install.packages("shinyalert", repos = "http://cran.us.r-project.org")
if (!require(leaflet)) install.packages("leaflet", repos = "http://cran.us.r-project.org")
if (!require(sf)) install.packages("sf", repos = "http://cran.us.r-project.org")

cities <- st_read("cities_map.geojson")

# Define server logic
server <- function(input, output, session) {
  # Show welcome alert
  shinyalert(
    title = "Welcome to Australian Weather Visualisation!",
    text = "Utilise our interactive tool to investigate the dynamics of Australia's climates.<br>
    Using datasets from the Australia Bureau of Meteorology.<br>
    You will be able to compare rainfall and temperature in different Australian cities across multiple years.<br>
    <br>  Enjoy!", 
    closeOnEsc = FALSE,
    closeOnClickOutside = TRUE,
    html = TRUE,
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
      dragging = TRUE, zoomControl = TRUE, minZoom = 4, maxZoom = 15, 
      zoomSnap = 0.5, zoomDelta = 0.5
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
        label = ~lga_name,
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
      lng <- as.numeric(coords["X"])
      lat <- as.numeric(coords["Y"])
    
      leafletProxy("map") %>% 
        clearShapes() %>%  # Clear any existing polygons or shapes
        flyTo(lng = lng, lat = lat, zoom = 10) %>%
        addPolygons(
          data = city_data,
          color = "lightblue",  # Highlight color
          weight = 3,        # Border thickness
          opacity = 1,
          fillOpacity = 0.5,  # Fill opacity for the polygon
          highlightOptions = highlightOptions(
            color = "white", weight = 3,
            bringToFront = TRUE
          ),
          label = ~lga_name,
          labelOptions = labelOptions(
            style = list("color" = "purple"),
            textsize = "12px",
            direction = "auto"
          )
        )
    } else {
      shinyalert("City not found", "Please select a valid city from the dropdown.", type = "error")
    }
  })
}

shinyApp(ui = ui, server = server)
