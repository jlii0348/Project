if (!require(shiny)) install.packages("shiny", repos = "http://cran.us.r-project.org")
if (!require(shinyalert)) install.packages("shinyalert", repos = "http://cran.us.r-project.org")
if (!require(leaflet)) install.packages("leaflet", repos = "http://cran.us.r-project.org")
if (!require(sf)) install.packages("sf", repos = "http://cran.us.r-project.org")
if (!require(later)) install.packages("later", repos = "http://cran.us.r-project.org")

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
        ),
        layerId = ~lga_name  # Set layerId to use for identifying the clicked polygon
      ) %>%
      setView(lng = 133.7751, lat = -25.2744, zoom = 4) %>%
      setMaxBounds(lng1 = 112.9211, lat1 = -43.6346, lng2 = 153.6397, lat2 = -10.6682)
  })
  
  # Populate the dropdown search bar with city names
  observe({
    updateSelectizeInput(session, 'city', choices = cities$lga_name, server = TRUE)
  })
  
  # Common function to handle centering, highlighting, and popup display
  handle_city_selection <- function(city_name) {
    city_data <- cities[cities$lga_name == city_name, ]
    
    if (nrow(city_data) > 0) {
      coords <- st_coordinates(city_data)[1, ]
      lng <- as.numeric(coords["X"])
      lat <- as.numeric(coords["Y"])
      
      leafletProxy("map", session = session) %>% 
        clearPopups() %>%
        clearGroup("highlighted_city") %>%  # Clear the previous highlight before adding new one
        flyTo(lng = lng, lat = lat, zoom = 8, 
              options = list(duration = 1)) %>%
        addPolygons(
          data = city_data,
          color = "darkblue",  # Highlight color
          weight = 2,          # Border thickness
          opacity = 1,
          fillOpacity = 0.5,   # Fill opacity for the polygon
          highlightOptions = highlightOptions(
            color = "white", weight = 3,
            bringToFront = TRUE
          ),
          label = ~lga_name,
          labelOptions = labelOptions(
            style = list("color" = "purple"),
            textsize = "12px",
            direction = "auto"
          ),
          group = "highlighted_city"  # Assign to a specific group
        )
      
      # Delay the popup display by 1 second using later
      later::later(function() {
        leafletProxy("map", session = session) %>%
          addPopups(
            lng = lng, lat = lat,  # Position at the centroid of the city
            popup = paste("<strong>", city_name, "</strong><br>",
                          "Climate plots will be shown here.",
                          "<br><br><img src='https://via.placeholder.com/150' alt='Climate Plot Placeholder'/>"),
            options = popupOptions(closeButton = TRUE)
          )
      }, delay = 1)  # 1-second delay
    } else {
      shinyalert("City not found", "Please select a valid city from the dropdown.", type = "error")
    }
  }
  
  # Handle clicking on a polygon
  observeEvent(input$map_shape_click, {
    city_name <- input$map_shape_click$id  # Get the ID of the clicked city (which corresponds to lga_name)
    if (!is.null(city_name) && city_name != "") {
      handle_city_selection(city_name)
    }
  })
  
  # Observe the search button
  observeEvent(input$search, {
    city_name <- input$city
    if (!is.null(city_name) && city_name != "") {
      handle_city_selection(city_name)
    }
  })
  
  # Remove highlight when popup is closed
  observeEvent(input$map_popup_close, {
    leafletProxy("map", session = session) %>% 
      clearGroup("highlighted_city")  # Clear the highlighted city when popup closes
  })
}


shinyApp(ui = ui, server = server)
