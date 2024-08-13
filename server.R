if (!require(shiny)) install.packages("shiny", repos = "http://cran.us.r-project.org")
if (!require(shinyalert)) install.packages("shinyalert", repos = "http://cran.us.r-project.org")
if (!require(leaflet)) install.packages("leaflet", repos = "http://cran.us.r-project.org")
if (!require(sf)) install.packages("sf", repos = "http://cran.us.r-project.org")
if (!require(later)) install.packages("later", repos = "http://cran.us.r-project.org")
if (!require(DBI)) install.packages("DBI", repos = "http://cran.us.r-project.org")
if (!require(RMySQL)) install.packages("RMySQL", repos = "http://cran.us.r-project.org")
if (!require(base64enc)) install.packages("base64enc", repos = "http://cran.us.r-project.org")

source("plot.R")
# read GeoJSON file 
cities <- st_read("cities_map.geojson")

# connect to database 
db <- dbConnect(
  RMySQL::MySQL(),
  host = "localhost",
  user = "root",
  password = "Cilongokfam221298!", # replace with Ur passwords
  dbname = "FIT3161_3163_Proj08"
)

# Read daily weather data
weather_data <- dbGetQuery(db, "
  SELECT location, AVG(temperature_max) as temperaturemax_avg, 
  AVG(temperature_min) as temperaturemin_avg, AVG(rainfall) as rainfall_avg 
  FROM daily_weather 
  GROUP BY location
")

weather_data_monthly <- dbGetQuery(db, "
  SELECT location, MONTH(date) as month, AVG(temperature_max) as temperaturemax_avg, 
  AVG(temperature_min) as temperaturemin_avg, AVG(rainfall) as rainfall_avg
  FROM daily_weather 
  WHERE MONTH(date) BETWEEN 1 AND 7
  GROUP BY location, month
")

# Merge weather data and geographic data for cities
weather_data <- merge(weather_data, cities, by.x = "location", by.y = "lga_name")


# Define Server Logic
server <- function(input, output, session) {
  # Show welcome popup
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
  
  # Rendering of the Leaflet map
  output$map <- renderLeaflet({
    leaflet(cities, options = leafletOptions(
      dragging = TRUE, zoomControl = TRUE, minZoom = 4.5, maxZoom = 15, 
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
        label = ~paste( lga_name, 
        "<br> Avg Max Temp: ", round(weather_data$temperaturemax_avg[match(lga_name, weather_data$location)], 1), 
        "°C <br> Avg Min Temp:", round(weather_data$temperaturemin_avg[match(lga_name, weather_data$location)], 1),
        "°C <br> Avg Rainfall: ", round(weather_data$rainfall_avg[match(lga_name, weather_data$location)], 1), "mm"
        ),
         labelOptions = labelOptions(
          style = list("color" = "purple"),
          textsize = "12px",
          direction = "auto"
        ),
        layerId = ~lga_name
      ) %>%
      setView(lng = 133.7751, lat = -25.2744, zoom = 4) %>%
      setMaxBounds(lng1 = 112.9211, lat1 = -43.6346, lng2 = 153.6397, lat2 = -10.6682)
  })
  
  # Reactive expression to filter data based on date and type
  filtered_data <- reactive({
    req(input$date_min, input$date_max, input$data_type)
    
    # Filter weather data based on selected date range
    filtered_data <- weather_data_monthly %>%
      filter(month >= as.numeric(format(input$date_min, "%m")) & 
             month <= as.numeric(format(input$date_max, "%m")))
    
    if (input$data_type == "Avg Temperature Max") {
      filtered_data <- filtered_data %>%
        select(location, month, temperaturemax_avg) %>%
        rename(value = temperaturemax_avg)
    } else if (input$data_type == " Avg Temperature Min") {
      filtered_data <- filtered_data %>%
        select(location, month, temperaturemin_avg) %>%
        rename(value = temperaturemin_avg)
    } else {
      filtered_data <- filtered_data %>%
        select(location, month, rainfall_avg) %>%
        rename(value = rainfall_avg)
    }
    
    filtered_data
  })
  
  # Handling area click events on the map
  observeEvent(input$map_shape_click, {
    city_name <- input$map_shape_click$id  # Get the ID of the city where you clicked
    if (!is.null(city_name) && city_name != "") {
      handle_city_selection(city_name)
    }
  })
  
  # Fill the drop-down search box with the name of the city
  observe({
    updateSelectizeInput(session, 'city', choices = cities$lga_name, server = TRUE)
  })
  
  # Define functions to handle city selection
  handle_city_selection <- function(city_name) {
    city_data <- cities[cities$lga_name == city_name, ]
    
    if (nrow(city_data) > 0) {
      # Calculate the centroid of the selected city polygon
      city_centroid <- st_centroid(city_data)
      
      # Extract the coordinates of the centroid
      coords <- st_coordinates(city_centroid)[1, ]
      lng <- as.numeric(coords["X"])
      lat <- as.numeric(coords["Y"])
      
      leafletProxy("map", session = session) %>% 
        clearGroup("highlighted_city") %>%  # Clear previous highlighting
        flyTo(lng = lng, lat = lat, zoom = 8, 
              options = list(duration = 1)) %>%
        addPolygons(
          data = city_data,
          color = "darkblue",  # high brightness color
          weight = 2,          # Bezel Thickness
          opacity = 1,
          fillOpacity = 0.5,   # Polygon fill opacity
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
          group = "highlighted_city"  # Assignment to specific groups
        )
      # Plotting line graphs and displaying them in conjunction with information
      city_data <- weather_data_monthly[weather_data_monthly$location == city_name, ]
      
      temp_plot_file <- generate_line_plot(city_data, city_name)
      
      # Return to HTML, combining line graphs and city information
      popup_content <- paste0(
        "<strong>", city_name, "</strong><br>",
        "Avg Max Temp: ", round(weather_data$temperaturemax_avg[match(city_name, weather_data$location)], 1), "°C<br>",
        "Avg Min Temp: ", round(weather_data$temperaturemin_avg[match(city_name, weather_data$location)], 1), "°C<br>",
        "Avg Rainfall: ", round(weather_data$rainfall_avg[match(city_name, weather_data$location)], 1), "mm <br>",
        "<br> <img src='data:image/png;base64,", base64encode(temp_plot_file), "' alt='Temperature Plot'/>"
      )
      
      # Display popup boxes with line graphs and information 
      # after 1 second of selecting city (for smoothness)
      later::later(function() {
        leafletProxy("map", session = session) %>%
          clearPopups() %>%
          addPopups(
            lng = lng, 
            lat = lat,
            popup = popup_content,
            options = popupOptions(closeButton = TRUE)
          )
      }, delay = 1)  # 1-second delay
    } else {
      shinyalert("City not found", "Please select a valid city from the dropdown.", type = "error")
    }
  }
  
  # Observe the search button
  observeEvent(input$search, {
    city_name <- input$city
    if (!is.null(city_name) && city_name != "") {
      handle_city_selection(city_name)
    }
  })
  
  # Remove highlighting when popup window is closed
  observeEvent(input$map_popup_close, {
    leafletProxy("map", session = session) %>% 
      clearGroup("highlighted_city")  # Clear highlighting when popup closes
  })
  
  # Observe the heatmap-show button
  observeEvent(input$heatmap_show, {
    # Remove any existing heatmaps
    leafletProxy("map", session = session) %>%
      clearGroup("heatmap")
    
    # Prepare data for the heatmap
    heatmap_data <- filtered_data()
    if (nrow(heatmap_data) > 0) {
      # Add heatmap layer
      leafletProxy("map", session = session) %>%
        addHeatmap(
          data = heatmap_data,
          lng = ~longitude,  # Adjust these to match your data
          lat = ~latitude,   # Adjust these to match your data
          intensity = ~value, # Intensity of heatmap
          radius = 15,       # Radius of heatmap circles
          blur = 20,         # Blur of heatmap circles
          max = 0.5,         # Max intensity
          group = "heatmap"  # Group for clearing
        )
    } else {
      shinyalert("No data available", "No data available for the selected criteria.", type = "info")
    }
  })
}




