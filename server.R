if (!require(shiny)) install.packages("shiny", repos = "http://cran.us.r-project.org")
if (!require(shinyalert)) install.packages("shinyalert", repos = "http://cran.us.r-project.org")
if (!require(leaflet)) install.packages("leaflet", repos = "http://cran.us.r-project.org")
if (!require(sf)) install.packages("sf", repos = "http://cran.us.r-project.org")
if (!require(later)) install.packages("later", repos = "http://cran.us.r-project.org")
if (!require(DBI)) install.packages("DBI", repos = "http://cran.us.r-project.org")
if (!require(RMySQL)) install.packages("RMySQL", repos = "http://cran.us.r-project.org")
if (!require(base64enc)) install.packages("base64enc", repos = "http://cran.us.r-project.org")

# read GeoJSON file 
cities <- st_read("cities_map.geojson")

# connect to database 
db <- dbConnect(
  RMySQL::MySQL(),
  host = "localhost",
  user = "root",
  password = "FIT3161_3163_Proj08", # replace with Ur passwords
  dbname = "FIT3161_3163_Proj08"
)

# Read daily weather data
weather_data <- dbGetQuery(db, "
  SELECT location, AVG(temperature_max) as temperature_avg, AVG(rainfall) as rainfall_avg 
  FROM daily_weather 
  GROUP BY location
")

# Get weather data for January-July
weather_data_monthly <- dbGetQuery(db, "
  SELECT location, 
         MONTH(date) as month, 
         AVG(temperature_max) as temperature_avg 
  FROM daily_weather 
  WHERE MONTH(date) BETWEEN 1 AND 7
  GROUP BY location, month
")

# Merge weather data and geographic data for cities
weather_data <- merge(weather_data, cities, by.x = "location", by.y = "lga_name")


# Defining Server Logic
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
        label = ~paste(lga_name, "<br>",
                       "Avg Max Temp:", round(weather_data$temperature_avg[match(lga_name, weather_data$location)], 1), "°C<br>",
                       "Avg Rainfall:", round(weather_data$rainfall_avg[match(lga_name, weather_data$location)], 1), "mm"),
        labelOptions = labelOptions(
          style = list("color" = "purple"),
          textsize = "12px",
          direction = "auto"
        ),
        layerId = ~lga_name  # Recognize clicked polygons using layer IDsRecognize clicked polygons using layer IDs
      ) %>%
      setView(lng = 133.7751, lat = -25.2744, zoom = 4.5) %>%
      setMaxBounds(lng1 = 112.9211, lat1 = -43.6346, lng2 = 153.6397, lat2 = -10.6682)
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
      
      # Save the line graph as a temporary file
      temp_plot_file <- tempfile(fileext = ".png")
      png(temp_plot_file, width = 400, height = 300)
      plot(city_data$month, city_data$temperature_avg, type = "b", 
           xlab = "Month", ylab = "Average Max Temperature (°C)", 
           main = paste("Average Max Temperature for", city_name),
           xaxt = "n")
      axis(1, at = 1:7, labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul"))
      dev.off()
      
      # Return to HTML, combining line graphs and city information
      popup_content <- paste0(
        "<strong>", city_name, "</strong><br>",
        "Avg Max Temp: ", round(weather_data$temperature_avg[match(city_name, weather_data$location)], 1), "°C<br>",
        "Avg Rainfall: ", round(weather_data$rainfall_avg[match(city_name, weather_data$location)], 1), "mm<br>",
        "<br><img src='data:image/png;base64,", base64encode(temp_plot_file), "' alt='Temperature Plot'/>"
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
}






