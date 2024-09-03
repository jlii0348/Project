if (!require(shiny)) install.packages("shiny", repos = "http://cran.us.r-project.org")
if (!require(shinyalert)) install.packages("shinyalert", repos = "http://cran.us.r-project.org")
if (!require(leaflet)) install.packages("leaflet", repos = "http://cran.us.r-project.org")
if (!require(sf)) install.packages("sf", repos = "http://cran.us.r-project.org")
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
  # Reactive value to store the selected city
  selected_city <- reactiveVal(NULL)
  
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
        label = ~ paste(
          lga_name, "<br>",
          "Avg Max Temp:", round(weather_data$temperature_avg[match(lga_name, weather_data$location)], 1), "°C<br>",
          "Avg Rainfall:", round(weather_data$rainfall_avg[match(lga_name, weather_data$location)], 1), "mm"
        ),
        labelOptions = labelOptions(
          style = list("color" = "purple"),
          textsize = "12px",
          direction = "auto"
        ),
        layerId = ~lga_name # Recognize clicked polygons using layer IDs
      ) %>%
      setView(lng = 133.7751, lat = -25.2744, zoom = 4.5) %>%
      setMaxBounds(lng1 = 112.9211, lat1 = -43.6346, lng2 = 153.6397, lat2 = -10.6682)
  })
  
  # Handling area click events on the map
  observeEvent(input$map_shape_click, {
    city_name <- input$map_shape_click$id # Get the ID of the city where you clicked
    if (!is.null(city_name) && city_name != "") {
      selected_city(city_name)  # Store the selected city in the reactive variable
      handle_city_selection(city_name)
    }
  })
  
  # Fill the drop-down search box with the name of the city
  observe({
    updateSelectizeInput(session, "city", choices = cities$lga_name, server = TRUE)
  })
  
  # Observe the search button
  observeEvent(input$search, {
    city_name <- input$city
    if (!is.null(city_name) && city_name != "") {
      selected_city(city_name)  # Store the selected city in the reactive variable
      handle_city_selection(city_name)
    }
  })
  
  # Function to generate the title suffix and y-axis label based on data type
  generate_title_and_labels <- function(data_type) {
  title_suffix <- if (data_type == "temperature_max") {
    "Max Temperature"
  } else if (data_type == "temperature_min") {
    "Min Temperature"
  } else {
    "Rainfall"
  }
  
  y_axis_label <- if (data_type == "temperature_max") {
    "Average Max Temperature (°C)"
  } else if (data_type == "temperature_min") {
    "Average Min Temperature (°C)"
  } else {
    "Average Rainfall (mm)"
  }
  
  return(list(title_suffix = title_suffix, y_axis_label = y_axis_label))
}

# Function to render the plotly plot
render_plot <- function(plot, title_prefix, title_suffix, y_axis_label) {
  plot %>%
    layout(
      title = paste(title_prefix, title_suffix),
      xaxis = list(title = "Month", tickvals = 1:7, ticktext = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul")),
      yaxis = list(title = y_axis_label)
    )
}

# Function to handle city selection and update the map
handle_city_selection <- function(city_name) {
  city_data <- cities[cities$lga_name == city_name, ]
  
  if (nrow(city_data) > 0) {
    coords <- st_coordinates(city_data)[1, ]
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
    
    # Update the mini window content
    output$city_info <- renderUI({
      HTML(paste0(
        "<strong>", city_name, "</strong><br>",
        "Average Max Temp: ", round(weather_data$temperature_avg[match(city_name, weather_data$location)], 1), "°C<br>",
        "Averageg Rainfall: ", round(weather_data$rainfall_avg[match(city_name, weather_data$location)], 1), "mm<br>"
      ))
    })

    output$data_type_line <- renderUI({
      selectInput("data_type_line", "Select Data Type:", 
                  choices = c("Average Temperature Max" = "temperature_max", 
                          "Average Temperature Min" = "temperature_min", 
                          "Average Rainfall" = "rainfall" ), 
                  selected = "Average Temperature Max")
    }) 

    output$data_frequency <- renderUI({
      selectInput("data_frequency", "Data Frequency:", 
                  choices = c("Daily" = "daily", 
                          "Monthly" = "monthly", 
                          "Yearly" = "yearly" ), 
                  selected = "monthly")
    }) 

    observeEvent(input$data_type_line, {
      city_name <- selected_city()  # Get the selected city from the reactive variable
      compare_cities <- input$city_compare
      if (!is.null(city_name) && city_name != "") {
        handle_city_comparison(city_name, compare_cities)
      }
    })

    # Show the mini window
    shinyjs::show("mini-window")
    
    # Dynamically generate the UI for adding additional cities to compare
    output$comparison_ui <- renderUI({
      tagList(
        selectizeInput("city_compare",
          "Compare with other cities:", 
          choices = cities$lga_name, 
          multiple = TRUE, 
          selected = NULL, 
          options = list(
            placeholder = 'Select cities to compare',
            plugins = list('remove_button')  # Enables the small cross to remove cities
          ))
      )
    })
  }
  
}

index_graph <- reactiveVal(0)
initial_width <- reactiveVal(NULL)
plot_width <- reactiveVal(NULL)

# Observe initial width and plot width updates
observeEvent(input$initialWidth, {
  initial_width(input$initialWidth)
})

observeEvent(input$plotWidth, {
  plot_width(input$plotWidth)
})

# Function to handle the comparison between cities
handle_city_comparison <- function(city_name, compare_cities) {
  # Capture the initial width and plot width on the first run
  if (index_graph() == 0) {
    shinyjs::runjs('
      var initialWidth = $("#mini-window").width();  // Get the initial width of the pop-up window
      var plotWidth = $("#city_plot").width();  // Get the initial width of the plot
      Shiny.setInputValue("plotWidth", plotWidth);
      Shiny.setInputValue("initialWidth", initialWidth);  // Pass the initial width back to Shiny
    ')
    index_graph(1)  # Set index_graph to 1 after the first initialization
  }

  # Determine which cities to include in the plot
  if (is.null(compare_cities) || length(compare_cities) == 0) {
    all_cities <- city_name
    title_prefix <- "Average"
    # Revert to initial size if no comparison
    shinyjs::runjs(sprintf('
      $("#mini-window").css("width", "500px");  // Set the pop-up window to its initial size
      $("#city_plot").css("width", "450px");  // Set the plot width to its initial size
    ', initial_width(), plot_width()))
    index_graph(1)  # Reset the index for future expansions

  } else if (length(compare_cities) == 1 && index_graph() == 1) {
    all_cities <- unique(c(city_name, compare_cities))
    title_prefix <- "Comparison of"
    # Expand the pop-up window when there is a comparison
    shinyjs::runjs('
      $("#mini-window").css("width", "650px")
      $("#city_plot").css("width", "600px")
    ')
    index_graph(2)  # Set index to indicate that the pop-up has been expanded
  } else {
    all_cities <- unique(c(city_name, compare_cities))
    title_prefix <- "Comparison of"
  }

  # Initialize a fresh plotly object
  plot <- plot_ly()
  
  # Add traces for each city in the comparison
  for (city in all_cities) {
    query_data <- sprintf("
      SELECT location,
      MONTH(date) as month,
      AVG(%s) as data_avg
      FROM daily_weather
      WHERE location = '%s' AND MONTH(date) BETWEEN 1 AND 7
      GROUP BY location, month", input$data_type_line, city)
      
    city_data <- dbGetQuery(db, query_data)
    
    if (nrow(city_data) > 0) {
      plot <- plot %>%
        add_trace(
          x = city_data$month,
          y = city_data$data_avg,
          type = "scatter",
          mode = "lines+markers",
          name = city
        )
    }
  }
  
  # Get title suffix and y-axis label
  labels <- generate_title_and_labels(input$data_type_line)
  
  # Render the plot
  output$city_plot <- renderPlotly({
    render_plot(plot, title_prefix, labels$title_suffix, labels$y_axis_label)
  })
  
  shinyjs::runjs(' $("#mini-window").css("width", $("#mini-window").prop("scrollWidth") + "100 px"); ')
}

observe({
  city_name <- selected_city()  # Get the selected city from the reactive variable
  compare_cities <- input$city_compare
  
  if (!is.null(city_name) && !is.null(input$data_type_line)) {
    handle_city_comparison(city_name, compare_cities)
  }
})
  
  # Handle close button click
  observeEvent(input$`close-window`, {
    shinyjs::hide("mini-window")
    # Clear the highlighted city on the map
    leafletProxy("map", session = session) %>%
      clearGroup("highlighted_city")
  })
}
