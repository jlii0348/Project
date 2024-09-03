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
  password = "Li13971615433", # replace with your password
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
  
  # Function to handle city selection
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
          "Avg Max Temp: ", round(weather_data$temperature_avg[match(city_name, weather_data$location)], 1), "°C<br>",
          "Avg Rainfall: ", round(weather_data$rainfall_avg[match(city_name, weather_data$location)], 1), "mm<br>"
        ))
      })
      
      # Create the interactive plot with plotly for the selected city
      output$city_plot <- renderPlotly({
        city_data_monthly <- weather_data_monthly[weather_data_monthly$location == city_name, ]
        
        plot_ly(
          data = city_data_monthly,
          x = ~month,
          y = ~temperature_avg,
          type = "scatter",
          mode = "lines+markers",
          line = list(color = "blue"),
          name = city_name
        ) %>%
          layout(
            title = paste("Average Max Temperature for", city_name),
            xaxis = list(title = "Month", tickvals = 1:7, ticktext = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul")),
            yaxis = list(title = "Average Max Temperature (°C)")
          )
      })
      
      # Show the mini window
      shinyjs::show("mini-window")
      
      # Dynamically generate the UI for adding additional cities to compare
      output$comparison_ui <- renderUI({
        tagList(
          selectizeInput("city_compare", "Compare with other cities:", choices = cities$lga_name, multiple = TRUE),
          actionButton("compare", "Compare"),
          # 添加周选择功能的UI元素
          selectInput("week_select", "Select Week:", choices = c("Select a week" = "", 1:31)),
          actionButton("show_weekly_data", "Show Weekly Data")
        )
      })
    }
  }
  
  # Handle the comparison between the selected city and other cities
  observeEvent(input$compare, {
    city_name <- selected_city()  # Get the selected city from the reactive variable
    compare_cities <- input$city_compare
    selected_week <- input$week_select  # 获取用户选择的周数
    
    if (!is.null(city_name) && city_name != "") {
      if (is.null(selected_week) || selected_week == "") {
        # 如果没有选择特定的周，则显示月度数据
        handle_city_comparison_monthly(city_name, compare_cities)
      } else {
        # 如果选择了特定的周，则显示周数据
        handle_city_comparison_weekly(city_name, compare_cities, as.integer(selected_week))
      }
    }
  })
  
  # Function to handle monthly comparison of cities
  handle_city_comparison_monthly <- function(city_name, compare_cities) {
    all_cities <- c(city_name, compare_cities)
    
    # Initialize a fresh plotly object
    plot <- plot_ly()
    
    # Add traces for each city in the comparison
    for (city in all_cities) {
      city_data <- weather_data_monthly[weather_data_monthly$location == city, ]
      
      if (nrow(city_data) > 0) {
        plot <- plot %>%
          add_trace(
            x = city_data$month,
            y = city_data$temperature_avg,
            type = "scatter",
            mode = "lines+markers",
            name = city
          )
      }
    }
    
    # Render the plot
    output$city_plot <- renderPlotly({
      plot %>%
        layout(
          title = "Comparison of Average Max Temperature (Monthly)",
          xaxis = list(title = "Month", tickvals = 1:7, ticktext = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul")),
          yaxis = list(title = "Average Max Temperature (°C)")
        )
    })
  }
  
  # Function to handle weekly comparison of cities
  handle_city_comparison_weekly <- function(city_name, compare_cities, selected_week) {
    all_cities <- c(city_name, compare_cities)
    
    # 定义查询的起始周和结束周
    start_week <- max(1, selected_week - 2)  # 最小为第1周
    end_week <- selected_week + 2
    
    # Initialize a fresh plotly object
    plot <- plot_ly()
    
    # Add traces for each city in the comparison
    for (city in all_cities) {
        # 从数据库中提取从 start_week 到 end_week 的所有周的数据
        weekly_data <- dbGetQuery(db, sprintf("
            SELECT DATE_FORMAT(date, '%%Y-%%u') AS week, AVG(temperature_max) as temperature_avg, AVG(rainfall) as rainfall_avg
            FROM daily_weather
            WHERE location = '%s' AND WEEK(date, 3) BETWEEN %d AND %d
            GROUP BY week
            ORDER BY week
        ", city, start_week, end_week))
        
        if (nrow(weekly_data) > 0) {
            plot <- plot %>%
                add_trace(
                    x = weekly_data$week,
                    y = weekly_data$temperature_avg,
                    type = "scatter",
                    mode = "lines+markers",  # 使用折线图
                    name = city
                )
        }
    }
    
    # Render the plot
    output$city_plot <- renderPlotly({
        plot %>%
            layout(
                title = paste("Comparison of Average Max Temperature from Week", start_week, "to Week", end_week),
                xaxis = list(title = "Week"),
                yaxis = list(title = "Average Max Temperature (°C)")
            )
    })
  }
  
  # Handle the selection of a specific week and update the chart
  observeEvent(input$show_weekly_data, {
    selected_week <- as.integer(input$week_select)
    city_name <- selected_city()  # 从反应性变量中获取选定的城市
    
    if (!is.null(city_name) && !is.null(selected_week) && selected_week != "") {
        # 定义查询的起始周和结束周
        start_week <- max(1, selected_week - 2)  # 最小为第1周
        end_week <- selected_week + 2
        
        # 从数据库中提取选定城市从 start_week 到 end_week 的所有周的数据
        weekly_data <- dbGetQuery(db, sprintf("
            SELECT DATE_FORMAT(date, '%%Y-%%u') AS week, AVG(temperature_max) as temperature_avg, AVG(rainfall) as rainfall_avg
            FROM daily_weather
            WHERE location = '%s' AND WEEK(date, 3) BETWEEN %d AND %d
            GROUP BY week
            ORDER BY week
        ", city_name, start_week, end_week))
        
        # 更新 Plotly 图表以展示选定周的数据
        output$city_plot <- renderPlotly({
            plot_ly(
                data = weekly_data,
                x = ~week,
                y = ~temperature_avg,
                type = "scatter",
                mode = "lines+markers",
                line = list(color = "blue"),
                name = paste("Week", start_week, "to Week", end_week, "of", city_name)
            ) %>%
            layout(
                title = paste("Weekly Weather Data for", city_name, "from Week", start_week, "to Week", end_week),
                xaxis = list(title = "Date"),
                yaxis = list(title = "Average Max Temperature (°C)")
            )
        })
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


