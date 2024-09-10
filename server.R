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
  password = "FIT3161_3163_Proj08", # replace with your password
  dbname = "FIT3161_3163_Proj08"
)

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
        label = ~ paste(lga_name),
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

  get_max_date <- function(city_name) {
    max_year_query <- sprintf("
      SELECT MAX(YEAR(date)) as max_year
      FROM daily_weather
      WHERE location = '%s'", city_name)

    max_year <- dbGetQuery(db, max_year_query)$max_year 

    # Query to get the max month
    max_month_query <- sprintf("
      SELECT MAX(MONTH(date)) as max_month
      FROM daily_weather
      WHERE YEAR(date) = '%s'", max_year)
  
    max_month <- dbGetQuery(db, max_month_query)$max_month  # Extract the max_month value

    # Query to get the max date within that month
    max_date_query <- sprintf("
      SELECT MAX(DAY(date)) as max_date
      FROM daily_weather
      WHERE YEAR(date) = '%s' AND MONTH(date) = '%s'", max_year, max_month)

    max_date <- dbGetQuery(db, max_date_query)$max_date  # Extract the max_date value

    # Return the result as a named list
    return(list(year= max_year, month = max_month, day = max_date))
  }

  get_latest_city_data <- function(city_name) {
    max_year <- get_max_date(city_name)$year
    max_month <- get_max_date(city_name)$month
    max_date <- get_max_date(city_name)$day
  
    # Now filter the weather_data for this city and the latest date
    latest_data_query <- sprintf("
      SELECT temperature_max, temperature_min, rainfall
      FROM daily_weather
      WHERE location = '%s'
      AND YEAR(date) = '%s'
      AND MONTH(date) = '%s'
      AND DAY(date) = '%s'", city_name, max_year, max_month, max_date)
  
    latest_data <- dbGetQuery(db, latest_data_query)
  
    return (list(data = latest_data, year = max_year, month = max_month, day = max_date))
  }

  # Get the available years 
  get_year_range_for_city <- function(city_name) {
    query <- sprintf("
      SELECT MIN(YEAR(date)) as min_year, MAX(YEAR(date)) as max_year
      FROM daily_weather
      WHERE location = '%s'", city_name)
    
    year_data <- dbGetQuery(db, query)
    return(year_data)
  }

  # Utility function to get the number of days in a month based on month and year
  get_days_in_month <- function(month, year) {
    month_num <- match(month, month.name)  # Convert month name to month number
    days_in_month <- ifelse(month_num %in% c(1, 3, 5, 7, 8, 10, 12), 31,
                    ifelse(month_num %in% c(4, 6, 9, 11), 30,
                    ifelse((year %% 4 == 0 & year %% 100 != 0) | (year %% 400 == 0), 29, 28)))
    return  (1:days_in_month)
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
        flyTo(lng = lng, lat = lat, zoom = 5, 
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

      year_range <- get_year_range_for_city(city_name)
      # Extract the min and max year from the range
      min_year <- year_range$min_year
      max_year <- year_range$max_year

      # Get the max month and day for the maximum year
      latest_data <- get_latest_city_data(city_name)$data
      max_month <- get_latest_city_data(city_name)$month
      max_date <- get_latest_city_data(city_name)$day

      output$mini_window_controls <- renderUI({
  div(
    style = "display: flex; gap: 10px; align-items: center;",
    
    # Data Type box at left side 
    selectInput("data_type_line", "Data Type:", 
                choices = c("Avg Temperature Max" = "temperature_max", 
                            "Avg Temperature Min" = "temperature_min", 
                            "Avg Rainfall" = "rainfall",
                            "Scatter Plot: Avg Temp vs Rainfall" = "scatter_plot"), 
                selected = "temperature_max"),
    
    # Toggle Scatter Plot at right side 和Data Frequency drop down box 
    div(
      style = "display: flex; flex-direction: column; align-items: flex-start;",
      
      # Toggle Scatter Plot above Data Frequency
      actionButton("toggle_scatter", "Toggle Scatter Plot", class = "btn-primary"),
      
      # Data Frequency drop down box 
      selectInput("data_frequency", "Data Frequency:", 
                  choices = c("Daily" = "daily", "Monthly" = "monthly", "Yearly" = "yearly"), 
                  selected = "monthly")
    )
  )
})

      output$date_filter_ui <- renderUI({
        req(input$data_frequency)
        city_name <- selected_city()
        if (input$data_frequency == "daily") {
          # Show 6 dropdowns (year, month, day for start and end)
          tagList(
            div(style = "display: flex; gap: 10px;",
              selectInput("start_year", "Start Year", choices = min_year:max_year, selected = max_year),
              selectInput("start_month", "Start Month", choices = month.name[1:max_month], selected = month.name[1]),
              selectInput("start_day", "Start Day", choices = get_days_in_month("January", min_year), selected = 1)
            ),
            div(style = "display: flex; gap: 10px;",
              selectInput("end_year", "End Year", choices = min_year:max_year, selected = max_year),
              selectInput("end_month", "End Month", choices = month.name[1:max_month], selected = month.name[max_month]),
              selectInput("end_day", "End Day", choices = get_days_in_month("January", min_year), selected = 31)
            )
          )
        } else if (input$data_frequency == "monthly") {
          # Show 4 dropdowns (year and month for start and end)
          tagList(
            div(style = "display: flex; gap: 10px;",
              selectInput("start_year", "Start Year", choices = min_year:max_year, selected = max_year),
              selectInput("start_month", "Start Month", choices = month.name[1:max_month], selected = month.name[1])
            ),
            div(style = "display: flex; gap: 10px;",
              selectInput("end_year", "End Year", choices = min_year:max_year, selected = max_year),
              selectInput("end_month", "End Month", choices = month.name[1:max_month], selected = month.name[max_month])
            )
          )
        } else if (input$data_frequency == "yearly") {
          # Show 2 dropdowns (year for start and end)
          tagList(
            div(style = "display: flex; gap: 10px;",
              selectInput("start_year", "Start Year", choices = min_year:max_year, selected = max_year),
              selectInput("end_year", "End Year", choices = min_year:max_year, selected = max_year)
            )
          )
        }
      })

      observeEvent(input$data_type_line, {
        city_name <- selected_city()  # Get the selected city from the reactive variable
        compare_cities <- input$city_compare
        if (!is.null(city_name) && city_name != "") {
          handle_city_comparison(city_name, compare_cities)
        }
      })

      observeEvent(input$data_frequency, {
        city_name <- selected_city()  # Get the selected city from the reactive variable
        compare_cities <- input$city_compare
        if (!is.null(city_name) && city_name != "") {
          handle_city_comparison(city_name, compare_cities)
        }
      })

      observeEvent(input$start_month, {
        city_name <- selected_city()  # Get the selected city from the reactive variable
        compare_cities <- input$city_compare
        req(input$start_month)
        days_in_month <- get_days_in_month(input$start_month, as.numeric(input$start_year))
        updateSelectInput(session, "start_day", choices = days_in_month, selected = min(days_in_month))
        handle_city_comparison(city_name, compare_cities)
      })

      observeEvent(input$start_year, {
        city_name <- selected_city()  # Get the selected city from the reactive variable
        compare_cities <- input$city_compare
        req(input$start_year)
        days_in_month <- get_days_in_month(input$start_month, as.numeric(input$start_year))
        updateSelectInput(session, "start_day", choices = days_in_month, selected = min(days_in_month))
        handle_city_comparison(city_name, compare_cities)
      })

      observeEvent(input$end_month, {
        city_name <- selected_city()  # Get the selected city from the reactive variable
        compare_cities <- input$city_compare
        req(input$end_year)  # Ensure end_year is available
        days_in_month <- get_days_in_month(input$end_month, as.numeric(input$end_year))
        updateSelectInput(session, "end_day", choices = days_in_month, selected = min(days_in_month))
        handle_city_comparison(city_name, compare_cities)
      })

      observeEvent(input$end_year, {
        city_name <- selected_city()  # Get the selected city from the reactive variable
        compare_cities <- input$city_compare
        req(input$end_month)  # Ensure end_month is available
        days_in_month <- get_days_in_month(input$end_month, as.numeric(input$end_year))
        updateSelectInput(session, "end_day", choices = days_in_month, selected = min(days_in_month))
        handle_city_comparison(city_name, compare_cities)
      })


      observeEvent(input$toggle_scatter, {
  #  if not scatter plot，then switch scatter plot
  if (input$data_type_line != "scatter_plot") {
    updateSelectInput(session, "data_type_line", selected = "scatter_plot")
  } else {
    # if it is scatter plot，
    updateSelectInput(session, "data_type_line", selected = "temperature_max")
  }
})

      shinyjs::show("mini-window")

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

  observeEvent(input$initialWidth, {
    initial_width(input$initialWidth)
  })

  observeEvent(input$plotWidth, {
    plot_width(input$plotWidth)
  })

  generate_title_and_labels <- function(data_type) {
    title_suffix <- if (data_type == "temperature_max") {
      "Max Temperature"
    } else if (data_type == "temperature_min") {
      "Min Temperature"
    } else if (data_type == "scatter_plot") {
      "Scatter Plot: Avg Temp vs Rainfall"
    } else {
      "Rainfall"
    }

    y_axis_label <- if (data_type == "temperature_max") {
      "Average Max Temperature (°C)"
    } else if (data_type == "temperature_min") {
      "Average Min Temperature (°C)"
    } else if (data_type == "scatter_plot") {
      "Avg Rainfall (mm)"
    } else {
      "Average Rainfall (mm)"
    }

    return(list(title_suffix = title_suffix, y_axis_label = y_axis_label))
  }

  render_plot <- function(plot, title_prefix, title_suffix, y_axis_label, frequency, start_date, end_date) {
    req(input$data_frequency)
  
    if (is.null(start_date) || is.null(end_date)) {
      stop("Start date or end date is missing")
    }

    start_date <- as.Date(start_date)
    end_date <- as.Date(end_date)
  
    if (frequency == "daily") {
      dates_seq <- seq(start_date, end_date, by = "day")
      x_axis_title <- "Date"
      tickvals <- dates_seq
      ticktext <- format(dates_seq, "%d-%b")
    } else if (frequency == "monthly") {
      dates_seq <- seq(start_date, end_date, by = "month")
      x_axis_title <- "Month"
      tickvals <- dates_seq
      ticktext <- month.name[as.numeric(format(dates_seq, "%m"))]
    } else if (frequency == "yearly") {
      start_year <- as.numeric(format(start_date, "%Y"))
      end_year <- as.numeric(format(end_date, "%Y"))
      years_seq <- seq(start_year, end_year, by = 1)
      x_axis_title <- "Year"
      tickvals <- years_seq
      ticktext <- years_seq
    } else {
      stop("Invalid frequency provided")
    }
  
    plot %>%
      layout(
        title = paste(title_prefix, title_suffix),
        xaxis = list(
          title = x_axis_title,
          tickvals = tickvals,
          ticktext = ticktext, 
          tickangle = -45,
          dtick = 1
        ),
        yaxis = list(title = y_axis_label)
      )
  }

  handle_city_comparison <- function(city_name, compare_cities) {
    if (index_graph() == 0) {
      shinyjs::runjs('
        var initialWidth = $("#mini-window").width();  // Get the initial width of the pop-up window
        var plotWidth = $("#city_plot").width();  // Get the initial width of the plot
        Shiny.setInputValue("plotWidth", plotWidth);
      Shiny.setInputValue("initialWidth", initialWidth);  // Pass the initial width back to Shiny
    ')
    index_graph(1)  # Set index_graph to 1 after the first initialization
  }

    if (input$data_frequency == "daily") {
      start_date <- sprintf("%s-%02d-%02d", input$start_year, match(input$start_month, month.name), as.numeric(input$start_day))
      end_date <- sprintf("%s-%02d-%02d", input$end_year, match(input$end_month, month.name), as.numeric(input$end_day))
    } else if (input$data_frequency == "monthly") {
      start_date <- sprintf("%s-%02d-01", input$start_year, match(input$start_month, month.name))
      end_date <- sprintf("%s-%02d-01", input$end_year, match(input$end_month, month.name))
    } else if (input$data_frequency == "yearly") {
      start_date <- sprintf("%s-01-01", input$start_year)
      end_date <- sprintf("%s-12-31", input$end_year)
    }

     if (input$data_type_line == "scatter_plot") {
      # Query for scatter plot data (group by day or month to get multiple points)
      query_data <- sprintf("
        SELECT DATE(date) as time_period, AVG(temperature_max) as avg_temp, AVG(rainfall) as avg_rainfall
        FROM daily_weather
        WHERE location = '%s'
        AND date BETWEEN '%s' AND '%s'
        GROUP BY time_period", 
        city_name, start_date, end_date)
    
      city_data <- dbGetQuery(db, query_data)
    
      if (nrow(city_data) > 0) {
        # 创建线性回归模型
        model <- lm(avg_rainfall ~ avg_temp, data = city_data)
        
        # 生成散点图和回归线
        plot <- plot_ly(city_data, x = ~avg_temp, y = ~avg_rainfall, type = "scatter", mode = "markers", name = city_name) %>%
          add_trace(x = city_data$avg_temp, y = fitted(model), mode = "lines", name = "Linear Regression", line = list(color = 'red'))
        
        output$city_plot <- renderPlotly({
          plot %>%
            layout(
              title = paste("Scatter Plot of Avg Temp and Rainfall with Linear Regression for", city_name),
              xaxis = list(title = "Avg Temperature Max (°C)"),
              yaxis = list(title = "Avg Rainfall (mm)")
            )
        })
      }
     

    } else {
      group_by_column <- switch(input$data_frequency,
                                "daily" = "DATE(date)",
                                "monthly" = "MONTH(date)",
                                "yearly" = "YEAR(date)")

      if (is.null(compare_cities) || length(compare_cities) == 0) {
        all_cities <- city_name
        title_prefix <- "Average"
        shinyjs::runjs(sprintf('
          $("#mini-window").css("width", "600px");
          $("#city_plot").css("width", "580px");
        ', initial_width(), plot_width()))
        index_graph(1)

      } else if (length(compare_cities) == 1 && index_graph() == 1) {
        all_cities <- unique(c(city_name, compare_cities))
        title_prefix <- "Comparison of"
        shinyjs::runjs('
          $("#mini-window").css("width", "750px");
          $("#city_plot").css("width", "730px");
        ')
        index_graph(2)
      } else {
        all_cities <- unique(c(city_name, compare_cities))
        title_prefix <- "Comparison of"
      } 

      plot <- plot_ly()

      for (city in all_cities) {
        req(group_by_column, input$data_type_line, city, start_date, end_date)
        query_data <- sprintf("
          SELECT location,
          %s as time_period,
          AVG(%s) as data_avg
          FROM daily_weather
          WHERE location = '%s' 
          AND date BETWEEN '%s' AND '%s'
          GROUP BY location, time_period", 
          group_by_column, input$data_type_line, city, start_date, end_date)

        city_data <- dbGetQuery(db, query_data)
      
        if (nrow(city_data) > 0) {
          plot <- plot %>%
            add_trace(
              x = city_data$time_period,
              y = city_data$data_avg,
              type = "scatter",
              mode = "lines+markers",
              name = city
            )
        }
      }
    
      labels <- generate_title_and_labels(input$data_type_line)
      output$city_plot <- renderPlotly({
        render_plot(plot, title_prefix, labels$title_suffix, labels$y_axis_label, input$data_frequency, start_date, end_date)
      })
    
      shinyjs::runjs(' $("#mini-window").css("width", $("#mini-window").prop("scrollWidth") + "100 px"); ')
    }
  }

  observe({
    city_name <- selected_city()  # Get the selected city from the reactive variable
    compare_cities <- input$city_compare
    
    if (!is.null(city_name) && !is.null(input$data_type_line)) {
      handle_city_comparison(city_name, compare_cities)
    }
  })
  
  observeEvent(input$`close-window`, {
    shinyjs::hide("mini-window")
    leafletProxy("map", session = session) %>%
      clearGroup("highlighted_city")
  })
}
