if (!require(shiny)) install.packages("shiny", repos = "http://cran.us.r-project.org")
if (!require(shinyalert)) install.packages("shinyalert", repos = "http://cran.us.r-project.org")
if (!require(leaflet)) install.packages("leaflet", repos = "http://cran.us.r-project.org")
if (!require(sf)) install.packages("sf", repos = "http://cran.us.r-project.org")
if (!require(DBI)) install.packages("DBI", repos = "http://cran.us.r-project.org")
if (!require(RMySQL)) install.packages("RMySQL", repos = "http://cran.us.r-project.org")
if (!require(base64enc)) install.packages("base64enc", repos = "http://cran.us.r-project.org")
if (!require(dplyr)) install.packages("dplyr", repos = "http://cran.us.r-project.org")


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
  
  #get the avaialble years 
  get_year_range_for_city <- function(city_name) {
    query <- sprintf("
      SELECT MIN(YEAR(date)) as min_year, MAX(YEAR(date)) as max_year
      FROM daily_weather
      WHERE location = '%s'", city_name)
    
    year_data <- dbGetQuery(db, query)
    return(year_data)
  }
  
  # Utility function to get the number of days in a month based on month number and year
  get_days_in_month <- function(city_name, month, year) {
    # Ensure month is numeric and formatted as "01", "02", etc.
    month_numeric <- sprintf("%02d", as.numeric(month))
    
    # Query to get the max date within that month
    max_date_query <- sprintf("
          SELECT MAX(DAY(date)) as max_date
          FROM daily_weather
          WHERE YEAR(date) = '%s' AND MONTH(date) = '%s' AND location = '%s'", 
                              year, month_numeric, city_name)
    
    max_date <- dbGetQuery(db, max_date_query)$max_date
    
    # Return a sequence from 1 to max_date (e.g., 1:31 for January)
    return (list(days = 1:max_date, max_date = max_date))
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
      min_year <- year_range$min_year
      max_year <- year_range$max_year
      
      # Get the max month and day for the maximum year
      latest_data <- get_latest_city_data(city_name)$data
      max_month <- get_latest_city_data(city_name)$month
      max_date <- get_latest_city_data(city_name)$day
      
      # Update the mini window content
      output$city_info <- renderUI({
        formatted_date <- sprintf("%s-%02d-%02d", max_year, as.numeric(max_month), as.numeric(max_date))
        HTML(paste0(
          "<strong>", city_name, "</strong><br>",
          "Date: ", formatted_date, "<br>",
          "Max Temp: ", latest_data$temperature_max, "°C<br>",
          "Min Temp: ", latest_data$temperature_min, "°C<br>",
          "Rainfall: ", latest_data$rainfall, "mm<br>"
        ))
      })
      
      # Render controls with month numbers instead of names
      output$mini_window_controls <- renderUI({
        div(
          style = "display: flex; gap: 10px; align-items: center;",
          selectInput("data_type_line", "Data Type:", 
                      choices = c("Avg Temperature Max" = "temperature_max", 
                                  "Avg Temperature Min" = "temperature_min", 
                                  "Avg Rainfall" = "rainfall"), 
                      selected = "temperature_max"),
          selectInput("data_frequency", "Data Frequency:", 
                      choices = c("Daily" = "daily", "Monthly" = "monthly", "Yearly" = "yearly"), 
                      selected = "monthly")
        )
      })  
      
      # Update date filter UI to show numeric months
      output$date_filter_ui <- renderUI({
        req(input$data_frequency)
        city_name <- selected_city()
        if (input$data_frequency == "daily") {
          # Show 6 dropdowns (year, month, day for start and end)
          tagList(
            div(style = "display: flex; gap: 10px;",
                selectInput("start_year", "Start Year", choices = min_year:max_year, selected = max_year),
                selectInput("start_month", "Start Month", choices = as.numeric(1:max_month), selected = 1),
                selectInput("start_day", "Start Day", choices = get_days_in_month(city_name, 1, max_year)$days, selected = 1)
            ),
            div(style = "display: flex; gap: 10px;",
                selectInput("end_year", "End Year", choices = min_year:max_year, selected = max_year),
                selectInput("end_month", "End Month", choices = as.numeric(1:max_month), selected = max_month ),
                selectInput("end_day", "End Day", choices = get_days_in_month(city_name, max_month, max_year)$days, selected = get_days_in_month(city_name, max_month, max_year)$max_date)
            )
          )
        } else if (input$data_frequency == "monthly") {
          # Show 4 dropdowns (year and month for start and end)
          tagList(
            div(style = "display: flex; gap: 10px;",
                selectInput("start_year", "Start Year", choices = min_year:max_year, selected = max_year),
                selectInput("start_month", "Start Month", choices = as.numeric(1:max_month), selected = 1)
            ),
            div(style = "display: flex; gap: 10px;",
                selectInput("end_year", "End Year", choices = min_year:max_year, selected = max_year),
                selectInput("end_month", "End Month", choices = as.numeric(1:max_month), selected= max_month)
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
      
      # Observe changes in data type and re-run the comparison
      observeEvent(input$data_type_line, {
        city_name <- selected_city()  # Get the selected city from the reactive variable
        compare_cities <- input$city_compare
        if (!is.null(city_name) && city_name != "") {
          handle_city_comparison(city_name, compare_cities)
        }
      })
      
      
      #for DATA FREQUENCY
      observeEvent(input$data_frequency, {
        city_name <- selected_city()  # Get the selected city from the reactive variable
        compare_cities <- input$city_compare
        if (!is.null(city_name) && city_name != "") {
          handle_city_comparison(city_name, compare_cities)
        }
      })
      
      #for DATE FILTER YEAR
      observeEvent(input$start_year, {
        city_name <- selected_city()  # Get the selected city from the reactive variable
        compare_cities <- input$city_compare
        req(input$start_year)
        days_in_month <- get_days_in_month(city_name, as.numeric(input$start_month), as.numeric(input$start_year))$days
        max_date <- get_days_in_month(city_name, as.numeric(input$start_month), as.numeric(input$start_year))$max_date
        updateSelectInput(session, "start_day", choices = days_in_month, selected = max_date)
        updateSelectInput(session, "end_year", 
                          choices = input$start_year:max_year, 
                          selected = max(input$start_year, input$end_year))  # Retain end_year if valid
        handle_city_comparison(city_name,compare_cities)
      })  
      
      #for DATE FILTER MONTH
      observeEvent(input$start_month, {
        city_name <- selected_city()  # Get the selected city from the reactive variable
        compare_cities <- input$city_compare
        req(input$start_month)
        # Dynamically update the end month based on the selected start year and month
        if (input$start_year == input$end_year) {
          updateSelectInput(session, "end_month", 
                            choices = input$start_month:12, 
                            selected = max(input$start_month, input$end_month))  # Retain end_month if valid
        } else {
          updateSelectInput(session, "end_month", choices = 1:12)
        }
        days_in_month <- get_days_in_month(city_name, as.numeric(input$start_month), as.numeric(input$start_year))$days
        max_date <- get_days_in_month(city_name, as.numeric(input$start_month), as.numeric(input$start_year))$max_date
        updateSelectInput(session, "start_day", choices = days_in_month, selected = max_date)
        handle_city_comparison(city_name,compare_cities)
      }) 
      
      observeEvent(input$start_day, {
      # Ensure the end day is not earlier than the start day
      if (input$start_year == input$end_year && input$start_month == input$end_month) {
        # If the end day is earlier than the start day, reset the end day to the start day
        max_date <- get_days_in_month(city_name, as.numeric(input$start_month), as.numeric(input$start_year))$max_date
        dates_seq <- seq(input_start_day, max_date, by = 1)
        input <- as.numeric(input$start_day)
        updateSelectInput(session, "end_day", choices = dates_seq, selected = max_date)
      } else {
        # Otherwise, update the end day choices normally
        days_in_month <- get_days_in_month(city_name, input$end_month, input$end_year)$days
        max_date <- get_days_in_month(city_name, input$end_month, input$end_year)$max_date
        input <- as.numeric(input$start_day)
        updateSelectInput(session, "end_day", choices = seq(1, max_date, by=1), selected = max_date)
      }
    })

      #for DATE FILTER MONTH
      observeEvent(input$end_month, {
        city_name <- selected_city()  # Get the selected city from the reactive variable
        compare_cities <- input$city_compare
        req(input$end_year)  # Ensure end_year is available
        days_in_month <- get_days_in_month(city_name, as.numeric(input$end_month), as.numeric(input$end_year))$days
        max_date <- get_days_in_month(city_name, input$end_month, input$end_year)$max_date
        updateSelectInput(session, "end_day", choices = days_in_month, selected = max_date)
        handle_city_comparison(city_name,compare_cities)
      })
      
      #for DATE FILTER YEAR
      observeEvent(input$end_year, {
        city_name <- selected_city()  # Get the selected city from the reactive variable
        compare_cities <- input$city_compare
        req(input$end_month)  # Ensure end_month is available
        days_in_month <- get_days_in_month(city_name, as.numeric(input$end_month), as.numeric(input$end_year))$days
        max_date <- get_days_in_month(city_name, input$end_month, input$end_year)$max_date
        updateSelectInput(session, "end_day", choices = days_in_month, selected = max_date)
        handle_city_comparison(city_name,compare_cities)
      })
      
      # Show the mini window
      shinyjs::show("mini-window")
      
        # Load shinyjs in the UI
    useShinyjs()

    # UI for comparison and forecast button
    output$comparison_ui <- renderUI({
      tagList(
        div(
          style = "display: flex; flex-direction: column; gap: 10px; margin-bottom: 20px;",

          # Compare with other cities dropdown (set width to 100%)
          selectizeInput("city_compare",
                        "Compare with other cities:", 
                        choices = cities$lga_name, 
                        multiple = TRUE, 
                        selected = NULL, 
                        options = list(
                          placeholder = 'Select cities to compare',
                          plugins = list('remove_button')  # Enables the small cross to remove cities
                        ),
                        width = "65%"),  # Set width to 100%

          # Forecast button with the same width (100%) and tooltip handling
          div(
            style = "position: relative; width: 100%;",
            actionButton(
              "forecast_btn", 
              "Show Forecasted Data", 
              class = if (input$data_frequency == "yearly") "" else "disabled",
              style = "width: 65%;",
              title = if (input$data_frequency == "yearly") "" else "The date frequency needs to be set to 'yearly' to enable forecasting"
            ),
            # Add a hidden tooltip div to display the message when disabled
            conditionalPanel(
              condition = "input.data_frequency != 'yearly'",
              div(
                id = "tooltip",
                style = "position: absolute; top: 50%; left: 50%; transform: translate(-50%, -50%); background-color: #f8d7da; color: #721c24; border: 1px solid #f5c6cb; padding: 5px; border-radius: 5px; font-size: 12px; display: none;",
                "The date frequency needs to be set to 'Yearly' to enable forecasting"
              )
            )
          )
        ),
        
        # Forecast year dropdown (shown only when button is clicked and frequency is "yearly")
        conditionalPanel(
          condition = "input.forecast_btn != 0 && input.data_frequency == 'yearly'",
          selectInput(
            "forecast_year", 
            "Select Forecast Year:", 
            choices = 2025:2080, 
            selected = 2025,
            width = "65%"  # Set the dropdown width to 100% as well
          )
        )
      )
    })

    # jQuery code to show the tooltip when hovering over the disabled button
    shinyjs::runjs("
      $(document).on('mouseenter', '#forecast_btn.disabled', function() {
        $('#tooltip').show();
      });
      $(document).on('mouseleave', '#forecast_btn.disabled', function() {
        $('#tooltip').hide();
      });
    ")

    # Observe the data frequency and disable the forecast button accordingly
    observeEvent(input$data_frequency, {
      if (input$data_frequency == "yearly") {
        shinyjs::enable("forecast_btn")  # Enable forecast button
      } else {
        shinyjs::disable("forecast_btn")  # Disable forecast button
      }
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
  
    ## Function to render the plotly plot
  render_plot <- function(plot, title_prefix, title_suffix, y_axis_label, frequency, start_date, end_date) {
    
    # Ensure start_date and end_date are not NULL and are valid dates
    req(input$data_frequency)
    
    # Check if start_date and end_date are valid and convert if necessary
    if (is.null(start_date) || is.null(end_date)) {
      stop("Start date or end date is missing")
    }
    
    # Convert start_date and end_date to Date objects if they are not already
    start_date <- as.Date(start_date)
    end_date <- as.Date(end_date)

    # Check if start_date is after end_date and handle accordingly
    if (start_date > end_date) {
      showNotification("Start date cannot be after end date.", type = "error", duration = 5, closeButton = TRUE, id = "centered-notification")
      return(NULL)  # Stop further processing to prevent errors
    }
    
    total_days <- as.numeric(difftime(end_date, start_date, units = "days"))
    
    # Determine x-axis labels and tick values based on the frequency
    if (frequency == "daily") {
      
      if (total_days < 20) {
        # Show daily labels for less than 20 days
        dates_seq <- seq(start_date, end_date, by = "day")
        tickvals <- dates_seq
        ticktext <- format(dates_seq, "%d-%b")  # Day and abbreviated month
        
      } else if (total_days >= 20 && total_days <= 60) {
        # Show weekly labels for 20 days to 2 months
        dates_seq <- seq(start_date, end_date, by = "week")
        tickvals <- dates_seq
        ticktext <- format(dates_seq, "%d-%b")  # Day and abbreviated month
        
      } else if (total_days > 60 && total_days <= 90) {
        # Show fortnightly labels for 2 to 3 months
        dates_seq <- seq(start_date, end_date, by = "2 weeks")
        tickvals <- dates_seq
        ticktext <- format(dates_seq, "%d-%b")  # Day and abbreviated month
        
      } else {
        # Show monthly labels for more than 3 months
        dates_seq <- seq(start_date, end_date, by = "month")
        tickvals <- dates_seq
        ticktext <- format(dates_seq, "%b-%Y")  # Abbreviated month and year
      }
      
      x_axis_title <- "Date"
      
    } else if (frequency == "monthly") {
      # Generate sequence of months for monthly frequency
      months_seq <- seq(start_date, end_date, by = "month")
      x_axis_title <- "Month"
      tickvals <- months_seq
      ticktext <- month.name[as.numeric(format(months_seq, "%b-%Y"))]

    } else if (frequency == "yearly") {
      # Generate sequence of years for yearly frequency
      start_year <- as.numeric(format(start_date, "%Y"))
      end_year <- as.numeric(format(end_date, "%Y"))
      years_seq <- seq(start_year, end_year, by = 1)
      x_axis_title <- "Year"
      tickvals <- years_seq
      ticktext <- years_seq  # Display as year
    } else {
      stop("Invalid frequency provided")
    }
    
    # Render the plot
    plot %>%
      layout(
        title = paste(title_prefix, title_suffix),
        xaxis = list(
          title = x_axis_title,
          tickvals = tickvals,
          ticktext = ticktext, 
          tickangle = -45,  # Rotate tick labels for better readability
          dtick = 1  # Ensure tick spacing is consistent
        )
        ,
        yaxis = list(title = y_axis_label)
      )
  } 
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
    
    if (input$data_frequency == "daily") {
      # Format the start and end date as "YYYY-MM-DD"
      start_date <- sprintf("%s-%02d-%02d", input$start_year, as.numeric(input$start_month), as.numeric(input$start_day))
      end_date <- sprintf("%s-%02d-%02d", input$end_year, as.numeric(input$end_month), as.numeric(input$end_day))
    } else if (input$data_frequency == "monthly") {
      # For monthly, use the first day of the month and format as "YYYY-MM-01"
      start_date <- sprintf("%s-%02d-01", input$start_year, as.numeric(input$start_month))
      end_date <- sprintf("%s-%02d-01", input$end_year, as.numeric(input$end_month))
    } else if (input$data_frequency == "yearly") {
      # For yearly, use the first day of January and last day of December, formatted as "YYYY-MM-DD"
      start_date <- sprintf("%s-01-01", input$start_year)
      end_date <- sprintf("%s-12-31", input$end_year)
    }
    
    #handle data frequency 
    group_by_column <- switch(input$data_frequency,
                              "daily" = "DATE(date)",
                              "monthly" = "MONTH(date)",
                              "yearly" = "YEAR(date)")
    
    if (is.null(compare_cities) || length(compare_cities) == 0) {
      all_cities <- city_name
      title_prefix <- "Average"
      # Revert to initial size if no comparison
      shinyjs::runjs(sprintf('
        $("#mini-window").css("width", "600px");  // Set the pop-up window to its initial size
        $("#city_plot").css("width", "580px");  // Set the plot width to its initial size
      ', initial_width(), plot_width()))
      index_graph(1)  # Reset the index for future expansions
      
    } else if (length(compare_cities) == 1 && index_graph() == 1) {
      all_cities <- unique(c(city_name, compare_cities))
      title_prefix <- "Comparison of"
      # Expand the pop-up window when there is a comparison
      shinyjs::runjs('
        $("#mini-window").css("width", "750px")
        $("#city_plot").css("width", "730px")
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
    
    # Get title suffix and y-axis label
    labels <- generate_title_and_labels(input$data_type_line)
    # Render the plot
    output$city_plot <- renderPlotly({
      render_plot(plot, title_prefix, labels$title_suffix, labels$y_axis_label, input$data_frequency, start_date, end_date)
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
    output$city_info <- renderUI({})
    output$mini_window_controls <- renderUI({})
    output$date_filter_ui <- renderUI({})
    output$city_plot <- renderPlotly({})
    
    shinyjs::hide("mini-window")
    # Clear the highlighted city on the map
    leafletProxy("map", session = session) %>%
      clearGroup("highlighted_city")
  })
  
   # Reactive value to track the state of the heatmap toggle
  heatmap_active <- reactiveVal(FALSE)
  
  # Reactive data for heatmap based on user inputs
  filtered_data <- reactive({
    req(heatmap_active())  # Ensure the heatmap is toggled on
    
    month_num <- match(input$heatmap_month, month.name)  # Convert month name to number
    
    # Map input$heatmap_datatype to actual column names
    datatype_column <- switch(input$heatmap_datatype,
                              "temperature_max" = "temperature_max",
                              "temperature_min" = "temperature_min",
                              "rainfall" = "rainfall")
    
    query <- sprintf(
      "SELECT location, AVG(%s) as value FROM daily_weather WHERE MONTH(date) = %d AND YEAR(date) = %d GROUP BY location",
      datatype_column, month_num, as.integer(input$heatmap_year)
    )
    
    df <- dbGetQuery(db, query)
    
    # Ensure that lga_name is a character vector
    cities$lga_name <- as.character(cities$lga_name)
    
    # Perform the join
    result <- left_join(cities, df, by = c("lga_name" = "location"))
    return(result)
  })
  
  # Function to update the heatmap and legend
  update_heatmap <- function() {
    data <- filtered_data()

    if (input$heatmap_datatype == "temperature_max") {
    title <- "Average Max Temperature"
  } else if (input$heatmap_datatype == "temperature_min") {
    title <- "Average Min Temperature"
  } else {
    title <- "Average Rainfall"
  }
  
    
    if (nrow(data) == 0 || all(is.na(data$value))) {
      showNotification("No data available for the selected month and year.", type = "warning")
      return(NULL)
    }
    
    pal <- colorNumeric("viridis", domain = data$value, na.color = "transparent")
    
    leafletProxy("map") %>%
      clearGroup("heatmap") %>%
      clearControls() %>%
      addPolygons(
        data = data,
        fillColor = ~pal(value),
        color = "#BDBDC3",
        weight = 1,
        fillOpacity = 0.7,
        label = ~paste0(lga_name, ": ", round(value, 2)),
        layerId = ~lga_name,
        highlightOptions = highlightOptions(
          color = "white", weight = 2,
          bringToFront = TRUE
        ),
        group = "heatmap"
      ) %>%
      addLegend(
        pal = pal,
        values = data$value,
        position = "bottomright",
        title = title,
        group = "heatmap"
      )
  }
  
  # Function to restore the original map with clickable polygons
restore_original_map <- function() {
  leafletProxy("map") %>%
    clearGroup("heatmap") %>%
    clearControls() %>%
    addPolygons(
      data = cities,  # Use original data (cities)
      color = "lightblue",
      weight = 1,
      fillOpacity = 0.5,
      label = ~lga_name,
      layerId = ~lga_name,  # Restore the layerId for click functionality
      highlightOptions = highlightOptions(
        color = "white", weight = 2, bringToFront = TRUE
      )
    )
}

# Observe heatmap toggle
observeEvent(input$heatmap_toggle, {
  if (input$heatmap_toggle) {
    heatmap_active(TRUE)  # Activate heatmap functionality
    update_heatmap()  # Initial heatmap update when toggled on
  } else {
    heatmap_active(FALSE)  # Deactivate heatmap functionality
    restore_original_map()  # Restore the original map with click functionality
  }
})

# Automatically update heatmap when inputs change, but only if heatmap is active
observe({
  req(heatmap_active())  # Only proceed if the heatmap is active
  
  observeEvent(c(input$heatmap_month, input$heatmap_year, input$heatmap_datatype), {
    update_heatmap()
  })
})
}

