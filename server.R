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
# db <- dbConnect(
#   RMySQL::MySQL(),
#   host = "localhost",
#   user = "root",
#   password = "FIT3161_3163_Proj08", # replace with Ur passwords
#   dbname = "FIT3161_3163_Proj08"
# )

db <- dbConnect(RMySQL::MySQL(), dbname = "FIT3161_3163_Proj08", host = "3.25.72.174", 
                  username = "ds_08", password = "ds_08")
# Defining Server Logic
server <- function(input, output, session) {
  # Reactive value to store the selected city
  selected_city <- reactiveVal(NULL)
  latest <- reactiveVal(NULL)
  change_freq <- reactiveVal(0)
  fixed <- reactiveVal(0)
  first <- reactiveVal(0)
  pop_up <- reactiveVal(0)
  show_var <- reactiveVal(0)
  show_forecast <- reactiveVal(0)
  show_anomaly <- reactiveVal(0)
  min_year <- reactiveVal(1940) ## NEED TO CHANGE
  max_year <- reactiveVal(2024) 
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
        layerId = ~lga_name, # Recognize clicked polygons using layer IDs
        labelOptions = labelOptions(
          textsize = "12px",
          direction = "auto"
        )
      ) %>%
      setView(lng = 133.7751, lat = -25.2744, zoom = 4.5) %>%
      setMaxBounds(lng1 = 112.9211, lat1 = -43.6346, lng2 = 153.6397, lat2 = -10.6682)
  })
  # Handling area click events on the map
  observeEvent(input$map_shape_click, {
    city_name <- input$map_shape_click$id # Get the ID of the city where you clicked
    if (!is.null(city_name) && city_name != "") {
      selected_city(city_name)  # Store the selected city in the reactive variable
      data <- get_latest_city_data(city_name)
      latest(data)
      handle_city_selection(city_name)
      pop_up(1)
      if(first() != 0){
        compare_cities <- input$city_compare
        handle_city_comparison(city_name, compare_cities)
      }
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
      data <- get_latest_city_data(city_name)
      latest(data)
      handle_city_selection(city_name)
      pop_up(1)
      if(first() != 0){
        compare_cities <- input$city_compare
        handle_city_comparison(city_name, compare_cities)
      }
    }
  })

    get_latest_city_data <- function(city_name) {
      
      max_year <- max_year()
      
      # Combined query to get the latest data in one go
      latest_data_query <- sprintf("
      SELECT temperature_max, temperature_min, rainfall, YEAR(date) AS year, MONTH(date) AS month, DAY(date) AS day
      FROM daily_weather
      WHERE location = '%s'
      AND YEAR(date) = '%s'
      ORDER BY date DESC
      LIMIT 1", city_name, max_year)
      
      
      # Execute the query and fetch the latest weather data
      latest_data <- dbGetQuery(db, latest_data_query)
      # Extract year, month, and day from the latest data
      latest_year <- latest_data$year[1]
      latest_month <- latest_data$month[1]
      latest_day <- latest_data$day[1]
      
      # Return the latest weather data along with the year, month, and day
      return (list(data = latest_data[,c("temperature_max", "temperature_min", "rainfall")], 
                  year = latest_year, 
                  month = latest_month, 
                  day = latest_day))
  }

    # Function to get the number of days in a month, with an optional "latest" parameter
    get_days_in_month <- function(month, year, newest) {
        # Check if the requested month and year match the latest data
        if (month == newest$month && year == newest$year) {
            # Use the latest data directly
            max_date <- newest$day
            return(list(days = 1:max_date, max_date = max_date))
        } else {
            # Use fixed days for common months
            month_numeric <- as.numeric(month)
            if (month_numeric %in% c(1, 3, 5, 7, 8, 10, 12)) {
                return(list(days = 1:31, max_date = 31))
            } else if (month_numeric %in% c(4, 6, 9, 11)) {
                return(list(days = 1:30, max_date = 30))
            } else if (month_numeric == 2) {
                # February logic with leap year check
                is_leap <- (as.numeric(year) %% 4 == 0 && as.numeric(year) %% 100 != 0) || (as.numeric(year) %% 400 == 0)
                max_date <- ifelse(is_leap, 29, 28)
                return(list(days = 1:max_date, max_date = max_date))
            }
            return(list(days = 1:0, max_date = 0))  # Return empty if month is invalid
        }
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

      min_year <- min_year()
      max_year <- max_year()
      
      # Get the max month and day for the maximum year
      newest <- latest()
      latest_data <- newest$data
      max_month <- newest$month
      max_date <- newest$day
      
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
                      choices = c("Max Temperature" = "temperature_max", 
                                  "Min Temperature " = "temperature_min", 
                                  "Rainfall" = "rainfall"), 
                      selected = "temperature_max"),
          selectInput("data_frequency", "Data Frequency:", 
                      choices = c("Daily" = "daily", "Monthly" = "monthly", "Yearly" = "yearly"), 
                      selected = "monthly")
        )
      })  
      
      # Update date filter UI to show numeric months
      output$date_filter_ui <- renderUI({
        latest_data <- latest()
        req(input$data_frequency)
        city_name <- selected_city()
        if (input$data_frequency == "daily") {
          # Show 6 dropdowns (year, month, day for start and end)
          tagList(
            div(style = "display: flex; gap: 10px;",
                selectInput("start_year", "Start Year", choices = min_year:max_year, selected = max_year),
                selectInput("start_month", "Start Month", choices = as.numeric(1:max_month), selected = 1),
                selectInput("start_day", "Start Day", choices = 1:31, selected = 1)
            ),
            div(style = "display: flex; gap: 10px;",
                selectInput("end_year", "End Year", choices = min_year:max_year, selected = max_year),
                selectInput("end_month", "End Month", choices = as.numeric(1:max_month), selected = 1),
                selectInput("end_day", "End Day", choices = 2:31, selected = 31)
            )
          )
        } else if (input$data_frequency == "monthly") {
          # Show 4 dropdowns (year and month for start and end)
          tagList(
            div(style = "display: flex; gap: 10px;",
                selectInput("start_year", "Start Year", choices = min_year:max_year, selected = max_year-1),
                selectInput("start_month", "Start Month", choices = as.numeric(1:max_month), selected = 1)
            ),
            div(style = "display: flex; gap: 10px;",
                selectInput("end_year", "End Year", choices = min_year:max_year, selected = max_year),
                selectInput("end_month", "End Month", choices = as.numeric(1:max_month), selected= 1)
            )
          )
        } else if (input$data_frequency == "yearly") {
          # Show 2 dropdowns (year for start and end)
          tagList(
            div(style = "display: flex; gap: 10px;",
                selectInput("start_year", "Start Year", choices = min_year:max_year, selected = max_year-10),
                selectInput("end_year", "End Year", choices = min_year:max_year, selected = max_year)
            )
          )
        }
      })
      
      # Show the mini window
    shinyjs::show("mini-window")
      
        # Load shinyjs in the UI
    useShinyjs()

  output$comparison_ui <- renderUI({
    req(input$data_frequency)
    tagList(
      div(
        style = "display: flex; flex-direction: column; gap: 10px; margin-bottom: 20px;",

        # Wrap the compare cities dropdown and variance toggle in a flex container
        div(
          style = "display: flex; align-items: center; gap: 10px;",  # Flex container for horizontal layout
          selectizeInput("city_compare",
                        "Compare with other cities:", 
                        choices = cities$lga_name, 
                        multiple = TRUE, 
                        selected = NULL, 
                        options = list(
                          placeholder = 'Select cities to compare',
                          plugins = list('remove_button')  # Enables the small cross to remove cities
                        ),
                        width = "65%"),  # Adjust width for the dropdown

          # Toggle button for Show/Hide Variance
          div(
            style = "position: relative; margin-top: 30px",
            actionButton(
              "variance_btn", 
              label = "Show Variance", 
              class = if (input$data_frequency == "yearly" || input$data_frequency == "monthly") "" else "disabled",
              style = "width: 150px; height:35px; padding: 6px 12px; margin-bottom: 23px; font-size: 12px;",  # Button styling
              title = if (input$data_frequency == "yearly" || input$data_frequency == "monthly") "" else "The date frequency needs to be set to 'Yearly' or 'Monthly' to enable variance"
            ),
            # Hidden tooltip div that shows when the button is disabled
            conditionalPanel(
              condition = "input$data_frequency == 'daily'",  # Only show the tooltip when the data frequency is 'daily'
              div(
                id = "tooltip_variance",
                style = "
                  position: absolute; 
                  top: 50%; 
                  left: 20%; 
                  transform: translate(-50%, -100%); /* Adjust positioning to center above the button */
                  background-color: #f8d7da; 
                  color: #721c24; 
                  border: 1px solid #f5c6cb; 
                  padding: 5px; 
                  border-radius: 5px; 
                  font-size: 12px;
                  z-index: 1000; /* Ensure the tooltip appears above other elements */
                  display: none;
                ",
                "The date frequency needs to be set to 'Yearly' or 'Monthly' to enable variance"
              )
            )
          )
        ),

        # Forecast button with the same width (100%) and tooltip handling
        div(
          style = "position: relative; width: 100%;",
          actionButton(
            "forecast_btn", 
            "Show Forecasted Data", 
            class = if (input$data_frequency == "yearly") "" else "disabled",
            style = "width: 65%; padding: 6px 12px; font-size: 12px;",  # Smaller button with reduced padding and font-size
            title = if (input$data_frequency == "yearly") "" else "The date frequency needs to be set to 'yearly' to enable forecasting"
          ),
          # Add a hidden tooltip div to display the message when disabled
          conditionalPanel(
            condition = "input$data_frequency != 'yearly' && first() != 0",
            div(
              id = "tooltip_forecast",
              style = "position: absolute; top: 50%; left: 50%; transform: translate(-50%, -50%); background-color: #f8d7da; color: #721c24; border: 1px solid #f5c6cb; padding: 5px; border-radius: 5px; font-size: 12px; display: none;",
              "The date frequency needs to be set to 'Yearly' to enable forecasting"
            )
          )
        ),

        # Anomaly Detection button (similar to the Forecast button)
        div(
          style = "position: relative; width: 100%; margin-top: 10px;",  # Add some spacing above this button
          actionButton(
            "anomaly_btn", 
            "Show Anomaly Detection", 
            class = if (input$data_frequency == "daily" || input$data_frequency == "monthly") "" else "disabled",
            style = "width: 65%; padding: 6px 12px; font-size: 12px;",  # Smaller button with reduced padding and font-size
            title = if (input$data_frequency == "daily" || input$data_frequency == "monthly") "" else "The date frequency needs to be set to 'Daily' or 'Monthly' to enable anomaly detection"
          ),
          # Add a hidden tooltip div to display the message when disabled
          conditionalPanel(
            condition = "input$data_frequency != 'daily' && input$data_frequency != 'monthly'",
            div(
              id = "tooltip_anomaly",
              style = "position: absolute; top: 50%; left: 50%; transform: translate(-50%, -50%); background-color: #f8d7da; color: #721c24; border: 1px solid #f5c6cb; padding: 5px; border-radius: 5px; font-size: 12px; display: none;",
              "The date frequency needs to be set to 'Daily' or 'Monthly' to enable anomaly detection"
            )
          )
        )
      )
    )
  })

  # jQuery code to show the tooltip when hovering over the disabled buttons
  shinyjs::runjs("
    $(document).on('mouseenter', '#forecast_btn.disabled', function() {
      $('#tooltip_forecast').show();
    });
    $(document).on('mouseleave', '#forecast_btn.disabled', function() {
      $('#tooltip_forecast').hide();
    });

    $(document).on('mouseenter', '#anomaly_btn.disabled', function() {
      $('#tooltip_anomaly').show();
    });
    $(document).on('mouseleave', '#anomaly_btn.disabled', function() {
      $('#tooltip_anomaly').hide();
    });

    $(document).on('mouseenter', '#variance_btn.disabled', function() {
      $('#tooltip_variance').show();
    });
    $(document).on('mouseleave', '#variance_btn.disabled', function() {
      $('#tooltip_variance').hide();
    });
  ")

  # Observe the data frequency and disable the buttons accordingly
  observeEvent(input$data_frequency, {
    if (input$data_frequency == "yearly" || input$data_frequency == "monthly") {
      shinyjs::enable("variance_btn")  # Enable variance toggle button
      shinyjs::hide("tooltip_variance")  # Hide the tooltip when enabled
    } else {
      shinyjs::disable("variance_btn")  # Disable variance toggle button
      shinyjs::show("tooltip_variance")  # Show the tooltip when disabled
      show_var(0)  # Reset variance if daily frequency is selected
      updateActionButton(session, "variance_btn", label = "Show Variance")  # Reset button to 'Show Variance'
    }

    if (input$data_frequency == "yearly" ) {
      shinyjs::enable("forecast_btn")  # Enable forecast button
      shinyjs::hide("tooltip_forecast")  # Hide the tooltip when enabled
    } else if (pop_up() == 1){
      shinyjs::disable("forecast_btn")  # Disable forecast button
      shinyjs::hide("tooltip_forecast")  # Show the tooltip when disabled
    } else{
      shinyjs::disable("forecast_btn")  # Disable forecast button
      shinyjs::show("tooltip_forecast")  # Show the tooltip when disabled
      show_forecast(0)  # Reset variance if daily frequency is selected
      updateActionButton(session, "forecast_btn", label = "Show Forecast")  # Reset button to 'Show Variance'
    }

    if (input$data_frequency == "daily" || input$data_frequency == "monthly") {
      shinyjs::enable("anomaly_btn")  # Enable anomaly detection button
      shinyjs::hide("tooltip_anomaly")  # Hide the tooltip when enabled
    } else {
      shinyjs::disable("anomaly_btn")  # Disable anomaly detection button
      shinyjs::show("tooltip_anomaly")  # Show the tooltip when disabled
      show_anomaly(0)  # Reset variance if daily frequency is selected
      updateActionButton(session, "anomaly_btn", label = "Show Anomaly")  # Reset button to 'Show Variance'
    }
   })
  }
 }

 observeEvent(input$variance_btn, {
  show_forecast(0)  # Reset variance if daily frequency is selected
  updateActionButton(session, "forecast_btn", label = "Show Forecast")  # Reset button to 'Show Variance'
  show_anomaly(0)  # Reset variance if daily frequency is selected
  updateActionButton(session, "anomaly_btn", label = "Show Anomaly")  # Reset button to 'Show Variance'

  city_name <- selected_city()  # Get the selected city from the reactive variable
  compare_cities <- input$city_compare
  # Toggle the show_var reactive value
  if (show_var() == 0) {
    show_var(1)  # Set to 1 to indicate the variance should be shown
    updateActionButton(session, "variance_btn", label = "Hide Variance")
    handle_city_comparison(city_name, compare_cities)
  } else {
    show_var(0)  # Set to 0 to indicate the variance should be hidden
    updateActionButton(session, "variance_btn", label = "Show Variance")
    handle_city_comparison(city_name, compare_cities)
  }
})
    observeEvent(input$data_frequency, {
    # Reset other buttons and states but do not affect the comparison cities
    show_var(0)
    show_anomaly(0)
    show_forecast(0)
    updateActionButton(session, "variance_btn", label = "Show Variance")  
    updateActionButton(session, "anomaly_btn", label = "Show Anomaly")  
    updateActionButton(session, "forecast_btn", label = "Show Forecast")  
    
    # Maintain the cities that are already selected for comparison
    compare_cities <- input$city_compare
    city_name <- selected_city()  # Get the selected city from the reactive variable

    # Set default min and max year (ensure they are valid)
    min_year <- min_year()
    max_year <- max_year()

    change_freq(1)
    date_frequency <- input$data_frequency
    updateSelectizeInput(session, "city_compare", selected = compare_cities)
    # Ensure city_name is not NULL before proceeding
    if (!is.null(city_name) && city_name != "") {
        handle_city_comparison(city_name, compare_cities)  # Maintain the current city comparisons
    }
})


    observeEvent(input$data_type_line,{
    show_anomaly(0)
    show_forecast(0)
    updateActionButton(session, "anomaly_btn", label = "Show Anomaly")  
    updateActionButton(session, "forecast_btn", label = "Show Forecast")  
    city_name <- selected_city()  # Get the selected city from the reactive variable
    compare_cities <- input$city_compare
    if (!is.null(city_name) && city_name != "") {
        handle_city_comparison(city_name, compare_cities)
    }})

    observe({
    observeEvent(c(input$start_year, input$start_month, input$start_day, 
                   input$end_year, input$end_month, input$end_day), {
      city_name <- selected_city()  # Get the selected city from the reactive variable
      compare_cities <- input$city_compare
      latest_data <- latest()  # Get the latest data for comparison
      show_anomaly(0)
      show_forecast(0)
      updateActionButton(session, "anomaly_btn", label = "Show Anomaly")  
      updateActionButton(session, "forecast_btn", label = "Show Forecast")  
        # Ensure year values are numeric before comparison
        start_year <- as.numeric(input$start_year)
      end_year <- as.numeric(input$end_year)
      min_year <- min_year()

      # Check if start_year is after end_year
      if (!is.na(start_year) && !is.na(end_year) && start_year > end_year) {
          showNotification("Start year cannot be after end year.", type = "error", duration = 5, closeButton = TRUE, id = "centered-notification")
          if (end_year == min_year) {
              updateSelectInput(session, "end_year", choices = start_year:latest_data$year, selected = min(start_year + 1, latest_data$year))
          } else if (start_year == latest_data$year){
            updateSelectInput(session, "end_year", selected = start_year)
          }else {
              updateSelectInput(session, "end_year", selected = start_year + 1)
          }
      }

      # Update end_year based on start_year
      if (!is.na(start_year)) {
          updateSelectInput(session, "end_year", choices = start_year:latest_data$year, selected = min(end_year, latest_data$year))
      }

      ### Block for Monthly Frequency ###
      start_month <- as.numeric(input$start_month)
      end_month <- as.numeric(input$end_month)
      
     if (input$data_frequency == "monthly" || input$data_frequency == "daily") {
      if (start_year == end_year && start_month > end_month) {
          showNotification("Start month cannot be after end month.", type = "error", duration = 5, closeButton = TRUE, id = "centered-notification")
          
          # Define the maximum month available
          max_month <- if (start_year == as.numeric(latest_data$year)) latest_data$month else 12
          
          # Handle year-end transitions and incorrect month order
          if (start_month == 12 && end_month == 1) {
              # Handle December to January transition
              updateSelectInput(session, "start_month", choices = 1:max_month, selected = 1)
              if (latest_data$year == start_year){
              updateSelectInput(session, "end_month", choices = start_month:max_month, selected = min(latest_data$month, 2))}
              else {
              updateSelectInput(session, "end_month", choices = start_month:max_month, selected = 2)
              }
          } else if (start_month == 12 && start_year!= latest_data$year){
            updateSelectInput(session, "end_month", choices = start_month:max_month, selected = 12)
          }   else if(start_year == latest_data$year) {
            updateSelectInput(session, "end_month", choices = start_month:max_month, selected = min(start_month + 1, max_month))
          } else {
            updateSelectInput(session, "end_month", choices = start_month:max_month, selected = start_month + 1)
          }
          }else {
        max_end_year <- start_year + 10
        if (!is.na(end_year) && end_year > max_end_year && input$data_frequency == "monthly") {
            showNotification("Maximum monthly data range is 10 year.", type = "error")
            updateSelectInput(session, "end_year", choices = start_year:min(latest_data$year,max_end_year), selected = min(max_end_year, latest_data$year))
        }


        # Regular logic when the start year is the latest year
        if (as.numeric(input$start_year) == as.numeric(latest_data$year)) {
            # Limit the start_month to the latest available month for the latest year
            updateSelectInput(session, "start_month", 
                              choices = 1:latest_data$month, 
                              selected = min(as.numeric(input$start_month), latest_data$month))
            
            # Limit the end_month similarly if the start year is also the end year
            updateSelectInput(session, "end_month", 
                              choices = as.numeric(input$start_month):latest_data$month, 
                              selected = min(as.numeric(input$end_month), latest_data$month))
        } else {
            # If start year is not the latest year, allow all months for the start_month
            updateSelectInput(session, "start_month", choices = 1:12, selected = as.numeric(input$start_month))
            
            # If the end year is the latest year, limit end_month to the latest available month
            if (as.numeric(input$end_year) == as.numeric(latest_data$year)) {
                updateSelectInput(session, "end_month", 
                                  choices = 1:latest_data$month, 
                                  selected = min(as.numeric(input$end_month), latest_data$month))
            } else {
                # If start year is equal to end year, allow valid month range
                if (as.numeric(input$start_year) == as.numeric(input$end_year)) {
                    updateSelectInput(session, "end_month", 
                                      choices = as.numeric(input$start_month):12, 
                                      selected = max(as.numeric(input$start_month), as.numeric(input$end_month)))
                } else {
                    # If start and end years are different, allow full range of months
                    updateSelectInput(session, "end_month", choices = 1:12, selected = as.numeric(input$end_month))
                }
            }
        }
    }
}

        ### Block for Daily Frequency ###
        if (input$data_frequency == "daily") {
            start_day <- as.numeric(input$start_day)
            end_day <- as.numeric(input$end_day)
            
            # Get the number of days for the given start and end months/years
            start_data <- get_days_in_month(start_month, start_year, latest_data)
            end_data <- get_days_in_month(end_month, end_year, latest_data)
            max_start_day <- start_data$max_date
            max_end_day <- end_data$max_date
            
            # Ensure start_day and end_day are valid within the respective months
            if (!is.na(start_day) && !is.na(end_day) && start_year == end_year && start_month == end_month && start_day > end_day) {
                showNotification("Start day cannot be after end day.", type = "error", duration = 5, closeButton = TRUE, id = "centered-notification")
                
                # Handle case where start_day is the last day of the month and end_day is the first day
                if (start_day == max_start_day && end_day == 1) {
                    updateSelectInput(session, "start_day", choices = 1:max_start_day, selected = 1)
                    updateSelectInput(session, "end_day", choices = 1:max_start_day, selected = max_start_day)
                } else{
                    updateSelectInput(session, "end_day", choices = start_day:max_start_day, selected = min(start_day + 1, max_start_day))
                }
                if (start_day > max_start_day) {
                    updateSelectInput(session, "start_day", choices = 1:max_start_day, selected = max_start_day)
                } else if (end_day > max_end_day) {
                    updateSelectInput(session, "end_day", choices = 1:max_end_day, selected = max_end_day)
                    fixed(1)
                }
            } else {
                # Ensure end year doesn't exceed start_year + 1
                max_end_year <- start_year + 1
                if (!is.na(end_year) && end_year > max_end_year) {
                  showNotification("Maximum daily data range is 1 year.", type = "error")
                  updateSelectInput(session, "end_year", choices = start_year:min(max_end_year, latest_data$year), selected = min(max_end_year, latest_data$year))
                } 
                
                
                # Ensure the start and end day selections are valid within the start and end months
                updateSelectInput(session, "start_day", choices = start_data$days, selected = min(start_day, max_start_day))
                if(start_year == end_year && start_month == end_month){
                  updateSelectInput(session, "end_day", choices = start_day:max_end_day, selected = min(end_day, max_end_day))
                } else{
                  updateSelectInput(session, "end_day", choices = 1:max_end_day, selected = min(end_day, max_end_day))
                }
                
            }
        }
        
        # Change frequency check
        if (change_freq() == 1) {
            change_freq(0)
        } else {
            if (fixed() != 0) {
                fixed(0)
            } else {
                handle_city_comparison(city_name, compare_cities)
            }
        }
    })
})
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
    title<- 
    if(show_var() == 0){
      if (data_type == "temperature_max") {
      "Average  Max Temperature"
    } else if (data_type == "temperature_min") {
      "Average Min Temperature"
    } else {
      "Average Rainfall"
    } } else {
      if (data_type == "temperature_max") {
      "Variance  Max Temperature"
    } else if (data_type == "temperature_min") {
      "Variance Min Temperature"
    } else {
      "Variance Rainfall"
    }

    }
    
    y_axis_label <- 
    if(show_var() == 0){
    if (data_type == "temperature_max") {
      "Average Max Temperature (°C)"
    } else if (data_type == "temperature_min") {
      "Average Min Temperature (°C)"
    } else {
      "Average Rainfall (mm)"
    }
    } else {
      if (data_type == "temperature_max") {
      "Variance of Max Temperature (°C)"
    } else if (data_type == "temperature_min") {
      "Variance of Min Temperature (°C)"
    } else {
      "Variance of Rainfall (mm)"
    }
    }
    
    return(list(title = title, y_axis_label = y_axis_label))
  }
  
    ## Function to render the plotly plot
  render_plot <- function(plot, title_prefix, title, y_axis_label, frequency, start_date, end_date) {
    # Ensure start_date and end_date are not NULL and are valid dates
    req(input$data_frequency)
    
    # Check if start_date and end_date are valid and convert if necessary
    if (is.null(start_date) || is.null(end_date)) {
      stop("Start date or end date is missing")
    }
    
    # Convert start_date and end_date to Date objects if they are not already
    start_date <- as.Date(start_date)
    end_date <- as.Date(end_date)
    
    # Determine x-axis labels and tick values based on the frequency
    if (frequency == "daily") {
      
      total_days <- as.numeric(difftime(end_date, start_date, units = "days"))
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
        total_months <- as.numeric(difftime(end_date, start_date, units = "weeks"))
        x_axis_title <- "Month"
        if (total_months < 60){
         # Show monthly labels for more than 3 months
        dates_seq <- seq(start_date, end_date, by = "month")
        tickvals <- dates_seq
        ticktext <- format(dates_seq, "%b-%Y")  # Abbreviated month and year
        } else {
            start_year <- as.numeric(format(start_date, "%Y"))
            end_year <- as.numeric(format(end_date, "%Y"))
            years_seq <- seq(start_year, end_year, by = 1)
            x_axis_title <- "Year"
            tickvals <- years_seq
            ticktext <- years_seq  # Display as yea
        }

    } else if (frequency == "yearly") {
      # Generate sequence of years for yearly frequency
      start_year <- as.numeric(format(start_date, "%Y"))
      end_year <- as.numeric(format(end_date, "%Y"))
       if ((end_year - start_year) > 20 && (end_year - start_year) < 36 ) {
        # Generate labels every 2 years
        years_seq <- seq(start_year, end_year, by = 2)
    }else if((end_year - start_year) > 36){
        years_seq <- seq(start_year, end_year, by = 5)
    } else  {
        # Generate labels for each year
        years_seq <- seq(start_year, end_year, by = 1)
    }
    
      x_axis_title <- "Year"
      tickvals <- years_seq
      ticktext <- years_seq  # Display as year
    } else {
      stop("Invalid frequency provided")
    }
    # Render the plot
    plot %>%
      layout(
        title = paste(title_prefix,title),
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

  # Observe the forecast button click
  observeEvent(input$forecast_btn, {
    show_var(0)
    show_anomaly(0)
    updateActionButton(session, "variance_btn", label = "Show Variance")  
    updateActionButton(session, "anomaly_btn", label = "Show Anomaly")  
    city_name <- selected_city()  # Get the selected city from the reactive variable
    compare_cities <- input$city_compare
    
    # Toggle the forecast state
    if (show_forecast() == 0) {
        show_forecast(1)  # Set to 1 to indicate the forecast should be shown
        updateSelectizeInput(session, "city_compare", selected = character(0))
        updateActionButton(session, "forecast_btn", label = "Hide Forecasted Data")
        
        # Ensure that the city name is not NULL
        req(city_name)
        
        # Dynamic query to get historical data for the selected city and data type
        historical_data_query <- sprintf("
            SELECT date, %s
            FROM daily_weather
            WHERE location = '%s'
            ORDER BY date ASC", input$data_type_line, city_name)
        
        # Execute the query and fetch the historical weather data
        historical_data <- dbGetQuery(db, historical_data_query)
        
        # Check if the data is not NULL and has rows
        req(nrow(historical_data) > 0)
        
        # Ensure the date column is in the correct format
        historical_data$date <- as.Date(historical_data$date)
        
        # Extract years and prepare yearly data for linear regression
        historical_data$year <- as.numeric(format(historical_data$date, "%Y"))
        
        # Dynamically filter and summarize based on the selected data type
        data_type_column <- input$data_type_line  # This should be the selected column (e.g., temperature_max)
        
        # Filter out NA values in the selected data type and year
        yearly_mean_data <- historical_data %>%
            filter(!is.na(.data[[data_type_column]]) & !is.na(year)) %>%
            group_by(year) %>%
            summarize(mean_value = mean(.data[[data_type_column]], na.rm = TRUE))
        
        # Check if yearly_mean_data is empty
        if (nrow(yearly_mean_data) == 0) {
            showNotification("No valid temperature data found for the selected city.", type = "error")
            return()  # Exit if no valid data
        }
        
        # Check if there are enough data points
        if (nrow(yearly_mean_data) < 2) {
            showNotification("Not enough data points to perform forecasting.", type = "error");
            return()  # Exit if not enough data
        }
        
        # Train linear regression model
        model <- lm(mean_value ~ year, data = yearly_mean_data)
        
        # Create a future years data frame for prediction up to the selected forecast year
        forecast_year <- input$forecast_year  # Get the selected forecast year
        future_years <- data.frame(year = seq(max(yearly_mean_data$year), max(yearly_mean_data$year)+100, by = 20))
        future_years$predicted_temp <- predict(model, newdata = future_years)
        
        labels <- generate_title_and_labels(data_type_column)
        title <- labels$title_suffix
        y_label <- labels$y_axis_label
        
        # Render the Plotly graph for forecasting
        output$city_plot <- renderPlotly({
            plot_ly() %>%
                add_trace(data = yearly_mean_data, x = ~year, y = ~mean_value, type = "scatter", mode = "markers", name = "Historical Data", marker = list(color = 'blue')) %>%
                add_trace(data = future_years, x = ~year, y = ~predicted_temp, type = "scatter", mode = "markers+lines", name = "Forecasted Data", marker = list(color = 'red')) %>%
                layout(title = paste("Forecast", title),
                       xaxis = list(title = "Year"),
                       yaxis = list(title = y_label),
                       showlegend = TRUE)
        })
        
        shinyjs::runjs('
            $("#mini-window").css("width", "750px")
            $("#city_plot").css("width", "730px")
        ')
        
    } else {
        show_forecast(0)  # Set to 0 to hide forecasted data
        updateActionButton(session, "forecast_btn", label = "Show Forecasted Data")
        output$city_plot <- renderPlotly(NULL)  # Clear the plot if forecast is hidden
        handle_city_comparison(selected_city(), input$city_compare)
    }
  })

 observeEvent(input$anomaly_btn, {
  show_var(0)
  show_forecast(0)
  updateActionButton(session, "variance_btn", label = "Show Variance")  
  updateActionButton(session, "forecast_btn", label = "Show Forecast") 
  # Check if anomaly detection should be enabled
  if (show_anomaly() == 0) {
    show_anomaly(1)  # Set to 1 to indicate the anomaly detection should be shown
    updateSelectizeInput(session, "city_compare", selected = character(0))
    updateActionButton(session, "anomaly_btn", label = "Hide Anomaly Detection")
    
    latest_data <- latest()
    # Get the latest available data year and month from your `latest_data` reactive or variable
    latest_year <- as.numeric(latest_data$year)
    latest_month <- as.numeric(latest_data$month)
    
    # Define the date range based on the frequency
    if (input$data_frequency == "daily") {
      # Daily frequency is limited to 1 year
      start_date <- sprintf("%s-01-01", 1940)
      end_date <- sprintf("%s-%02d-%02d", latest_year, latest_month, 28)  # Assuming 28 as a safe end day for the current month
      
      
    } else if (input$data_frequency == "monthly") {
      # Monthly frequency is limited to 5 years
      start_date <- sprintf("%s-01-01", 1940)
      end_date <- sprintf("%s-%02d-01", latest_year, latest_month)
      
    } else {
      # Invalid frequency
      showNotification("Anomaly detection is only available for daily or monthly data.", type = "error")
      return()
    }
    
    # Ensure a city is selected
    city_name <- selected_city()
    req(city_name)
    
    # Construct query based on the selected data type
    group_by_column <- switch(input$data_frequency,
                              "daily" = "DATE(date)",
                              "monthly" = "DATE_FORMAT(date, '%Y-%m')")

    anomaly_query <- sprintf("
      SELECT location, 
      %s as time_period, 
      AVG(%s) as data_value 
      FROM daily_weather 
      WHERE location = '%s' 
      AND date BETWEEN '%s' AND '%s' 
      GROUP BY location, time_period", 
      group_by_column, input$data_type_line, city_name, start_date, end_date)

    result <- dbGetQuery(db, anomaly_query)
    print
    # Ensure that data is available
    req(nrow(result) > 0)

    # Detect anomalies based on the selected data type
    if (input$data_type_line == "temperature_max") {
      result$z_score <- (result$data_value - mean(result$data_value, na.rm = TRUE)) / sd(result$data_value, na.rm = TRUE)
      df_outliers <- result[result$z_score > 3, ]  # Detect extreme high temperature days
      if (nrow(df_outliers) > 0) {
        
        # Create the plot
        plot <- plot_ly() %>%
          add_trace(
            x = df_outliers$time_period,
            y = df_outliers$data_value,
            type = "scatter",
            mode = "markers",
            marker = list(color = "red"),
            name = "Extreme Heat Days"
          ) %>%
          layout(
            title = "Extreme Heat Days Anomalies",  # Set plot title
            xaxis = list(
              title = "Date",  # Label for the x-axis
              tickvals = seq(1940, 2024, by = 10),  # Use the custom tick values
              ticktext = seq(1940, 2024, by = 10),  # Display the years as tick text
              tickangle = -45  # Rotate tick labels for better readability
            ),
            yaxis = list(
              title = "Max Temperature (°C)"  # Label for the y-axis
            )
          )
        output$city_plot <- renderPlotly(plot)
      } else {
        showNotification("No extreme heat days detected.", type = "warning")
        show_anomaly(0)
        updateActionButton(session, "anomaly_btn", label = "Show Anomalies")
        output$city_plot <- renderPlotly(NULL)  # Clear the plot if no anomalies found
        handle_city_comparison(selected_city(), input$city_compare)
      }
      
    } else if (input$data_type_line == "temperature_min") {
      result$z_score <- (result$data_value - mean(result$data_value, na.rm = TRUE)) / sd(result$data_value, na.rm = TRUE)
      df_outliers <- result[result$z_score < -3, ]  # Detect extreme cold days
            
      if (nrow(df_outliers) > 0) {
        plot <- plot_ly() %>%
          add_trace(
            x = df_outliers$time_period,
            y = df_outliers$data_value,
            type = "scatter",
            mode = "markers",
            marker = list(color = "purple"),
            name = "Extreme Cold Days"
          )%>%
            layout(
              title = "Extreme Cold Days Anomalies",  # Set plot title
              xaxis = list(
                title = "Date",  # Label for the x-axis
                tickvals = seq(1940, 2024, by = 10),  # Use the custom tick values
                ticktext = seq(1940, 2024, by = 10),  # Display the years as tick text
                tickangle = -45  # Rotate tick labels for better readability
              ),
              yaxis = list(
                title = "Min Temperature (°C)"  # Label for the y-axis
              )
            )
        output$city_plot <- renderPlotly(plot)
      } else {
        showNotification("No extreme cold days detected.", type = "warning")
        show_anomaly(0)
        updateActionButton(session, "anomaly_btn", label = "Show Anomalies")
        output$city_plot <- renderPlotly(NULL)
        handle_city_comparison(selected_city(), input$city_compare)
      }
      
    } else if (input$data_type_line == "rainfall") {
      result$z_score <- (result$data_value - mean(result$data_value, na.rm = TRUE)) / sd(result$data_value, na.rm = TRUE)
      df_outliers <- result[result$z_score > 3, ]  # Detect extreme rainfall (floods)

      if (nrow(df_outliers) > 0) {
        plot <- plot_ly() %>%
          add_trace(
            x = df_outliers$time_period,
            y = df_outliers$data_value,
            type = "scatter",
            mode = "markers",
            marker = list(color = "blue"),
            name = "Flood Days"
          ) %>%
            layout(
              title = "Flood Days Anomalies",  # Set plot title
              xaxis = list(
                title = "Date",  # Label for the x-axis
                tickangle = -45,  # Rotate tick labels for better readability
                tickvals = seq(1940, 2024, by = 10),  # Use the custom tick values
                ticktext = seq(1940, 2024, by = 10)  
              ),
              yaxis = list(
                title = "Min Temperature (°C)"  # Label for the y-axis
              )
            )
        output$city_plot <- renderPlotly(plot)
      } else {
        showNotification("No flood anomalies detected.", type = "warning")
        show_anomaly(0)
        updateActionButton(session, "anomaly_btn", label = "Show Anomalies")
        output$city_plot <- renderPlotly(NULL)
        handle_city_comparison(selected_city(), input$city_compare)
      }
    }
  } else {
    # Reset the anomaly detection and button label
    show_anomaly(0)
    updateActionButton(session, "anomaly_btn", label = "Show Anomaly Detection")
    output$city_plot <- renderPlotly(NULL)
    handle_city_comparison(selected_city(), input$city_compare)
  }
})

  # Function to handle the comparison between cities
  handle_city_comparison <- function(city_name, compare_cities) {
    latest_data <- latest()
    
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
    change_frequency <- change_freq()
    
    if (change_frequency == 1){
      if (input$data_frequency == "daily") {
        # Ensure latest_data$year is numeric before using in arithmetic operations
        start_date <- sprintf("%s-%02d-%02d", as.numeric(latest_data$year), 1, 1)
        end_date <- sprintf("%s-%02d-%02d", as.numeric(latest_data$year), 1, 31)
      } else if (input$data_frequency == "monthly") {
        # For monthly, use the first day of the month and format as "YYYY-MM-01"
        start_date <- sprintf("%s-%02d-01", as.numeric(latest_data$year) - 1, 1)  # Subtract 1 from the numeric year
        end_date <- sprintf("%s-%02d-01", as.numeric(latest_data$year), 1)
      } else if (input$data_frequency == "yearly") {
        # For yearly, use the first day of January and last day of December, formatted as "YYYY-MM-DD"
        start_date <- sprintf("%s-01-01", as.numeric(latest_data$year) - 10)  # Subtract 10 from the numeric year
        end_date <- sprintf("%s-12-31", as.numeric(latest_data$year))
      }
    }
    else {
        # Ensure the input values are converted to numeric properly
    min_year <- min_year()
    max_year <- max_year()

    if (input$data_frequency == "daily") {
        # Ensure the year, month, and day are converted to numeric before doing operations
        start_month <- as.numeric(input$start_month)
        start_day <- as.numeric(input$start_day)
        start_year <- as.numeric(input$start_year)
        
        end_month <- as.numeric(input$end_month)
        end_day <- as.numeric(input$end_day)
        end_year <- as.numeric(input$end_year)

        max_start <- get_days_in_month(start_month, start_year, latest_data)$max_date
        max_end <- get_days_in_month(end_month, end_year, latest_data)$max_date

        # Logic to handle when start_day is greater than end_day, and start_month == end_month, and start_year == end_year
        if (start_day > end_day && start_month == end_month && start_year == end_year) {
            # Case when start_day is the last day of the month and end_day is the first day of the next month
            if (start_day == max_start && end_day == 1) {
                start_day <- 1 
                end_day <- max_end  
                fixed(1)  # Mark as adjusted

            # Case when end_day is the first day of the month, but start_day is not the last day
            } else{
                end_day <- min(max_end, start_day + 1)
                fixed(1)
            }
          }

    # Handle when start_month is greater than end_month and start_year == end_year
    else if (start_month > end_month && start_year == end_year) {
        # Handle the transition from December to January
        if (start_month == 12 && end_month == 1) {
            if (latest_data$year == start_year) {
                new_month <- min(latest_data$month, 2)
            } else {
                new_month <- 2
            }
            start_month <- 1
            end_month <- new_month
            fixed(1)
        } else if (start_month == 12 && start_year!= latest_data$year){
            end_month <- 12
            fixed(1)
        } else if (start_year == latest_data$year) {
          end_month <- min(start_month +1,latest_data$month )
          fixed(1)
        } else {
          end_month <- start_month +1
          fixed(1)
        }
        end_start <- get_days_in_month(start_month, start_year, latest_data)$max_date
        end_day <- get_days_in_month(end_month, end_year, latest_data)$max_date
    }

    # Handle when start_year is greater than end_year
    else if (start_year > end_year) {
        if(start_year == max_year) {
          end_year <- start_year
           fixed(1)
        }else{
          end_year <- min(latest_data$year, start_year + 1)
          fixed(1)
        }
    }

    # Ensure the start and end days are valid based on the maximum days of the months
    if (start_day > max_start) {
        start_day <- max_start
        fixed(1)
    } else if (end_day > max_end) {
        end_day <- max_end
        fixed(1)
    }

    # Format the start date as YYYY-MM-DD
    start_date <- sprintf("%s-%02d-%02d", start_year, start_month, start_day)

    # Ensure the end year does not exceed start_year + 1
    if (end_year > start_year + 1) {
        end_date <- sprintf("%s-%02d-%02d", start_year + 1, end_month, end_day)
        fixed(1)
    } else {
        end_date <- sprintf("%s-%02d-%02d", end_year, end_month, end_day)
    }

} else if (input$data_frequency == "monthly") {
    # Convert to numeric and format as YYYY-MM for monthly frequency
    start_year <- as.numeric(input$start_year)
    start_month <- as.numeric(input$start_month)
    
    end_year <- as.numeric(input$end_year)
    end_month <- as.numeric(input$end_month)

    first <- first()
    if (first == 1){
    # Handle the case when the start_month is greater than end_month in the same year
    if (start_month > end_month && start_year == end_year) {
        # Handle the transition from December to January
        if (start_month == 12 && end_month == 1) {
            if (latest_data$year == start_year) {
                new_month <- min(latest_data$month, 2)
            } else {
                new_month <- 2
            }
            start_month <- 1
            end_month <- new_month
            fixed(1)
        } else if (start_month == 12 && start_year!= latest_data$year){
            end_month <- 12
            fixed(1)
        } else if (start_year == latest_data$year) {
          end_month <- min(start_month +1,latest_data$month )
          fixed(1)
        } else {
          end_month <- start_month +1
          fixed(1)
        }
    }
    # Handle the case when start_year is greater than end_year
    else if (start_year > end_year) {
        if(start_year == max_year) {
          end_year <- start_year
           fixed(1)
        }else{
          end_year <- min(latest_data$year, start_year + 1)
          fixed(1)
        }
    } 
     if (end_year > start_year + 10) {
        end_year <- start_year + 10
        # end_date <- sprintf("%s-%02d-01", start_year + 10, end_month)
        fixed(1)
    } else {
        end_year <- end_year 
        # end_date <- sprintf("%s-%02d-01", end_year, end_month)
    }
    
    }
    first(1)
    # Format the start and end dates as YYYY-MM-DD
    start_date <- sprintf("%s-%02d-01", start_year, start_month)
    end_date <- sprintf("%s-%02d-01", end_year, end_month)

} else if (input$data_frequency == "yearly") {
    # Handle yearly frequency
    start_year <- as.numeric(input$start_year)
    end_year <- as.numeric(input$end_year)

    # Ensure start_year is not greater than end_year
    if (start_year > end_year) {
       if(start_year == max_year) {
          end_year <- start_year
           fixed(1)
        }else{
          end_year <- min(latest_data$year, start_year + 1)
          fixed(1)
        }
    }

    # Format the start and end dates as YYYY-MM-DD
    start_date <- sprintf("%s-01-01", start_year)
    end_date <- sprintf("%s-12-31", end_year)
}

    }     
    group_by_column <- switch(input$data_frequency,
                          "daily" = "DATE(date)",
                          "monthly" = "DATE_FORMAT(date, '%Y-%m')",  # Group by both Year and Month
                          "yearly" = "YEAR(date)")
    all_cities <- unique(c(city_name, compare_cities))
    if (is.null(compare_cities) || length(compare_cities) == 0) {
      title_prefix <- ""
      # Revert to initial size if no comparison
       shinyjs::runjs('
       $("#mini-window").css("width", "600px");  // Set the pop-up window to its initial size
       $("#city_plot").css("width", "580px");  // Set the plot width to its initial size
      ')
      index_graph(1)  # Reset the index for future expansions
      
    } else if (length(compare_cities) == 1 && index_graph() == 1) {
    #   all_cities <- unique(c(city_name, compare_cities))
      title_prefix <- "Comparison of"
      # Expand the pop-up window when there is a comparison
      shinyjs::runjs('
        $("#mini-window").css("width", "750px")
        $("#city_plot").css("width", "730px")
      ')
      index_graph(2)  # Set index to indicate that the pop-up has been expanded
    } else {
    #   all_cities <- unique(c(city_name, compare_cities))
      title_prefix <- "Comparison of"
    } 
    
    # Initialize a fresh plotly object
    plot <- plot_ly()
    
    # Add traces for each city in the comparison
    for (city in all_cities) {
      req(group_by_column, input$data_type_line, city, start_date, end_date)
      if (show_var() == 0) {
          query_data <- sprintf("
            SELECT location,
            %s as time_period,
            AVG(%s) as data_value
            FROM daily_weather
            WHERE location = '%s' 
            AND date BETWEEN '%s' AND '%s'
            GROUP BY location, time_period", 
                                group_by_column, input$data_type_line, city, start_date, end_date)
        
        # If variance is to be shown, get the variance
        } else if (show_var() == 1 && (input$data_frequency != 'daily')) {
          query_data <- sprintf("
            SELECT location,
            %s as time_period,
            VARIANCE(%s) as data_value
            FROM daily_weather
            WHERE location = '%s' 
            AND date BETWEEN '%s' AND '%s'
            GROUP BY location, time_period", 
                                group_by_column, input$data_type_line, city, start_date, end_date)
        }
       
      city_data <- dbGetQuery(db, query_data)

      if (nrow(city_data) > 0) {
        plot <- plot %>%
          add_trace(
            x = city_data$time_period,
            y = city_data$data_value,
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
      render_plot(plot, title_prefix, labels$title, labels$y_axis_label, input$data_frequency, start_date, end_date)
    })
    shinyjs::runjs(' $("#mini-window").css("width", $("#mini-window").prop("scrollWidth") + "100 px"); ')
  }

  observeEvent(input$city_compare, {
  show_var(0)
  show_anomaly(0)
  updateActionButton(session, "variance_btn", label = "Show Variance")  
  updateActionButton(session, "anomaly_btn", label = "Show Anomaly") 
      city_name <- selected_city()  # Get the selected city from the reactive variable
      compare_cities <- input$city_compare
      max_cities <- 5  # Set the maximum number of cities allowed
      
  if (length(compare_cities) > max_cities) {
          showNotification(paste("You can only compare up to", max_cities, "cities."), type = "error")
          updateSelectInput(session, "city_compare", selected = compare_cities[1:max_cities])
  } else if (!is.null(city_name) && !is.null(input$data_type_line)) {
            output$city_plot <- NULL
            handle_city_comparison(city_name, compare_cities)
  } 
})

  
  # Handle close button click
  observeEvent(input$`close-window`, {
    output$city_info <- renderUI({})
    output$mini_window_controls <- renderUI({})
    output$date_filter_ui <- renderUI({})
    output$city_plot <- renderPlotly({})
    index_graph(0)
    pop_up(0)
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

    heatmap_date <- sprintf("%s-%02d-%02d", as.integer(input$heatmap_year), month_num, as.integer(input$heatmap_date))
    query <- sprintf("SELECT location, %s as value FROM daily_weather WHERE date = '%s'", datatype_column, heatmap_date)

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
        labelOptions = labelOptions(
          textsize = "12px",
          direction = "auto"
        ),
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

    observeEvent(c(input$heatmap_month, input$heatmap_year), {      
      # Define latest data
      latest_data <- list(year = 2024, month = 9, day = 29)  # Assume the latest available data includes 'day'

      # Handle the case where the heatmap month is empty when the app first opens
      if (is.null(input$heatmap_month) || input$heatmap_month == "") {
        # Set default month to January
        updateSelectInput(session, "heatmap_month", choices = month.name, selected = "January")
        return() 
      }
      
      if (is.null(input$heatmap_date) || input$heatmap_date == 0) {
        updateSelectInput(session, "heatmap_date", choices = 1:31, selected = 1)
      }

      # Convert month name to month number
      month_num <- match(input$heatmap_month, month.name)
      
      # Get the number of days in the selected month and year
      heatmap_date <- get_days_in_month(month_num, as.numeric(input$heatmap_year), latest_data)
      
      # Update month and date inputs based on whether the selected year is the latest year
      if (as.numeric(input$heatmap_year) != latest_data$year) {
        updateSelectInput(session, "heatmap_month", choices = month.name, selected = input$heatmap_month)
      } else {
        updateSelectInput(session, "heatmap_month", choices = month.name[1:latest_data$month], selected = input$heatmap_month)
      }
      
      # Update date (day) input with the valid range of days for the selected month
      updateSelectInput(session, "heatmap_date", choices = heatmap_date$days, selected = min(input$heatmap_date, heatmap_date$max_date))
    })

    # Automatically update heatmap when inputs change, but only if heatmap is active
    observe({
    req(heatmap_active())  # Only proceed if the heatmap is active
    
    observeEvent(c(input$heatmap_month, input$heatmap_year, input$heatmap_date, input$heatmap_datatype), {
          update_heatmap()
    })
    })
}