if (!require(shiny)) install.packages("shiny", repos = "http://cran.us.r-project.org")
if (!require(leaflet)) install.packages("leaflet", repos = "http://cran.us.r-project.org")
if (!require(shinyjs)) install.packages("shinyjs", repos = "http://cran.us.r-project.org")
if (!require(plotly)) install.packages("plotly", repos = "http://cran.us.r-project.org")
if (!require(shinyWidgets)) install.packages("shinyWidgets", repos = "http://cran.us.r-project.org")

# source("mini_pop_up.R")
# Define UI for application
ui <- fluidPage(
  useShinyjs(), # Initialize shinyjs
  tags$head(
    tags$style(HTML("
      html, body {
        width: 100%;
        height: 100%;
        margin: 0;
        padding: 0;
      }
      #map {
        position: absolute;
        top: 0;
        bottom: 0;
        right: 0;
        left: 0;
        width: 100%;
        height: 100%;
      }
      .leaflet-top.leaflet-left {
        z-index: 1000;
      }
      .leaflet-control-container .leaflet-top {
        display: flex;
        align-items: center;
      }
      .search-container {
        display: flex;
        align-items: center;
        margin-left: 50px; /* Adjust this value as needed */
      }
      .search-container .form-control {
        width: 200px; /* Adjust width as needed */
        border-top-right-radius: 0;
        border-bottom-right-radius: 0;
      }
      .search-container .btn {
        border-top-left-radius: 0;
        border-bottom-left-radius: 0;
        margin-left: -68px; /* Move button closer to the input field */
        margin-top: -15px; /* Move button closer to the input field */
        padding: 6px 10px; /* Adjust padding for better alignment */
      }

      .heatmap-container {
        display: flex;
        flex-direction: column;
        align-items: flex-end;
        margin-right: 10px; /* Adjust this value as needed */
      }
      .heatmap-container .form-control {
        width: 20px; /* Adjust width to fit content */
        margin-bottom: 0px; /* Add spacing between elements */
      }
      .heatmap-container .btn {
        padding: 6px px; /* Adjust padding for better alignment */
        margin-top: -10px; /* Move button upwards */
      }
      .date-input-container {
        display: flex;
        width: 350px;
        gap: 10px; /* Space between month and year select inputs */
        margin-bottom: 0px; /* Add spacing between elements */
        margin-top : -10px;
      }
      .date-input-container .form-control {
        width: 100px; /* Adjust width to fit content */
      }
      .heatmap-toggle-container {
        display: flex;
        justify-content: flex-end; /* Aligns the toggle to the right */
        width: 100%; /* Ensure the container takes full width */
        text-align: right; /* Align content inside to the right */
        margin-top: -10px; /* Add some space between the year input and the toggle */
      }
      #mini-window {
        position: absolute;
        max-height: 90%;
        top: 100%;
        left: 50%;
        transform: translate(-50%, -5%);
        width: 700px;
        background-color: white;
        padding: 10px;
        box-shadow: 0 4px 8px rgba(0, 0, 0, 0.1);
        z-index: 1001;
        border-radius: 5px;
        display: none;
        overflow: auto;
        transition: width 0.5s ease;
      }
      #close-window {
        position: absolute;
        top: 5px;
        right: 5px;
        background-color: transparent;
        border: none;
        font-size: 16px;
        color: #999;
        cursor: pointer;
      }
      #shiny-notification-panel {
        position: fixed;
        top: 80%;
        left: 50%;
        transform: translate(-50%, -50%);
        z-index: 9999;  /* Ensures it's above all other elements */
        max-width: 300px;
      }
      .shiny-notification {
        text-align: center;  /* Center the text in the notification */
        font-size: 16px;
        padding: 10px;
        border-radius: 8px;
        box-shadow: 0px 4px 8px rgba(0, 0, 0, 0.1);
      }
    "))
  ),
  leafletOutput("map", width = "100%", height = "100%"),
  
  # Search box in the top left
  absolutePanel(
    top = 10, left = 10, draggable = TRUE,
    div(
      class = "search-container",
      selectizeInput("city", NULL, choices = NULL, options = list(placeholder = "Search for cities...")),
      actionButton("search", label = NULL, icon = icon("search"))
    )
  ),
  
  # Heatmap controls in the top right
  absolutePanel(
    top = 10, right = 10, draggable = TRUE,
    div(
      class = "heatmap-container",
      selectInput("heatmap_datatype", NULL,
                  choices = c("Average Max Temperature" = "temperature_max", "Average Min Temperature" = "temperature_min", "Average Rainfall" = "rainfall")
      ),
      div(
        class = "date-input-container",
        selectInput("heatmap_year", NULL,
                    choices = 2014:2024, selected =2024
        ),
        selectInput("heatmap_month", NULL,
                    choices = month.name[1:9], selected = 1
        ),
        selectInput("heatmap_date", NULL,
                    choices = 1:31, selected = 1
        ),
      ),
      div(
        class = "heatmap-toggle-container",
        switchInput(inputId = "heatmap_toggle", label = "Heatmap", onLabel = "Hide", offLabel = "Show")
      )
    )
  ),
  
  # Mini window for displaying city information and comparison options
  absolutePanel(
    id = "mini-window",
    top = 100,
    actionButton("close-window", "x", class = "btn-close"),
    h4("City Information"),
    htmlOutput("city_info"),
    uiOutput("mini_window_controls"),
    uiOutput("date_filter_ui"),
    plotlyOutput("city_plot"),
    uiOutput("comparison_ui") # Placeholder for dynamic comparison UI
  )
)
