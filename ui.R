if(!require(shiny)) install.packages("shiny", repos = "http://cran.us.r-project.org")
if(!require(leaflet)) install.packages("leaflet", repos = "http://cran.us.r-project.org")

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      html, body {
        width: 100%;
        height: 100%;
        margin: 0;
        padding: 0;
      }
      #map {
        width: 100%;
        height: 100%;
        position: absolute;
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
      .toggle-button {
        margin-left: 10px; /* Adjust margin to separate from search button */
        margin-top: -15px; /* Align vertically with the search button */
        padding: 6px 10px; /* Adjust padding for better alignment */
      }
    "))
  ),

  leafletOutput("map", width = "100%", height = "100%"),

  absolutePanel(top = 10, left = 10, draggable = TRUE,
    div(class = "search-container",
      selectizeInput("city", NULL, choices = NULL, options = list(placeholder = 'Search for cities...')),
      actionButton("search", label = NULL, icon = icon("search")),
      actionButton("toggle_heatmap", label = "Toggle Heatmap", class = "toggle-button")
    )
  )
)


