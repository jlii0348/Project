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
    "))
  ),
  leafletOutput("map", width = "100%", height = "100%")
)



 