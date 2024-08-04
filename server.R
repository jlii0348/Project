if (!require(shiny)) install.packages("shiny", repos = "http://cran.us.r-project.org")
if (!require(shinyalert)) install.packages("shinyalert", repos = "http://cran.us.r-project.org")
if (!require(leaflet)) install.packages("leaflet", repos = "http://cran.us.r-project.org")
if (!require(sf)) install.packages("sf", repos = "http://cran.us.r-project.org")

au_cities <- read.csv("au.csv")
suburb <- st_read("suburb.geojson")

server <- function(input, output) {
  shinyalert(
    title = "Welcome!",
    text = "This map shows major cities with their corresponding names.", # finalise the welcome
    closeOnEsc = FALSE,
    closeOnClickOutside = FALSE,
    html = TRUE,
    showConfirmButton = TRUE,
    confirmButtonText = "Return",
    confirmButtonCol = "#3085d6", # finalise the colour
    timer = 0,
    animation = TRUE
  )

  output$map <- renderLeaflet({
    leaflet(suburb, options = leafletOptions(
      dragging = TRUE, zoomControl = TRUE, minZoom = 4, maxZoom = 6
    )) %>%
      addTiles() %>%
      addPolygons(
        data = suburb,
        # fillColor = "lightblue",
        color = "lightblue",
        weight = 1,
        opacity = 1,
        fillOpacity = 0.5,
        highlightOptions = highlightOptions(
          color = "white", weight = 2,
          bringToFront = TRUE
        ),
        label = ~scc_name,
        labelOptions = labelOptions(
          style = list("color" = "purple"),
          textsize = "12px",
          direction = "auto"
        )
      ) %>%
      setView(lng = 133.7751, lat = -25.2744, zoom = 4) %>%
      setMaxBounds(lng1 = 112.9211, lat1 = -43.6346, lng2 = 153.6397, lat2 = -10.6682)
  })
}

shinyApp(ui = ui, server = server)
