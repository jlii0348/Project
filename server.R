if(!require(shiny)) install.packages("shiny", repos = "http://cran.us.r-project.org")
if(!require(shinyalert)) install.packages("shinyalert", repos = "http://cran.us.r-project.org")
if(!require(leaflet)) install.packages("leaflet", repos = "http://cran.us.r-project.org")
if(!require(dpylr)) install.packages("dpylr", repos = "http://cran.us.r-project.org")

au_cities <- read.csv("au.csv")

server <- function(input, output) {
  
  shinyalert(
    title = "Welcome!",
    text = "This map shows major cities with their corresponding names.", #finalise the welcome
    closeOnEsc = FALSE,
    closeOnClickOutside = FALSE,
    html = TRUE,
    showConfirmButton = TRUE,
    confirmButtonText = "Return",
    confirmButtonCol = "#3085d6", #finalise the colour 
    timer = 0,
    animation = TRUE
  )
  
  output$map <- renderLeaflet({
    leaflet(au_cities) %>%
      addTiles() %>%
      addMarkers(
        ~lng, ~lat,
        popup = ~city,
        label = ~city
      )
  })
}

shinyApp(ui = ui, server = server)
