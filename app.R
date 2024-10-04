source("ui.R")
source("server.R")
shinyApp(ui = ui, server = server)
# To set up The app in public
# library(rsconnect)
# rsconnect::setAccountInfo(name='fit3164-ds08',
# 			  token='25E7AEE088D1C2A636FA7AFC9D25B8B2',
# 			  secret='qQdFvB6G5AYqVmJjRvrIbBNKkBicuim/ebhluslD')
# rsconnect::deployApp('/Users/merisaindajang/Desktop/GitHub/FIT3161_3163_Proj08')


