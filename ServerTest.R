
if (!require(rsconnect)) install.packages("rsconnect")
if (!require(DBI)) install.packages("DBI")
if (!require(RMySQL)) install.packages("RMySQL")

conn <- dbConnect(RMySQL::MySQL(), dbname = "FIT3161_3163_Proj08", host = "localhost", 
                  username = "root", password = "FIT3161_3163_Proj08")


query <- paste("SELECT * FROM daily_weather WHERE date = '2024-01-04' AND location = 'Sandy Hollow'")
dbGetQuery(conn, query)

print("end")

