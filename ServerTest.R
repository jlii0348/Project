
if (!require(rsconnect)) install.packages("rsconnect")
if (!require(DBI)) install.packages("DBI")
if (!require(RMySQL)) install.packages("RMySQL")

conn <- dbConnect(RMySQL::MySQL(), dbname = "FIT3161_3163_Proj08", host = "localhost", 
                  username = "root", password = "Cilongokfam221298!")


query <- paste("SELECT * FROM daily_weather")
dbGetQuery(conn, query)

print("end")

