import mysql.connector #pip install mysql-connector-python

'''
This file is for clearing the database during testing
'''

db = mysql.connector.connect(
    host = "localhost",
    user = "root",
    password = "FIT3161_3163_Proj08",
    database = "FIT3161_3163_Proj08" #when running locally for the first time COMMENT this line out and uncomment/run the line below: cursor.execute("CREATE DATABASE FIT3161_3163_Proj08")
)
cursor = db.cursor()

cursor.execute('DELETE FROM daily_weather')
db.commit()