import mysql.connector #pip install mysql-connector-python


db = mysql.connector.connect(
    host = "localhost",
    user = "root", #edit to your MySQL username
    password = "FIT3161_3163_Proj08" #Edit to your MySQL password
)

cursor = db.cursor()

cursor.execute("CREATE DATABASE FIT3161_3163_Proj08")
cursor.execute('CREATE TABLE daily_weather (id INT AUTO_INCREMENT PRIMARY KEY, date DATE NOT NULL, location VARCHAR(255) NOT NULL, temperature_max FLOAT, temperature_min FLOAT, rainfall FLOAT)');

cursor.execute("describe daily_weather")
for i in cursor:
    print(i)