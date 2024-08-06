import mysql.connector #pip install mysql-connector-python
from datetime import datetime, timedelta
import requests
import pandas as pd

db = mysql.connector.connect(
    host = "localhost",
    user = "root",
    password = "Cilongokfam221298!",
    database = "FIT3161_3163_Proj08" #when running locally for the first time COMMENT this line out and uncomment/run the line below: cursor.execute("CREATE DATABASE FIT3161_3163_Proj08")
)
cursor = db.cursor()

def fetch_daily_data(latitude, longitude):

    url = f"https://archive-api.open-meteo.com/v1/archive?latitude={latitude}&longitude={longitude}&daily=temperature_2m_max,temperature_2m_min,rain_sum"

    response = requests.get(url)
    if response.status_code == 200:
        return response.json()
    else:
        return f"Error: {response.status_code}"



weather_data = fetch_daily_data(-36.01193158762528, 148.786320441595)
print(weather_data['daily'])

dfLocations = pd.read_csv('georef-australia-local-government-area@public.csv', sep = ';')
dfLocations[['Latitude', 'Longitude']] = dfLocations['Geo Point'].str.split(', ', expand=True)
dfLocations['Latitude'] = dfLocations['Latitude'].astype(float)
dfLocations['Longitude'] = dfLocations['Longitude'].astype(float)

dfLocations = dfLocations.sample(n=500, random_state=42).reset_index()


start_time = datetime.now().time()
print(start_time)
i = 0
print(i, '%')
# for index, row in dfLocations.iterrows():

#     weather_data = fetch_daily_data(row['Latitude'], row['Longitude'])
    
#     sql_stmt = "INSERT INTO FIT3161_3163_Proj08.daily_weather (date, location,temperature_max,temperature_min,rainfall) VALUES " \
#                + str((weather_data['daily']['time'],row['Official Name Local Government Area'], weather_data['daily']['temperature_2m_max'], weather_data['daily']['temperature_2m_min'], weather_data['daily']['rain_sum']))

#     print(sql_stmt) #testing
#     cursor.execute(sql_stmt); #will actually insert into database

#     if int(index*100/len(dfLocations)) != i:
#         i = int(index*100/len(dfLocations))
#         print(i, '%')

for index, row in dfLocations.iterrows():
    weather_data = fetch_daily_data(row['Latitude'], row['Longitude'])
    
    if weather_data:
        for date, max_temp, min_temp, rain in zip(
                weather_data['daily']['time'], 
                weather_data['daily']['temperature_2m_max'], 
                weather_data['daily']['temperature_2m_min'], 
                weather_data['daily']['rain_sum']):
            
            sql_stmt = "INSERT INTO FIT3161_3163_Proj08.daily_weather (date, location, temperature_max, temperature_min, rainfall) VALUES (%s, %s, %s, %s, %s)"
            values = (date, row['Official Name Local Government Area'], max_temp, min_temp, rain)
            cursor.execute(sql_stmt, values)

    if int(index * 100 / len(dfLocations)) != i:
        i = int(index * 100 / len(dfLocations))
        print(i, '%')

db.commit()
end_time = datetime.now().time()
print(end_time)
print(start_time, end_time)