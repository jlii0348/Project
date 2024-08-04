#some test text
import openmeteo_requests
import requests_cache
import pandas as pd
from retry_requests import retry
import json
import mysql.connector #pip install mysql-connector-python
from datetime import datetime, timedelta
import requests

db = mysql.connector.connect(
    host = "localhost",
    user = "root",
    password = "FIT3161_3163_Proj08",
    database = "FIT3161_3163_Proj08" #when running locally for the first time COMMENT this line out and uncomment/run the line below: cursor.execute("CREATE DATABASE FIT3161_3163_Proj08")
)

cursor = db.cursor()
'''
#The following 2 lines are required for initial database setup before running insertion. 
cursor.execute("CREATE DATABASE FIT3161_3163_Proj08")
cursor.execute('CREATE TABLE daily_weather (id INT AUTO_INCREMENT PRIMARY KEY, date DATE NOT NULL, location VARCHAR(255) NOT NULL, temperature_max FLOAT, temperature_min FLOAT, rainfall FLOAT)');

#Checks that the table creation was succesfull
cursor.execute("describe daily_weather") 
for i in cursor:
    print(i)
'''


def fetch_historical_data(latitude, longitude,start_date=None, end_date=None):
    if start_date is None:
        start_date = (datetime.today()- timedelta(1)).strftime('%Y-%m-%d')
    if end_date is None:
        end_date = (datetime.today()- timedelta(1)).strftime('%Y-%m-%d')


    url = f"https://archive-api.open-meteo.com/v1/archive?latitude={latitude}&longitude={longitude}&daily=temperature_2m_max,temperature_2m_min,rain_sum&timezone=auto&start_date={start_date}&end_date={end_date}"

    response = requests.get(url)
    if response.status_code == 200:
        return response.json()
    else:
        return f"Error: {response.status_code}"


#weather_data = fetch_historical_data(-36.01193158762528, 148.786320441595, '2024-07-30')
#print(weather_data['daily'])
#df = pd.DataFrame.from_dict(weather_data['daily'])
#print(df)
#print(weather_data)


dfLocations = pd.read_csv('georef-australia-state-suburb.csv', sep = ';')
dfLocations[['Latitude', 'Longitude']] = dfLocations['Geo Point'].str.split(', ', expand=True)
dfLocations['Latitude'] = dfLocations['Latitude'].astype(float)
dfLocations['Longitude'] = dfLocations['Longitude'].astype(float)

#print(dfLocations.iloc[1])
#print(len(dfLocations))


# During localhost testing for using a sample size to reduce runtime
dfLocations = dfLocations.sample(n=500, random_state=42).reset_index()


#DATABASE INSERTION

start_time = datetime.now().time()
print(start_time)
i = 0
print(i, '%')
for index, row in dfLocations.iterrows():

    weather_data = fetch_historical_data(row['Latitude'], row['Longitude'],"2024-01-01","2024-07-30" )
    sql_stmt = "INSERT INTO daily_weather (date, location,temperature_max,temperature_min,rainfall) VALUES "
    for i in range(len(weather_data['daily']['time']) - 1):
        sql_stmt = sql_stmt + str((weather_data['daily']['time'][i], row['Official Name Suburb'],
                                   weather_data['daily']['temperature_2m_max'][i],
                                   weather_data['daily']['temperature_2m_min'][i],
                                   weather_data['daily']['rain_sum'][i])) + ", "
    sql_stmt = sql_stmt + str((weather_data['daily']['time'][i + 1], row['Official Name Suburb'],
                               weather_data['daily']['temperature_2m_max'][i + 1],
                               weather_data['daily']['temperature_2m_min'][i + 1],
                               weather_data['daily']['rain_sum'][i + 1]))

    cursor.execute(sql_stmt);

    if int(index*100/len(dfLocations)) != i:
        i = int(index*100/len(dfLocations))
        print(i, '%')
db.commit()
end_time = datetime.now().time()
print(end_time)
print(start_time, end_time)

#DATAFRAME TESTING
'''start_time = datetime.now().time()
print(start_time)
i = 0
print(i, '%')
for index, row in dfLocations.iterrows():
    weather_data = fetch_historical_data(row['Latitude'], row['Longitude'],"2024-01-01","2024-07-30" )
    if index == 0:
        df = pd.DataFrame.from_dict(weather_data['daily'])
        df['Location'] = row['Official Name Suburb']
    else:
        new_df = pd.DataFrame.from_dict(weather_data['daily'])
        new_df['Location'] = row['Official Name Suburb']
        df = pd.concat([df, new_df], ignore_index=True)
    if int(index*100/len(dfLocations)) != i:
        i = int(index*100/len(dfLocations))
        print(i, '%')
print(df)
end_time = datetime.now().time()
print(end_time)
print(start_time, end_time)'''

'''
daily_data = weather_data['daily']
for i in range(len(daily_data['time'])):
    date = daily_data['time'][i]
    temp_max = daily_data['temperature_2m_max'][i]
    temp_min = daily_data['temperature_2m_min'][i]
    rainfall = daily_data['rain_sum'][i]
    print(f"Date: {date}, Max Temp: {temp_max}, Min Temp: {temp_min}, Rain: {rainfall}")
'''





