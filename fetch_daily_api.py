import mysql.connector #pip install mysql-connector-python
from datetime import datetime, timedelta
import requests
import pandas as pd





db = mysql.connector.connect(
    host = "localhost",
    user = "root",
    password = "FIT3161_3163_Proj08",
    database = "FIT3161_3163_Proj08" #when running locally for the first time COMMENT this line out and uncomment/run the line below: cursor.execute("CREATE DATABASE FIT3161_3163_Proj08")
)
cursor = db.cursor()

start_date = (datetime.today() - timedelta(2)).strftime('%Y-%m-%d') # after 2 days rain data is available. Can reduce to 1 day for just temperature and no rain
def fetch_daily_data(latitude, longitude):

    url = f"https://archive-api.open-meteo.com/v1/archive?latitude={latitude}&longitude={longitude}&daily=temperature_2m_max,temperature_2m_min,rain_sum&timezone=auto&start_date={start_date}&end_date={start_date}"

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



i = 0
print(i, '%')
for index, row in dfLocations.iterrows():

    weather_data = fetch_daily_data(row['Latitude'], row['Longitude'])
    sql_stmt = "INSERT INTO daily_weather (date, location,temperature_max,temperature_min,rainfall) VALUES " \
               + str((weather_data['daily']['time'],row['Official Name Local Government Area'], weather_data['daily']['temperature_2m_max'], weather_data['daily']['temperature_2m_min'], weather_data['daily']['rain_sum']))

    print(sql_stmt) #testing
    #cursor.execute(sql_stmt); #will actually insert into database

    if int(index*100/len(dfLocations)) != i:
        i = int(index*100/len(dfLocations))
        print(i, '%')
#db.commit()
end_time = datetime.now().time()
print(end_time)
print(start_time, end_time)