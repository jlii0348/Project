#some test text
import openmeteo_requests
import requests_cache
import pandas as pd
from retry_requests import retry
import json
import mysql.connector #pip install mysql-connector-python
from datetime import datetime, timedelta
import requests
import time

'''
NOTE: RUN "Localhost_Database_Initialisation" FIRST BEFORE EXECUTING THIS FILE
'''

db = mysql.connector.connect(
    host = "3.25.92.96",
    user = "ds_08", #edit to your MySQL username
    password = "ds_08" #Edit to your MySQL password
    ,database = "FIT3161_3163_Proj08"
)

cursor = db.cursor()


def fetch_historical_data(latitude, longitude,start_date=None, end_date=None):
    if start_date is None:
        start_date = (datetime.today() - timedelta(1)).strftime('%Y-%m-%d')
    if end_date is None:
        end_date = (datetime.today() - timedelta(1)).strftime('%Y-%m-%d')


    url = f"https://archive-api.open-meteo.com/v1/archive?latitude={latitude}&longitude={longitude}&daily=temperature_2m_max,temperature_2m_min,rain_sum&timezone=auto&start_date={start_date}&end_date={end_date}"

    response = requests.get(url)
    if response.status_code == 200:
        return response.json()
    else:
        print(response.text)
        if "minutely" in response.text.lower():
            print("waiting for a minute...")
            time.sleep(60+2)
            return None
        elif "hourly" in response.text.lower():
            print("waiting for an hour...")
            time.sleep((60*60)+2)
            return None
        elif "daily" in response.text.lower():
            print("waiting for a day...")
            time.sleep((24*(60*60))+2)
            return None
        else:
            exit()



#weather_data = fetch_historical_data(-36.01193158762528, 148.786320441595, '2024-07-30')
#print(weather_data['daily'])
#df = pd.DataFrame.from_dict(weather_data['daily'])
#print(df)
#print(weather_data)


dfLocations = pd.read_csv('georef-australia-local-government-area@public.csv', sep = ';')
dfLocations[['Latitude', 'Longitude']] = dfLocations['Geo Point'].str.split(', ', expand=True)
dfLocations['Latitude'] = dfLocations['Latitude'].astype(float)
dfLocations['Longitude'] = dfLocations['Longitude'].astype(float)


'''sql_stmt = "SELECT DISTINCT location FROM daily_weather"
cursor.execute(sql_stmt)
locations = cursor.fetchall()
#Extract the results into a list (flattening the tuples)
location_list = [row[0] for row in locations]


#print(dfLocations.iloc[1])



print(len(dfLocations[~dfLocations['Official Name Local Government Area'].str.replace("'", "").isin(location_list)]))

dfLocations = dfLocations[~dfLocations['Official Name Local Government Area'].str.replace("'", "").isin(location_list)]
'''

#print(dfLocations['Official Name Local Government Area'])

# During localhost testing for using a sample size to reduce runtime


#DATABASE INSERTION
'''weather_data = fetch_historical_data(-37.8107, 144.944,"2024-09-30", "2024-10-05")
print(weather_data)'''


start_time = datetime.now().time()
print(start_time)
t = 0
print(t, '%')
for index, row in dfLocations.iterrows():

    weather_data = fetch_historical_data(row['Latitude'], row['Longitude'],"1940-01-01", "2024-09-15")
    while weather_data == None:
        weather_data = fetch_historical_data(row['Latitude'], row['Longitude'],"1940-01-01", "2024-09-15")


    print(index, row['Official Name Local Government Area'])
    sql_stmt = "INSERT INTO daily_weather (date, location, longitude, latitude, temperature_max, temperature_min, rainfall) VALUES "
    values = []

    for i in range(len(weather_data['daily']['time'])):

        location = row['Official Name Local Government Area'] = row['Official Name Local Government Area'].replace("'", "") if row['Official Name Local Government Area'] is not None else 'NULL'
        latitude = row['Latitude'] if row['Latitude'] is not None else 'NULL'
        longitude = row['Longitude'] if row['Longitude'] is not None else 'NULL'
        temperature_max = weather_data['daily']['temperature_2m_max'][i] if weather_data['daily']['temperature_2m_max'][
                                                                                i] is not None else 'NULL'
        temperature_min = weather_data['daily']['temperature_2m_min'][i] if weather_data['daily']['temperature_2m_min'][
                                                                                i] is not None else 'NULL'
        rainfall = weather_data['daily']['rain_sum'][i] if weather_data['daily']['rain_sum'][i] is not None else 'NULL'

        values.append(
            f"('{weather_data['daily']['time'][i]}', '{location}', {longitude}, {latitude}, {temperature_max}, {temperature_min}, {rainfall})")

    sql_stmt += ", ".join(values) + ";"
    #print(sql_stmt)
    cursor.execute(sql_stmt);
    db.commit()

    if int(index*100/len(dfLocations)) != t:
        t = int(index*100/len(dfLocations))
        print(t, '%')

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





