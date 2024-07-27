#some test text
import openmeteo_requests

import requests_cache
import pandas as pd
from retry_requests import retry
from datetime import datetime, timedelta
import requests
import json

def fetch_weather_data(latitude, longitude,start_date=None, end_date=None):
    if start_date is None:
        start_date = datetime.today().strftime('%Y-%m-%d')
    if end_date is None:
        end_date = datetime.today().strftime('%Y-%m-%d')


    url = f"https://archive-api.open-meteo.com/v1/archive?latitude={latitude}&longitude={longitude}&daily=temperature_2m_max,temperature_2m_min,rain_sum&timezone=auto&start_date={start_date}&end_date={end_date}"

    response = requests.get(url)
    if response.status_code == 200:
        return response.json()
    else:
        return f"Error: {response.status_code}"


weather_data = fetch_weather_data(-33.870453, 151.208755, "2024-01-01")

#df = pd.DataFrame.from_dict(weather_data['daily'])
#print(df)

#print(weather_data)

daily_data = weather_data['daily']
for i in range(len(daily_data['time'])):
    date = daily_data['time'][i]
    temp_max = daily_data['temperature_2m_max'][i]
    temp_min = daily_data['temperature_2m_min'][i]
    rainfall = daily_data['rain_sum'][i]
    print(f"Date: {date}, Max Temp: {temp_max}, Min Temp: {temp_min}, Rain: {rainfall}")
