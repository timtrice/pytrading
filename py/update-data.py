from contextlib import closing
from dotenv import load_dotenv
# from itertools import chain
# from urllib.request import urlopen

import atexit
import datetime
# import dateutil
import json
# import numpy as np
import os
# import pandas as pd
import sqlite3
# import sys
import tda

load_dotenv()

API_KEY = os.environ.get("API_KEY")
REDIRECT_URI = os.environ.get("REDIRECT_URI")
TOKEN_PATH = '/home/timtrice/Projects/trading/token.json'

db = r'/home/timtrice/Projects/trading/sqlite/stocks.db'

if os.path.isfile(db):
  conn = sqlite3.connect(db)
  cursor = conn.cursor()
else:
  print("Database does not exist.")
  raise SystemExit

symbol = "SPY"

def make_webdriver():
    # Import selenium here because it's slow to import
    from selenium import webdriver

    driver = webdriver.Chrome()
    atexit.register(lambda: driver.quit())
    return driver


# Create a new client
client = tda.auth.easy_client(
    API_KEY,
    REDIRECT_URI,
    TOKEN_PATH,
    make_webdriver, asyncio=True)


async def main():

  # stocks.instruments: contains basic details of the symbol with cusip being 
  #   the primary key.
  # stocks.d1: contains daily ohlc data for each cusip. 
  # stocks.m5: contains five-minute ohlc data for each cusip.

  # 1. Check if symbol already exists in stocks.instruments

  instrument = cursor.execute(
    "SELECT cusip FROM instruments WHERE symbol = :symbol", 
    {"symbol": symbol}
  ).fetchall()

  if (len(instrument) == 0):

    # Symbol does not exist. Populate instruments.
    
    # Get instrument data from TDA-API
    r = await client.search_instruments(
      symbol, 
      projection = client.Instrument.Projection.SYMBOL_SEARCH
    )

    # If status code is not 200, stop
    assert r.status_code == 200, r.raise_for_status()

    cusip = r.json()[symbol]["cusip"]

    # Insert into instruments
    cursor.execute(
      "INSERT INTO instruments VALUES (?, ?, ?, ?, ?)", 
      (
        cusip, 
        r.json()[symbol]["symbol"], 
        r.json()[symbol]["description"], 
        r.json()[symbol]["exchange"], 
        r.json()[symbol]["assetType"] 
      )
    )

    # Get m5 data
    r = await client.get_price_history_every_five_minutes(
      symbol, 
      need_extended_hours_data = False
    )

    # If status code is not 200, stop
    assert r.status_code == 200, r.raise_for_status()

    # Insert into m5
    for candle in r.json()["candles"]:
      cursor.execute(
        "INSERT INTO m5 VALUES (?, ?, ?, ?, ?, ?, ?)", 
        (cusip, candle["datetime"], candle["open"], candle["high"], 
        candle["low"], candle["close"], candle["volume"] 
        )
      )

    # Get d1 data
    r = await client.get_price_history_every_day(
      symbol, 
      need_extended_hours_data = False
    )

    # If status code is not 200, stop
    assert r.status_code == 200, r.raise_for_status()

    # Insert into d1
    for candle in r.json()["candles"]:
      cursor.execute(
        "INSERT INTO d1 VALUES (?, ?, ?, ?, ?, ?, ?)", 
        (cusip, candle["datetime"], candle["open"], candle["high"], 
        candle["low"], candle["close"], candle["volume"] 
        )
      )


  else:

    # My initial thought is to check the values of instrument versus what is 
    # received to see if there have been any changes. But I don't think this 
    # is really necessary. At most, it should be rare and we can just get 
    # updated price info.

    # Get instrument data from TDA-API
    r = await client.search_instruments(
      symbol, 
      projection = client.Instrument.Projection.SYMBOL_SEARCH
    )

    # If status code is not 200, stop
    assert r.status_code == 200, r.raise_for_status()

    cusip = r.json()[symbol]["cusip"]
    
    last_m5 = cursor.execute(
      "SELECT datetime FROM m5 WHERE cusip = :cusip ORDER BY datetime DESC LIMIT 1", 
      {"cusip": cusip}
    ).fetchall()

    # Get m5 data
    r = await client.get_price_history_every_five_minutes(
      symbol, 
      start_datetime = datetime.datetime.fromtimestamp(last_m5[0][0]//1000).strftime("%Y-%m-%d %H:%M:%S"),
      need_extended_hours_data = False
    )

    # If status code is not 200, stop
    assert r.status_code == 200, r.raise_for_status()

    # Insert into m5
    for candle in r.json()["candles"]:
      cursor.execute(
        "INSERT INTO m5 VALUES (?, ?, ?, ?, ?, ?, ?)", 
        (cusip, candle["datetime"], candle["open"], candle["high"], 
        candle["low"], candle["close"], candle["volume"] 
        )
      )

    # Get d1 data
    r = await client.get_price_history_every_day(
      symbol, 
      need_extended_hours_data = False
    )

    # If status code is not 200, stop
    assert r.status_code == 200, r.raise_for_status()

    # Insert into d1
    for candle in r.json()["candles"]:
      cursor.execute(
        "INSERT INTO d1 VALUES (?, ?, ?, ?, ?, ?, ?)", 
        (cusip, candle["datetime"], candle["open"], candle["high"], 
        candle["low"], candle["close"], candle["volume"] 
        )
      )

  conn.commit()
  
  # Close asynchronous client
  await client.close_async_session()

if __name__ == '__main__':
  import asyncio
  asyncio.run(main())
  
  # Close SQL connection
  with closing(sqlite3.connect(db)) as connection:
      with closing(connection.cursor()) as cursor:
          rows = cursor.execute("SELECT 1").fetchall()
          print(rows)
