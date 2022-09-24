import atexit
from dotenv import load_dotenv
import json
import os
import pandas as pd
import tda
import time

load_dotenv()

API_KEY = os.environ.get("API_KEY")
REDIRECT_URI = os.environ.get("REDIRECT_URI")
TOKEN_PATH = '/home/timtrice/Projects/trading/token.json'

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
  make_webdriver
)

#' Get watchlists
watchlists = client.get_watchlists_for_single_account(os.environ.get("TDA_IND_ACCOUNT"))

#' If status code is not 200, stop
assert watchlists.status_code == 200, r.raise_for_status()

#' Sort watchlists by name
wl = sorted(watchlists.json(), key = lambda item: item["name"])

#' For every symbol in watchlist go get price_history and add to `wl`
for x in wl:
  for y in x["watchlistItems"]:
    
    symbol = y["instrument"]["symbol"]

    #' Get all 5m intraday data    
    m5 = client.get_price_history_every_five_minutes(
      symbol = symbol,
      need_extended_hours_data = False
    )
    
    df = pd.read_json(m5)
    
    df = pd.json_normalize(df["candles"])
    
    df["datetime"] = pd.to_datetime(df["datetime"], unit = "ms")
    
    df = df.set_index("datetime")
    
    df.to_csv("/home/timtrice/Projects/trading/raw-data/m5/" + symbol + ".csv", encoding = "UTF-8")

    #' Get all daily data
    d1 = client.get_price_history_every_day(
      symbol = symbol, 
      need_extended_hours_data = False
    )
    
    df = pd.read_json(d1)
    
    df = pd.json_normalize(df["candles"])
    
    df["datetime"] = pd.to_datetime(df["datetime"], unit = "ms")
    
    df = df.set_index("datetime")
    
    df.to_csv("/home/timtrice/Projects/trading/raw-data/d1/" + symbol + ".csv", encoding = "UTF-8")
