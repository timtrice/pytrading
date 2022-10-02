import atexit
from dotenv import load_dotenv
import json
import numpy as np
import os
import pandas as pd
import sys
import tda
import time

load_dotenv()

symbol = sys.argv[1].upper()

frequency = sys.argv[2].upper()

atr_n = int(sys.argv[3])

vsma_n = int(sys.argv[4])

ema_fast_n = int(sys.argv[5])

ema_slow_n = int(sys.argv[6])

API_KEY = os.environ.get("API_KEY")
REDIRECT_URI = os.environ.get("REDIRECT_URI")
TOKEN_PATH = '/home/timtrice/Projects/trading/token.json'

def make_webdriver():
  
    # Import selenium here because it's slow to import
    from selenium import webdriver

    driver = webdriver.Chrome()
    atexit.register(lambda: driver.quit())
    return driver

# def atr(df, n = 10):

# Create a new client
client = tda.auth.easy_client(
  API_KEY,
  REDIRECT_URI,
  TOKEN_PATH,
  make_webdriver
)

match frequency:
  case "M1":
    ohlc = client.get_price_history_every_minute(symbol = symbol, need_extended_hours_data = False)
  case "M5":
    ohlc = client.get_price_history_every_five_minutes(symbol = symbol, need_extended_hours_data = False)
  case "M10":
    ohlc = client.get_price_history_every_ten_minutes(symbol = symbol, need_extended_hours_data = False)
  case "M15":
    ohlc = client.get_price_history_every_fifteen_minutes(symbol = symbol, need_extended_hours_data = False)
  case "M30":
    ohlc = client.get_price_history_every_thirty_minutes(symbol = symbol, need_extended_hours_data = False)
  case "D1":
    ohlc = client.get_price_history_every_day(symbol = symbol, need_extended_hours_data = False)
  case "W1":
    ohlc = client.get_price_history_every_week(symbol = symbol, need_extended_hours_data = False)

#' If status code is not 200, stop
assert ohlc.status_code == 200, r.raise_for_status()

ohlc = pd.json_normalize(ohlc.json(), meta = ["symbol"], record_path = ["candles"])

ohlc["datetime"] = pd.to_datetime(ohlc["datetime"], unit = "ms")

ohlc.datetime = ohlc.datetime.dt.tz_localize("UTC").dt.tz_convert("America/New_York")

ohlc = ohlc[["datetime", "symbol", "open", "high", "low", "close", "volume"]]

# Add today's price change from open to close
ohlc["pc"] = ohlc["close"] - ohlc["open"]

# Calculate true range for ATR
ohlc["tr"] = [max(tup) for tup in list(zip(ohlc["high"] - ohlc["low"], (ohlc["high"] - ohlc["close"].shift(1)).abs(), (ohlc["low"]  - ohlc["close"].shift(1)).abs()))]

# Calculate ATR
ohlc["atr"] = ohlc["tr"].ewm(alpha = 1/atr_n, adjust = False).mean()

# Calculate TPC (True Price Change)
ohlc["tpc"] = ohlc["pc"]/ohlc["atr"]

# Add fast ema.
ohlc["fast_ema"] = ohlc["close"].ewm(span = ema_fast_n, adjust = False).mean()

# Add slow ema
ohlc["slow_ema"] = ohlc["close"].ewm(span = ema_slow_n, adjust = False).mean()

if frequency == "W1":

  ohlc["sma40"] = ohlc["close"].rolling(40).mean()

elif frequency == "D1":

  ohlc["vsma"] = ohlc["volume"].rolling(vsma_n).mean()
  
  ohlc["tvc"] = ohlc["volume"]/ohlc["vsma"]
  
  ohlc["sma50"] = ohlc["close"].rolling(50).mean()
  
  ohlc["sma100"] = ohlc["close"].rolling(100).mean()
  
  ohlc["sma200"] = ohlc["close"].rolling(200).mean()

  # #' Full gap up continuation
  ohlc["fguc"] = np.logical_and(ohlc["open"] > ohlc["high"].shift(1), ohlc["close"] > ohlc["open"])
  
  # #' Full gap up reversal
  ohlc["fgur"] = np.logical_and(ohlc["open"] > ohlc["high"].shift(1), ohlc["close"] < ohlc["open"])
  
  # #' Full gap down continuation
  ohlc["fgdc"] = np.logical_and(ohlc["open"] < ohlc["low"].shift(1), ohlc["close"] < ohlc["open"])
  
  # #' Full gap down reversal
  ohlc["fgdr"] = np.logical_and(ohlc["open"] < ohlc["low"].shift(1), ohlc["close"] > ohlc["open"])
  
  # #' Partial gap up continuation
  ohlc["pguc"] = np.logical_and(ohlc["open"] > ohlc["close"].shift(1), ohlc["open"] < ohlc["high"].shift(1), ohlc["close"] > ohlc["open"])
  
  # #' Partial gap up reversal
  ohlc["pgur"] = np.logical_and(ohlc["open"] > ohlc["close"].shift(1), ohlc["open"] < ohlc["high"].shift(1), ohlc["close"] < ohlc["open"])
  
  # #' Partial gap down continuation
  ohlc["pgdc"] = np.logical_and(ohlc["open"] < ohlc["close"].shift(1), ohlc["open"] > ohlc["low"].shift(1), ohlc["close"] < ohlc["open"])
  
  # #' Partial gap down reversal
  ohlc["pgdr"] = np.logical_and(ohlc["open"] < ohlc["close"].shift(1), ohlc["open"] > ohlc["low"].shift(1), ohlc["close"] > ohlc["open"])

elif frequency in ("M1", "M5", "M10", "M15", "M30"):
  
  vsma = ohlc.groupby((ohlc.datetime - ohlc.datetime.dt.normalize()))["volume"].rolling(vsma_n).mean().reset_index()
  
  vsma = vsma.sort_values(by = ["level_1"])
  
  vsma = vsma.set_index("level_1")
  
  vsma = vsma.rename(columns = {"volume": "vsma"})
  
  vsma = vsma.drop(["datetime"], axis = 1)
  
  ohlc = ohlc.join(vsma)

  ohlc["tvc"] = ohlc["volume"]/ohlc["vsma"]

ohlc.set_index("datetime")

print(ohlc.tail(n = 20))
