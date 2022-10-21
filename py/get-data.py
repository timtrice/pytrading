from dotenv import load_dotenv

import datetime
import json
import matplotlib.pyplot as plt
import numpy as np
import os
import pandas as pd
import sys
import tda

load_dotenv()

API_KEY = os.environ.get("API_KEY")
REDIRECT_URI = os.environ.get("REDIRECT_URI")
TOKEN_PATH = '/home/timtrice/Projects/trading/token.json'

# watchlist = "ETFs"
# market = "SPY"
# frequency = "M5"
# atr_n = 10
# vsma_n = 10
# ema_fast_n = 9
# ema_slow_n = 21
# trs_fast_n = 9
# trs_slow_n = 21
# trv_fast_n = 9
# trv_slow_n = 21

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
    make_webdriver, 
    asyncio = True)

async def main():

  details = pd.DataFrame()

  ohlc = {}

  # Get watchlists
  r = await client.get_watchlists_for_single_account(
      os.environ.get("TDA_IND_ACCOUNT")
  )
  
  # If status code is not 200, stop
  assert r.status_code == 200, r.raise_for_status()
  
  watchlists = sorted(r.json(), key = lambda item: item["name"])
  
  watchlists = pd.json_normalize(
      r.json(),
      record_path = ["watchlistItems"],
      meta = ["name", "watchlistId", "accountId"]
  )
  
  watchlists = watchlists.loc[watchlists["name"] == watchlist,]
  
  symbols = watchlists["instrument.symbol"].tolist()
  
  # Add SPY for market relationship analysis
  symbols.append(market)

  for i in range(len(symbols)):

      # Get instrument details
      r = await client.search_instruments(
        symbols[i], 
        projection = client.Instrument.Projection.FUNDAMENTAL
      )
  
      #' If status code is not 200, stop
      assert r.status_code == 200, r.raise_for_status()
  
      instrument = r.json()
  
      instrument = pd.json_normalize(instrument, max_level = 1)
  
      # Remove symbol prefix from column names
      instrument.columns = instrument.columns.str.lstrip(symbols[i] + ".")
      
      # Add instrument details to `details`
      details = pd.concat([details, instrument])
  
      # Get ohlc data
  
      if frequency == "M1":
        r = await client.get_price_history_every_minute(
          symbols[i], 
          need_extended_hours_data = False
        )
      elif frequency == "M5":
        r = await client.get_price_history_every_five_minutes(
          symbols[i], 
          need_extended_hours_data = False
        )
      elif frequency == "M10":
        r = await client.get_price_history_every_ten_minutes(
          symbols[i], 
          need_extended_hours_data = False
        )
      elif frequency == "M15":
        r = await client.get_price_history_every_fifteen_minutes(
          symbols[i], 
          need_extended_hours_data = False
        )
      elif frequency == "M30":
        r = await client.get_price_history_every_thirty_minutes(
          symbols[i], 
          need_extended_hours_data = False
        )
      elif frequency == "D1":
        r = await client.get_price_history_every_day(
          symbols[i], 
          need_extended_hours_data = False
        )
      elif frequency == "W1":
        r = await client.get_price_history_every_week(
          symbols[i], 
          need_extended_hours_data = False
        )
      
      #' If status code is not 200, stop
      assert r.status_code == 200, r.raise_for_status()
  
      candles = pd.json_normalize(
        r.json(), 
        meta = ["symbol"], 
        record_path = ["candles"]
      )
      
      # Convert `datetime` from milliseconds to ymd_hms format
      candles["datetime"] = pd.to_datetime(candles["datetime"], unit = "ms")
      
      # Set timezone to UTC
      candles.datetime = candles.datetime.dt.tz_localize("UTC")
      
      # Convert timezone to EST/EDT
      candles.datetime = candles.datetime.dt.tz_convert("America/New_York")
      
      candles = candles.set_index("datetime")
  
      # Ensure we only have normal market hours data
      candles = candles.between_time("9:30", "16:00")
      
      candles = candles.reset_index(names = ["datetime"])
      
      # Add today's price change from open to close
      candles["pc"] = candles["close"] - candles["open"]
      
      # Calculate true range for ATR
      candles["tr"] = [
        max(tup) for tup in list(
          zip(
            candles["high"] - candles["low"],
            (candles["high"] - candles["close"].shift(1)).abs(),
            (candles["low"]  - candles["close"].shift(1)).abs()
          )
        )
      ]
      
      # Calculate ATR
      candles["atr"] = candles["tr"].ewm(alpha = 1/atr_n, adjust = False).mean()
      
      # Calculate TPC (True Price Change)
      candles["tpc"] = candles["pc"]/candles["atr"]
      
      # Add fast ema.
      candles["ema_f"] = candles["close"].ewm(
        span = ema_fast_n,
        adjust = False
      ).mean()
      
      # Add slow ema
      candles["ema_s"] = candles["close"].ewm(
        span = ema_slow_n,
        adjust = False
      ).mean()
      
      # Add additional variables dependent upon frequency
      if frequency == "W1":
      
        candles["sma40"] = candles["close"].rolling(40).mean()
      
      elif frequency == "D1":
      
        candles["vsma"] = candles["volume"].rolling(vsma_n).mean()
        
        candles["tvc"] = candles["volume"]/candles["vsma"]
        
        # #' Full gap up continuation
        candles["fguc"] = np.logical_and(candles["open"] > candles["high"].shift(1), candles["close"] > candles["open"])
        
        # #' Full gap up reversal
        candles["fgur"] = np.logical_and(candles["open"] > candles["high"].shift(1), candles["close"] < candles["open"])
        
        # #' Full gap down continuation
        candles["fgdc"] = np.logical_and(candles["open"] < candles["low"].shift(1), candles["close"] < candles["open"])
        
        # #' Full gap down reversal
        candles["fgdr"] = np.logical_and(candles["open"] < candles["low"].shift(1), candles["close"] > candles["open"])
        
        # #' Partial gap up continuation
        candles["pguc"] = np.logical_and(candles["open"] > candles["close"].shift(1), candles["open"] < candles["high"].shift(1), candles["close"] > candles["open"])
        
        # #' Partial gap up reversal
        candles["pgur"] = np.logical_and(candles["open"] > candles["close"].shift(1), candles["open"] < candles["high"].shift(1), candles["close"] < candles["open"])
        
        # #' Partial gap down continuation
        candles["pgdc"] = np.logical_and(candles["open"] < candles["close"].shift(1), candles["open"] > candles["low"].shift(1), candles["close"] < candles["open"])
        
        # #' Partial gap down reversal
        candles["pgdr"] = np.logical_and(candles["open"] < candles["close"].shift(1), candles["open"] > candles["low"].shift(1), candles["close"] > candles["open"])
      
      elif frequency in ("M1", "M5", "M10", "M15", "M30"):
        
        vsma = candles.groupby((candles.datetime - candles.datetime.dt.normalize()))["volume"].rolling(vsma_n).mean().reset_index()
        
        vsma = vsma.sort_values(by = ["level_1"])
        
        vsma = vsma.set_index("level_1")
        
        vsma = vsma.rename(columns = {"volume": "vsma"})
        
        vsma = vsma.drop(["datetime"], axis = 1)
        
        candles = candles.join(vsma)
      
        candles["tvc"] = candles["volume"]/candles["vsma"]
  
      ohlc[symbols[i]] = candles
      
  watchlists = watchlists.reset_index(drop = True)
  
  details = details.reset_index(drop = True)
  
  return ({"watchlists": watchlists, "details": details, "ohlc": ohlc})

if __name__ == '__main__':
  import asyncio
  dobj = asyncio.run(main())
