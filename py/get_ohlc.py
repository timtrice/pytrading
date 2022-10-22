from dotenv import load_dotenv

import asyncio
import atexit
import datetime
import json
import os
import pandas as pd
import sys
import tda

# params = {
#   "symbols": "AAPL",
#   "market": "SPY",
#   "start_datetime": "1970-01-01",
#   "end_datetime": datetime.datetime.today(),
#   "frequency": "D1",
#   "atr_n": 10,
#   "vsma_n": 10, 
  # "ema_fast_n": 9,
  # "ema_slow_n": 21,
  # "trs_fast_n": 9,
  # "trs_slow_n": 21,
  # "trv_fast_n": 9,
  # "trv_slow_n": 21
# }

load_dotenv()

def make_webdriver():

    # Import selenium here because it's slow to import
    from selenium import webdriver

    driver = webdriver.Chrome()
    atexit.register(lambda: driver.quit())
    return driver

# Create a new client
client = tda.auth.easy_client(
    api_key = os.environ.get("API_KEY"),
    redirect_uri = os.environ.get("REDIRECT_URI"),
    token_path = '/home/timtrice/Projects/trading/token.json',
    webdriver_func = make_webdriver, 
    asyncio = True)

async def get_candles(symbol: str, params: dict) -> None:
  
  await asyncio.sleep(0)

  # If start_datetime is not None and is not a datetime.datetime
  # object, convert to one.
  if not params["start_datetime"] is None:
    if not isinstance(params["start_datetime"], datetime.datetime):
      params["start_datetime"] = datetime.datetime.strptime(
        str(params["start_datetime"]), "%Y-%m-%d")

  # Same as above for end_datetime
  if not params["end_datetime"] is None:
    if not isinstance(params["end_datetime"], datetime.datetime):
      params["end_datetime"] = datetime.datetime.strptime(
        str(params["end_datetime"]), "%Y-%m-%d")

  # Get ohlc data
  if params["frequency"] == "M1":
    r = await client.get_price_history_every_minute(
      symbol, 
      start_datetime = params["start_datetime"],
      end_datetime = params["end_datetime"],
      need_extended_hours_data = False
    )
  elif params["frequency"] == "M5":
    r = await client.get_price_history_every_five_minutes(
      symbol, 
      start_datetime = params["start_datetime"],
      end_datetime = params["end_datetime"],
      need_extended_hours_data = False
    )
  elif params["frequency"] == "M10":
    r = await client.get_price_history_every_ten_minutes(
      symbol, 
      start_datetime = params["start_datetime"],
      end_datetime = params["end_datetime"],
      need_extended_hours_data = False
    )
  elif params["frequency"] == "M15":
    r = await client.get_price_history_every_fifteen_minutes(
      symbol, 
      start_datetime = params["start_datetime"],
      end_datetime = params["end_datetime"],
      need_extended_hours_data = False
    )
  elif params["frequency"] == "M30":
    r = await client.get_price_history_every_thirty_minutes(
      symbol, 
      start_datetime = params["start_datetime"],
      end_datetime = params["end_datetime"],
      need_extended_hours_data = False
    )
  elif params["frequency"] == "D1":
    r = await client.get_price_history_every_day(
      symbol, 
      start_datetime = params["start_datetime"],
      end_datetime = params["end_datetime"],
      need_extended_hours_data = False
    )
  elif params["frequency"] == "W1":
    r = await client.get_price_history_every_week(
      symbol, 
      start_datetime = params["start_datetime"],
      end_datetime = params["end_datetime"],
      need_extended_hours_data = False
    )

  # If status code is not 200, stop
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

  candles = await calc_studies(candles, params)

  return(candles)

async def calc_studies(candles: pd.DataFrame, params: dict):

  await asyncio.sleep(0)

  # Calculate change in price from current close to last close.
  candles["pc"] = candles["close"] - candles["close"].shift(1)
  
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
  candles["atr"] = candles["tr"].ewm(
    alpha = 1/params["atr_n"], adjust = False).mean()
  
  # Calculate TPC (True Price Change)
  candles["tpc"] = candles["pc"]/candles["atr"]
  
  # # Add fast ema.
  # candles["ema_f"] = candles["close"].ewm(
  #   span = params["ema_fast_n"],
  #   adjust = False
  # ).mean()
  
  # # Add slow ema
  # candles["ema_s"] = candles["close"].ewm(
  #   span = params["ema_slow_n"],
  #   adjust = False
  # ).mean()

  if params["frequency"] in ("M1", "M5", "M10", "M15", "M30"):
      
    vsma = candles.groupby(
      (candles.datetime - candles.datetime.dt.normalize()))["volume"].rolling(
        params["vsma_n"]).mean().reset_index()
    
    vsma = vsma.sort_values(by = ["level_1"])
    
    vsma = vsma.set_index("level_1")
    
    vsma = vsma.rename(columns = {"volume": "vsma"})
    
    vsma = vsma.drop(["datetime"], axis = 1)
    
    candles = candles.join(vsma)
  
    candles["tvc"] = candles["volume"]/candles["vsma"]
  
  else: 
    
    candles["vsma"] = candles["volume"].rolling(params["vsma_n"]).mean()
    
    candles["tvc"] = candles["volume"]/candles["vsma"]
  
  return (candles)

async def calc_relative(x: pd.DataFrame, y: pd.DataFrame, params: dict):
    
    z = pd.merge(
      x, 
      y[["datetime", "close", "tpc", "tvc"]], 
      how = "left", 
      on = "datetime")

    z["trs"] = z["tpc_x"] - z["tpc_y"]
    
    z["trv"] = z["tvc_x"] - z["tvc_y"]
    
    z = z.drop(["tpc_y", "tvc_y"], axis = 1)
    
    z = z.rename(
      columns = {"close_x": "close", "tpc_x": "tpc", "tvc_x": "tvc", "close_y": "market"})
    
    # z["trs_f"] = z["trs"].ewm(
    #   span = params["trs_fast_n"],adjust = False).mean()
    
    # z["trs_s"] = z["trs"].ewm(
    #   span = params["trs_slow_n"],adjust = False).mean()
    
    # z["trv_f"] = z["trv"].ewm(
    #   span = params["trv_fast_n"],adjust = False).mean()
    
    # z["trv_s"] = z["trv"].ewm(
    #   span = params["trv_slow_n"],adjust = False).mean()
    
    return (z)

async def get_ohlc(params):

  # Verify params["symbols"] is a list. If string, make it a list.
  if not isinstance(params["symbols"], list):
    params["symbols"] = params["symbols"].split()
  
  # Append market to front of list. Will need it to calculate 
  # trs and trv of subsequent symbols.
  params["symbols"].insert(0, params["market"])
  
  # Get OHLC data and run the calculations we can.
  ohlc = await asyncio.gather(
    *(get_candles(symbol, params) for symbol in params["symbols"])
  )
  
  market_df = ohlc[0]
  
  # Remove market from symbols now. Its job is done.
  params["symbols"].remove(params["market"])

  # Now should have all OHLC and calcs but need to add more calculations based 
  # on the relativity of watchlist symbols to the market.
  ohlc = await asyncio.gather(
    *(calc_relative(ohlc[y], ohlc[0], params) for y in range(1, len(ohlc)))
  )
  
  # # Reinsert market dataframe back into list.
  # ohlc.insert(0, market_df)

  ohlc = pd.concat(ohlc).reset_index(drop = True)
  
  ohlc = ohlc[
    ["datetime", "open", "high", "low", "close", "volume", "pc", 
    "tr", "atr", "tpc", "trs", "vsma", "tvc", "trv"]]

  # Close asynchronous client
  await client.close_async_session()

  return(ohlc)

if __name__ == '__main__':

  ohlc = asyncio.run(get_ohlc(params))
