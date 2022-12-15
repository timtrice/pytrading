import argparse
import asyncio
import atexit
import datetime
import json
import os
import pandas as pd
import sys
import tda
import time

from itertools import chain

API_KEY = '6ZR9UQYWESNFIVKRYSCXCC7WAK3HVI8C@AMER.OAUTHAP'
REDIRECT_URI = 'http://localhost:3000'
TOKEN_PATH = 'token.json'
TDA_IND_ACCOUNT = 863954397

parser = argparse.ArgumentParser(
  description = "Retrieve OHLCV Data and add technicals.")

parser.add_argument("-s", "--symbols", default = "", type = str, 
                    nargs = "+", 
                    help = "Symbol(s) to process.")

parser.add_argument("-l", "--list", default = "SPY", type = str, 
                    help = "Symbol(s) to process. ")

parser.add_argument("-m", "--market", default = "SPY", type = str, 
                    help = "Market symbol")

parser.add_argument("-b", "--start_date", default = "1970-01-01", 
                    help = "Start date")

parser.add_argument("-e", "--end_date", default = datetime.datetime.today(), 
                    help = "End date")

parser.add_argument("-f", "--frequency", default = "D1", type = str, 
                    help = "Data frequency.")

parser.add_argument("-a", "--atr_n", default = 10, type = int, 
                    help = "ATR Window")

parser.add_argument("-v", "--vsma_n", default = 10, type = int, 
                    help = "Volume SMA Window")

parser.add_argument("-ef", "--ema_fast_n", default = 9, type = int, 
                    help = "Fast EMA on Close")

parser.add_argument("-es", "--ema_slow_n", default = 21, type = int, 
                    help = "Slow EMA on Close")

parser.add_argument("-rsf", "--trs_fast_n", default = 9, 
                    type = int, help = "Fast EMA on relative price")

parser.add_argument("-rss", "--trs_slow_n", default = 21, 
                    type = int, help = "Slow EMA on relative price")

parser.add_argument("-rvf", "--trv_fast_n", default = 9, 
                    type = int, help = "Fast EMA on relative volume")

parser.add_argument("-rvs", "--trv_slow_n", default = 21, 
                    type = int, help = "Slow EMA on relative volume")

args = parser.parse_args()

def make_webdriver():

    # Import selenium here because it's slow to import
    from selenium import webdriver

    driver = webdriver.Chrome()
    atexit.register(lambda: driver.quit())
    return driver

# Create a new client
client = tda.auth.easy_client(
    api_key = API_KEY,
    redirect_uri = REDIRECT_URI,
    token_path = '/home/timtrice/Projects/trading/token.json',
    webdriver_func = make_webdriver, 
    asyncio = True)

async def get_candles(symbol: str, args: dict) -> None:

  await asyncio.sleep(0)

  # If start_date is not None and is not a datetime.datetime
  # object, convert to one.
  if not args.start_date is None:
    if not isinstance(args.start_date, datetime.datetime):
      args.start_date = datetime.datetime.strptime(
        str(args.start_date), "%Y-%m-%d")

  # Same as above for end_date
  if not args.end_date is None:
    if not isinstance(args.end_date, datetime.datetime):
      args.end_date = datetime.datetime.strptime(
        str(args.end_date), "%Y-%m-%d")

  # Get ohlc data
  if args.frequency == "M1":
    r = await client.get_price_history_every_minute(
      symbol, 
      start_datetime = args.start_date,
      end_datetime = args.end_date,
      need_extended_hours_data = False
    )
  elif args.frequency == "M5":
    r = await client.get_price_history_every_five_minutes(
      symbol, 
      start_datetime = args.start_date,
      end_datetime = args.end_date,
      need_extended_hours_data = False
    )
  elif args.frequency == "M10":
    r = await client.get_price_history_every_ten_minutes(
      symbol, 
      start_datetime = args.start_date,
      end_datetime = args.end_date,
      need_extended_hours_data = False
    )
  elif args.frequency == "M15":
    r = await client.get_price_history_every_fifteen_minutes(
      symbol, 
      start_datetime = args.start_date,
      end_datetime = args.end_date,
      need_extended_hours_data = False
    )
  elif args.frequency == "M30":
    r = await client.get_price_history_every_thirty_minutes(
      symbol, 
      start_datetime = args.start_date,
      end_datetime = args.end_date,
      need_extended_hours_data = False
    )
  elif args.frequency == "D1":
    r = await client.get_price_history_every_day(
      symbol, 
      start_datetime = args.start_date,
      end_datetime = args.end_date,
      need_extended_hours_data = False
    )
  elif args.frequency == "W1":
    r = await client.get_price_history_every_week(
      symbol, 
      start_datetime = args.start_date,
      end_datetime = args.end_date,
      need_extended_hours_data = False
    )

  # If status code is not 200, stop
  assert r.status_code == 200, r.raise_for_status()

  candles = pd.json_normalize(
    r.json(), 
    meta = ["symbol"], 
    record_path = ["candles"]
  )

  if candles.empty:
    print(symbol + " is empty.")
  
  # Convert `datetime` from milliseconds to ymd_hms format
  candles["datetime"] = pd.to_datetime(candles["datetime"], unit = "ms")
  
  # Set timezone to UTC
  candles.datetime = candles.datetime.dt.tz_localize("UTC")
  
  # Convert timezone to EST/EDT
  candles.datetime = candles.datetime.dt.tz_convert("America/New_York")

  candles = await calc_studies(candles, args)

  print(candles.info(verbose = True))

  return(candles)

async def calc_studies(candles: pd.DataFrame, args: dict):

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
    alpha = 1/args.atr_n, adjust = False).mean()
  
  # Calculate TPC (True Price Change)
  candles["tpc"] = candles["pc"]/candles["atr"]
  
  # Add fast ema.
  candles["ema_f"] = candles["close"].ewm(
    span = args.ema_fast_n,
    adjust = False
  ).mean()
  
  # Add slow ema
  candles["ema_s"] = candles["close"].ewm(
    span = args.ema_slow_n,
    adjust = False
  ).mean()

  if args.frequency in ("M1", "M5", "M10", "M15", "M30"):
      
    vsma = candles.groupby(
      (candles.datetime - candles.datetime.dt.normalize()))["volume"]. \
        rolling(args.vsma_n).mean().reset_index()
    
    vsma = vsma.sort_values(by = ["level_1"])
    
    vsma = vsma.set_index("level_1")
    
    vsma = vsma.rename(columns = {"volume": "vsma"})
    
    vsma = vsma.drop(["datetime"], axis = 1)
    
    candles = candles.join(vsma)
  
    candles["tvc"] = candles["volume"]/candles["vsma"]
  
  else: 
    
    candles["vsma"] = candles["volume"].rolling(args.vsma_n).mean()
    
    candles["tvc"] = candles["volume"]/candles["vsma"]
  
  return (candles)

async def get_ohlc(args):

  # Get OHLC data and run the calculations we can.
  ohlc = await asyncio.gather(
    *(get_candles(symbol, args) for symbol in args.symbols)
  )

  ohlc = pd.concat(ohlc).reset_index(drop = True)

  # Close asynchronous client
  await client.close_async_session()

  # ohlc = ohlc.rename(columns = {"datetime": "Date", 
  #   "open": "Open", 
  #   "high": "High", 
  #   "low": "Low", 
  #   "close": "Close", 
  #   "volume": "Volume", 
  #   "symbol": "Symbol"})
  
  # ohlc = ohlc.set_index("Date")
  
  # ohlc.to_pickle("~/Projects/trading/data/ohlc.pkl")

  # ohlc.to_csv("~/Projects/trading/data/ohlc.csv")
  
  return(ohlc)

if __name__ == '__main__':
  
  args.symbols = syms

  asyncio.run(get_ohlc(args))
