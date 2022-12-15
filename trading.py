from dotenv import load_dotenv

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

load_dotenv()

def make_webdriver():

    # Import selenium here because it's slow to import
    from selenium import webdriver

    driver = webdriver.Chrome()
    atexit.register(lambda: driver.quit())
    return driver

def create_client():
      
    # Create a new client
    client = tda.auth.easy_client(
        api_key = os.environ.get("API_KEY"),
        redirect_uri = os.environ.get("REDIRECT_URI"),
        token_path = 'token.json',
        webdriver_func = make_webdriver, 
        asyncio = True)
    
    return(client)

async def get_instrument(symbol: str) -> None:

  client = create_client()
  
  await asyncio.sleep(0)
  
  # Get instrument data from TDA-API
  r = await client.search_instruments(
    symbol, 
    projection = client.Instrument.Projection.SYMBOL_SEARCH
  )

  # If status code is not 200, stop
  assert r.status_code == 200, r.raise_for_status()
  
  instrument = r.json()

  instrument = pd.json_normalize(instrument, max_level = 1)

  # Remove symbol prefix from column names
  instrument.columns = instrument.columns.str.lstrip(symbol + ".")

  # Close asynchronous client
  await client.close_async_session()

  return(instrument)

async def get_instruments(symbols: list):

  instruments = await asyncio.gather(
    *(get_instrument(symbol) for symbol in symbols))

  instruments = pd.concat(instruments).reset_index(drop = True)
  
  return(instruments)

async def get_ohlc(symbol: str, 
                   start_date: datetime, 
                   end_date: datetime, 
                   frequency: str) -> None:

  client = create_client()
  
  # If start_date is not None and is not a datetime.datetime
  # object, convert to one.
  if not start_date is None:
    if not isinstance(start_date, datetime.datetime):
      start_date = datetime.datetime.strptime(
        str(start_date), "%Y-%m-%d")

  # Same as above for end_date
  if not end_date is None:
    if not isinstance(end_date, datetime.datetime):
      end_date = datetime.datetime.strptime(
        str(end_date), "%Y-%m-%d")

  # Get ohlc data
  if frequency == "M1":
    r = await client.get_price_history_every_minute(
      symbol, 
      start_datetime = start_date,
      end_datetime = end_date,
      need_extended_hours_data = False
    )
  elif frequency == "M5":
    r = await client.get_price_history_every_five_minutes(
      symbol, 
      start_datetime = start_date,
      end_datetime = end_date,
      need_extended_hours_data = False
    )
  elif frequency == "M10":
    r = await client.get_price_history_every_ten_minutes(
      symbol, 
      start_datetime = start_date,
      end_datetime = end_date,
      need_extended_hours_data = False
    )
  elif frequency == "M15":
    r = await client.get_price_history_every_fifteen_minutes(
      symbol, 
      start_datetime = start_date,
      end_datetime = end_date,
      need_extended_hours_data = False
    )
  elif frequency == "M30":
    r = await client.get_price_history_every_thirty_minutes(
      symbol, 
      start_datetime = start_date,
      end_datetime = end_date,
      need_extended_hours_data = False
    )
  elif frequency == "D1":
    r = await client.get_price_history_every_day(
      symbol, 
      start_datetime = start_date,
      end_datetime = end_date,
      need_extended_hours_data = False
    )
  elif frequency == "W1":
    r = await client.get_price_history_every_week(
      symbol, 
      start_datetime = start_date,
      end_datetime = end_date,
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

  # candles = await add_technicals(candles, args)

  # Close asynchronous client
  await client.close_async_session()
  
  return(candles)

async def add_technicals(candles: pd.DataFrame, frequency, atr_n = 10, 
                         vsma_n = 10, ema_fast_n = 9, ema_slow_n = 21):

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
    alpha = 1/atr_n, adjust = False).mean()
  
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

  if frequency in ("M1", "M5", "M10", "M15", "M30"):
      
    vsma = candles.groupby(
      (candles.datetime - candles.datetime.dt.normalize()))["volume"]. \
        rolling(vsma_n).mean().reset_index()
    
    vsma = vsma.sort_values(by = ["level_1"])
    
    vsma = vsma.set_index("level_1")
    
    vsma = vsma.rename(columns = {"volume": "vsma"})
    
    vsma = vsma.drop(["datetime"], axis = 1)
    
    candles = candles.join(vsma)
  
    candles["tvc"] = candles["volume"]/candles["vsma"]
  
  else: 
    
    candles["vsma"] = candles["volume"].rolling(vsma_n).mean()
    
    candles["tvc"] = candles["volume"]/candles["vsma"]
  
  return (candles)

async def get_watchlists(account: int) -> None:
  
  client = create_client()
  
  await asyncio.sleep(0)

  # Get watchlists
  r = await client.get_watchlists_for_single_account(account)

  # If status code is not 200, stop
  assert r.status_code == 200, r.raise_for_status()

  watchlists = pd.json_normalize(
    r.json(),
    record_path = ["watchlistItems"],
    meta = ["name", "watchlistId", "accountId"])

  # Close asynchronous client
  await client.close_async_session()

  return(watchlists)

async def main(args) -> None:

  watchlists = await get_watchlists(os.environ.get("TDA_IND_ACCOUNT"))

  if args.watchlist != "All":
    watchlists = watchlists[watchlists["name"] == args.watchlist]

  symbols = list(watchlists["instrument.symbol"])

  symbols.append(args.market)

  # tmp_instruments = []

  # n = 500

  # x = [symbols[i:i + n] for i in range(0, len(symbols), n)]

  # for i in range(len(x)):

  #   tmp_instruments.append(await asyncio.gather(
  #     get_instruments(x[i])))

  #   if i < len(x): time.sleep(60)

  # if len(symbols) < 500:

  #   x = [l[i:i + n] for i in range(0, len(l), n)]

  #   tmp_instruments = await asyncio.gather(
  #     *(get_instrument(symbol) for symbol in symbols))
  
  # else: 

  #   tmp_instruments = []

  #   for symbol in symbols:

  #     tmp_instruments.append(await get_instrument(symbol))

  #     time.sleep(0.5)

  # instruments = pd.concat(tmp_instruments).reset_index(drop = True)

  n = 120

  x = [symbols[i:i + n] for i in range(0, len(symbols), n)]

  tmp_ohlc = []
  
  for i in range(len(x)):

    df = await asyncio.gather(
    *(get_ohlc(symbol, 
               args.start_date, 
               args.end_date, 
               args.frequency) for symbol in x[i]))

    if i < len(x): time.sleep(60)
  
  # # Get OHLC data and run the calculations we can.
  # ohlc = await asyncio.gather(
  #   *(get_candles(symbol, args) for symbol in args.symbols)
  # )

  ohlc = pd.concat(tmp_ohlc).reset_index(drop = True)

  
  if len(symbols) < 120:

    tmp_ohlc = await asyncio.gather(
      *(get_ohlc(symbol, 
                args.start_date, 
                args.end_date, 
                args.frequency) for symbol in symbols[1:5]))
  
  else:

    tmp_ohlc = []

    for symbol in symbols:

      print("Processing " + symbol)

      tmp_ohlc.append(await get_ohlc(symbol, 
                                    args.start_date, 
                                    args.end_date, 
                                    args.frequency))

      time.sleep(0.5)

  ohlc = pd.concat(tmp_ohlc).reset_index(drop = True)

  watchlists.to_csv("data/watchlists.csv", index = False)

  ohlc.to_csv("data/ohlc.csv", index = False)
  
  return(watchlists, ohlc)

if __name__ == '__main__':

  parser = argparse.ArgumentParser(
    prog = "Trading", 
    description = "This is the description.", 
    epilog = "This is the epilog")

  parser.add_argument("-wl", "--watchlist", default = "ETFs", type = str, 
                      choices = ["All", "Market", "ETFs", "XLB", "XLC", "XLE", 
                                "XLF", "XLI", "XLK", "XLP", "XLRE", "XLU", 
                                "XLV", "XLY"], 
                      help = "Watchlist containing symbols to process. If " \
                             "--symbols parameter is passed then --watchlist " \
                              "is ignored. Otherwise, all symbols in " \
                              "--watchlist will be processed.")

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

  parser.add_argument("-vsma", "--vsma_n", default = 10, type = int, 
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

  parser.add_argument("-v", "--verbose", action = "store_true", 
                      help = "Verbosity")

  args = parser.parse_args()

  watchlists, ohlc = asyncio.run(main(args))
