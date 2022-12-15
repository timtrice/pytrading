import asyncio
import atexit
import json
import os
import pandas as pd
import sys
import tda

API_KEY = '6ZR9UQYWESNFIVKRYSCXCC7WAK3HVI8C@AMER.OAUTHAP'
REDIRECT_URI = 'http://localhost:3000'
TOKEN_PATH = 'token.json'
TDA_IND_ACCOUNT = 863954397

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

async def get_instrument(symbol: str) -> None:
  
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

  return(instrument)

async def get_instruments(symbols: list):

  instruments = await asyncio.gather(
    *(get_instrument(symbol) for symbol in symbols))

  instruments = pd.concat(instruments).reset_index(drop = True)
  
  # Close asynchronous client
  await client.close_async_session()

  return(instruments)

if __name__ == '__main__':

  # Verify args["symbols"] is a list. If string, make it a list.
  if not isinstance(args["symbols"], list):
    args["symbols"] = args["symbols"].split()
  
  instruments = asyncio.run(get_instruments(args["symbols"]))
  
