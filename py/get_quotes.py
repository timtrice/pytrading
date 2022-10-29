from dotenv import load_dotenv

import asyncio
import atexit
import json
import os
import pandas
import sys
import tda

load_dotenv()

# args = {
#   "symbols": ["AAPL", "AMD", "NVDA"]
# }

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

async def get_quotes(symbols: list):
  
  await asyncio.sleep(0)
  
  r = await client.get_quotes(symbols)
  
  await client.close_async_session()
  
  return(r.json())
  
if __name__ == '__main__':
  
  if not isinstance(args["symbols"], list):
    args["symbols"] = args["symbols"].split()
  
  quotes = asyncio.run(get_quotes(args["symbols"]))
