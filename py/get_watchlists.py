from dotenv import load_dotenv

import asyncio
import atexit
import json
import os
import pandas as pd
import sys
import tda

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

async def get_watchlists(account):
  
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

if __name__ == '__main__':

  watchlists = asyncio.run(get_watchlists(os.environ.get("TDA_IND_ACCOUNT")))
