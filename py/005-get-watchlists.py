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
r = client.get_watchlists_for_single_account(os.environ.get("TDA_IND_ACCOUNT"))

#' If status code is not 200, stop
assert r.status_code == 200, r.raise_for_status()

#' Sort watchlists by name
watchlists = sorted(r.json(), key = lambda item: item["name"])

watchlists = pd.json_normalize(
  watchlists, 
  record_path = ["watchlistItems"], 
  meta = ["name", "watchlistId", "accountId"]
)
