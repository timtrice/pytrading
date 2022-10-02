import atexit
from dotenv import load_dotenv
import json
import os
import pandas as pd
import sys
import tda

# symbols = sys.argv[1].upper()

# symbols = ["GOOG", "AAPL"]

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

#' Get instrument details
r = client.search_instruments(
  symbols, 
  projection = client.Instrument.Projection.FUNDAMENTAL
)

#' If status code is not 200, stop
assert r.status_code == 200, r.raise_for_status()

details = r.json()

# print(details)

# with open("json.txt", "w", encoding = "UTF-8") as f:
#   json.dump(r.json(), f, ensure_ascii = False, indent = 2)
