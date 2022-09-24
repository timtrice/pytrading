import atexit
from dotenv import load_dotenv
import json
import os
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

symbols = ("AAPL", "AMD")

for x in symbols:
  r = client.get_price_history_every_five_minutes(
    symbol = x, 
    need_extended_hours_data = False
  )

  assert r.status_code == 200, r.raise_for_status()

  with open(x + ".json", "w", encoding = "UTF-8") as f:
    json.dump(r.json(), f, ensure_ascii = False, indent = 4)
    
  print(x + " saved.")

  time.sleep(0.5)

#r= c.get_price_history('AAPL',
#      period_type=client.Client.PriceHistory.PeriodType.YEAR,
#       period=client.Client.PriceHistory.Period.TWENTY_YEARS,
#       frequency_type=client.Client.PriceHistory.FrequencyType.DAILY,
#       frequency=client.Client.PriceHistory.Frequency.DAILY)


# print(json.dumps(r.json(), indent=4))

#f = pd.read_json(r)

#hlc = pd.json_normalize(df["candles"])

#hlc.info()

#hlc["datetime"] = pd.to_datetime(ohlc["datetime"])
#hlc = ohlc.set_index('datetime')
#pf.plot(ohlc, type = "candle", mav = (3, 5), volume = True, title = "AAPL")

