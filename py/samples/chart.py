from tda.auth import easy_client
from tda.client import Client

c = easy_client(
        api_key='6ZR9UQYWESNFIVKRYSCXCC7WAK3HVI8C',
        redirect_uri='https://localhost:3000',
        token_path='/tmp/token.json')

resp = c.get_price_history('AAPL',
        period_type=Client.PriceHistory.PeriodType.YEAR,
        period=Client.PriceHistory.Period.TWENTY_YEARS,
        frequency_type=Client.PriceHistory.FrequencyType.DAILY,
        frequency=Client.PriceHistory.Frequency.DAILY)
assert resp.status_code == httpx.codes.OK
history = resp.json()
