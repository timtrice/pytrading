import pandas as pd
import yfinance as yf
import ta

def my_ATR(df):  
     
    return ta.volatility.AverageTrueRange(  
        high=df.High,
        low=df.Low,
        close=df.Close,
        window=14  
        ).average_true_range()

ohlc = yf.download(("IWM", "QQQ", "SPY"), 
                   period = "max", 
                   interval = "1d", 
                   group_by = "ticker")

ohlc = ohlc.stack(level = 0). \
       rename_axis(["Date", "Symbol"]). \
       reset_index(level = 1)

atr = ohlc. \
      groupby("Symbol", as_index = True). \
      apply(ta.volatility.AverageTrueRange(high = ohlc.High,
                                           low = ohlc.Low,
                                           close = ohlc.Close,
                                           window = 10). \
            average_true_range())

atr = atr.reset_index(level = 0, drop = False)

ohlc = ohlc.merge(ohlc, atr, on = ("Date", "Symbol"))