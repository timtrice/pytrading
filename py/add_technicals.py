import argparse
import pandas as pd
import yfinance as yf
import ta

from itertools import chain

parser = argparse.ArgumentParser(description = "Retrieve OHLCV Data and add technicals.")

parser.add_argument("-m", "--market", default = "SPY", help = "Market symbol")

parser.add_argument("-f", "--frequency", default = "D1", help = "Data frequency.")

parser.add_argument("-a", "--atr_n", default = 10, help = "ATR Window")

parser.add_argument("-v", "--vsma_n", default = 10, help = "Volume SMA Window")

parser.add_argument("-ef", "--ema_fast_n", default = 9, help = "Fast EMA on Close")

parser.add_argument("-es", "--ema_slow_n", default = 21, help = "Slow EMA on Close")

parser.add_argument("-rsf", "--trs_fast_n", default = 9, help = "Fast EMA on relative price")

parser.add_argument("-rss", "--trs_slow_n", default = 21, help = "Slow EMA on relative price")

parser.add_argument("-rvf", "--trv_fast_n", default = 9, help = "Fast EMA on relative volume")

parser.add_argument("-rvs", "--trv_slow_n", default = 21, help = "Slow EMA on relative volume")

args = parser.parse_args()

def add_technicals(df, args):

    df["pc"] = df.Close - df.Close.shift(1)

    df["atr"] = ta.volatility.AverageTrueRange(high = df.High, 
                                          low = df.Low, 
                                          close = df.Close, 
                                          window = args.atr_n). \
            average_true_range()

    df["tpc"] = df["pc"]/df["atr"]

    df["vsma"] = ta.trend.SMAIndicator(close = df.Close, 
                                       window = args.vsma_n). \
            sma_indicator()
    
    df["tvc"] = df["Volume"]/df["vsma"]

    df["ema_f"] = ta.trend.EMAIndicator(close = df.Close, 
                                          window = args.ema_fast_n). \
            ema_indicator()

    df["ema_s"] = ta.trend.EMAIndicator(close = df.Close, 
                                          window = args.ema_slow_n). \
            ema_indicator()

    return(df)

symbols = {
    "XLB": ("ALB", "AMCR", "APD", "AVY", "BALL", "CE", "CF", "CTVA", "DD",
            "DOW", "ECL", "EMN", "FCX", "FMC", "IFF", "IP", "LIN", "LYB",
            "MLM", "MOS", "NEM", "NUE", "PKG", "PPG", "SEE", "SHW", "VMC",
            "WRK"), 
    "XLC": ("ATVI", "CHTR", "CMCSA", "DIS", "DISH", "EA", "FOX", "FOXA",
            "GOOG", "GOOGL", "IPG", "LUMN", "LYV", "META", "MTCH", "NFLX",
            "NWS", "NWSA", "OMC", "PARA", "T", "TMUS", "TTWO", "VZ", "WBD"), 
    "XLE": ("APA", "BKR", "COP", "CTRA", "CVX", "DVN", "EOG", "EQT", "FANG",
            "HAL", "HES", "KMI", "MPC", "MRO", "OKE", "OXY", "PSX", "PXD",
            "SLB", "TRGP", "VLO", "WMB", "XOM"), 
    "XLF": ("ACGL", "AFL", "AIG", "AIZ", "AJG", "ALL", "AMP", "AON", "AXP",
            "BAC", "BEN", "BK", "BLK", "BRK-B", "BRO", "C", "CB", "CBOE",
            "CFG", "CINF", "CMA", "CME", "COF", "DFS", "FDS", "FITB", "FRC",
            "GL", "GS", "HBAN", "HIG", "ICE", "IVZ", "JPM", "KEY", "L", "LNC",
            "MCO", "MET", "MKTX", "MMC", "MS", "MSCI", "MTB", "NDAQ", "NTRS",
            "PFG", "PGR", "PNC", "PRU", "RE", "RF", "RJF", "SBNY", "SCHW",
            "SIVB", "SPGI", "STT", "SYF", "TFC", "TROW", "TRV", "USB", "WFC",
            "WRB", "WTW", "ZION"), 
    "XLI": ("AAL", "ALK", "ALLE", "AME", "AOS", "BA", "CARR", "CAT", "CHRW",
            "CMI", "CPRT", "CSGP", "CSX", "CTAS", "DAL", "DE", "DOV", "EFX",
            "EMR", "ETN", "EXPD", "FAST", "FBHS", "FDX", "FTV", "GD", "GE",
            "GNRC", "GWW", "HII", "HON", "HWM", "IEX", "IR", "ITW", "J",
            "JBHT", "JCI", "LDOS", "LHX", "LMT", "LUV", "MAS", "MMM", "NDSN",
            "NOC", "NSC", "ODFL", "OTIS", "PCAR", "PH", "PNR", "PWR", "RHI",
            "ROK", "ROL", "RSG", "RTX", "SNA", "SWK", "TDG", "TT", "TXT",
            "UAL", "UNP", "UPS", "URI", "VRSK", "WAB", "WM", "XYL"), 
    "XLK": ("AAPL", "ACN", "ADBE", "ADI", "ADP", "ADSK", "AKAM", "AMAT",
            "AMD", "ANET", "ANSS", "APH", "AVGO", "BR", "CDAY", "CDNS", "CDW",
            "CRM", "CSCO", "CTSH", "DXC", "ENPH", "EPAM", "FFIV", "FIS",
            "FISV", "FLT", "FTNT", "GLW", "GPN", "HPE", "HPQ", "IBM", "INTC",
            "INTU", "IT", "JKHY", "JNPR", "KEYS", "KLAC", "LRCX", "MA", "MCHP",
            "MPWR", "MSFT", "MSI", "MU", "NLOK", "NOW", "NTAP", "NVDA", "NXPI",
            "ON", "ORCL", "PAYC", "PAYX", "PTC", "PYPL", "QCOM", "QRVO",
            "ROP", "SEDG", "SNPS", "STX", "SWKS", "TDY", "TEL", "TER", "TRMB",
            "TXN", "TYL", "V", "VRSN", "WDC", "ZBRA"), 
    "XLP": ("ADM", "BF-B", "CAG", "CHD", "CL", "CLX", "COST", "CPB", "EL",
            "GIS", "HRL", "HSY", "K", "KDP", "KHC", "KMB", "KO", "KR", "LW",
            "MDLZ", "MKC", "MNST", "MO", "PEP", "PG", "PM", "SJM", "STZ",
            "SYY", "TAP", "TSN", "WBA", "WMT"), 
    "XLRE": ("AMT", "ARE", "AVB", "BXP", "CBRE", "CCI", "CPT", "DLR", "EQIX",
            "EQR", "ESS", "EXR", "FRT", "HST", "INVH", "IRM", "KIM", "MAA",
            "O", "PEAK", "PLD", "PSA", "REG", "SBAC", "SPG", "UDR", "VICI",
            "VNO", "VTR", "WELL", "WY"), 
    "XLU": ("AEE", "AEP", "AES", "ATO", "AWK", "CEG", "CMS", "CNP", "D",
            "DTE", "DUK", "ED", "EIX", "ES", "ETR", "EVRG", "EXC", "FE",
            "LNT", "NEE", "NI", "NRG", "PCG", "PEG", "PNW", "PPL", "SO",
            "SRE", "WEC", "XEL"), 
    "XLV": ("A", "ABBV", "ABC", "ABMD", "ABT", "ALGN", "AMGN", "BAX", "BDX",
            "BIIB", "BIO", "BMY", "BSX", "CAH", "CI", "CNC", "COO", "CRL",
            "CTLT", "CVS", "DGX", "DHR", "DVA", "DXCM", "ELV", "EW", "GILD",
            "HCA", "HOLX", "HSIC", "HUM", "IDXX", "ILMN", "INCY", "IQV",
            "ISRG", "JNJ", "LH", "LLY", "MCK", "MDT", "MOH", "MRK", "MRNA",
            "MTD", "OGN", "PFE", "PKI", "REGN", "RMD", "STE", "SYK", "TECH",
            "TFX", "TMO", "UHS", "UNH", "VRTX", "VTRS", "WAT", "WST", "XRAY",
            "ZBH", "ZTS"), 
    "XLY": ("AAP", "AMZN", "APTV", "AZO", "BBWI", "BBY", "BKNG", "BWA",
            "CCL", "CMG", "CZR", "DG", "DHI", "DLTR", "DPZ", "DRI", "EBAY",
            "ETSY", "EXPE", "F", "GM", "GPC", "GRMN", "HAS", "HD", "HLT",
            "KMX", "LEN", "LKQ", "LOW", "LVS", "MAR", "MCD", "MGM", "MHK",
            "NCLH", "NKE", "NVR", "NWL", "ORLY", "PHM", "POOL", "RCL", "RL",
            "ROST", "SBUX", "TGT", "TJX", "TPR", "TSCO", "TSLA", "ULTA",
            "VFC", "WHR", "WYNN", "YUM")
}

sectors = list(symbols.keys())

symbols_concatenated = list(chain(*symbols.values()))

freq = {
    "M1": {
        "period": "max",  # 1d,5d,1mo,3mo,6mo,1y,2y,5y,10y,ytd,max
        "interval": "1m" # 1m,2m,5m,15m,30m,60m,90m,1h,1d,5d,1wk,1mo,3mo
    }, 
    "M5": {
        "period": "10d",
        "interval": "5m", 
    }, 
    "M15": {
        "period": "30d", 
        "interval": "15m"
    }, 
    "M30": {
        "period": "60d", 
        "interval": "30m"
    }, 
    "M60": {
        "period": "730d", 
        "interval": "60m"
    }, 
    "D1": {
        "period": "max", 
        "interval": "1d"
    }
}

#ohlc = yf.download([args.market] + sectors + symbols_concatenated, 
ohlc = yf.download(sectors, 
                   period = freq[args.frequency]["period"], 
                   interval = freq[args.frequency]["interval"], 
                   group_by = "ticker")

ohlc = ohlc. \
    stack(level = 0). \
    rename_axis(['Date', 'Symbol']). \
    reset_index(level = 1)

ohlc = ohlc. \
    groupby("Symbol", as_index = True, group_keys = True). \
    apply(add_technicals, args = args)

ohlc = ohlc.reset_index(level = 0, drop = True)

ohlc.to_pickle("~/Projects/trading/data/ohlc_" + args.frequency + ".pkl")
