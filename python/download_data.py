# /// script
# requires-python = ">=3.10"
# dependencies = ["yfinance>=0.2.48", "pandas"]
# ///
"""Download daily TSLA prices from Yahoo Finance and save them as a CSV.

Run from the project root:
    uv run python/download_data.py
"""

from pathlib import Path

import pandas as pd
import yfinance as yf

TICKER = "TSLA"
START = "2010-06-29"  # Tesla's first trading day (IPO)
OUT_FILE = Path("data/tsla_daily.csv")


def main() -> None:
    # auto_adjust=False keeps both "Close" (split-adjusted) and "Adj Close"
    # (split- and dividend-adjusted). TSLA pays no dividends, so they match
    # today, but compute returns from adj_close to be safe. Prices are already
    # adjusted for the 5-for-1 (2020) and 3-for-1 (2022) splits.
    prices = yf.download(
        TICKER,
        start=START,
        auto_adjust=False,
        multi_level_index=False,
        progress=False,
    )

    if prices.empty:
        raise SystemExit("No data returned. Check your internet connection.")

    # Drop the current New York trading day: during market hours it is a
    # partial day, and shortly after the close Yahoo may still revise it.
    today_ny = pd.Timestamp.now(tz="America/New_York").normalize().tz_localize(None)
    prices = prices[prices.index < today_ny]

    prices.index.name = "date"
    prices.columns = [c.lower().replace(" ", "_") for c in prices.columns]

    OUT_FILE.parent.mkdir(parents=True, exist_ok=True)
    prices.to_csv(OUT_FILE)

    print(f"Saved {len(prices):,} rows to {OUT_FILE}")
    print(f"Dates: {prices.index.min().date()} to {prices.index.max().date()}")


if __name__ == "__main__":
    main()
