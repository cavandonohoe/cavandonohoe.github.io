# Annual S&P 500 winner rotation

A hypothetical, fully invested, single-stock portfolio: invest $1,000 after the
1996 ranking, then hold the prior calendar year's best-performing S&P 500
constituent for each of the 30 holding years 1997–2026 (2026 is partial).

## Reproduce

Python 3.11+ with `pip install -r requirements.txt`. Run this directory:

```sh
python fetch_data.py
python -m unittest -v test_backtest
python backtest.py --data-dir data --as-of 2026-12-24
```

The original input hashes are recorded in `results/summary.json`. The public
upstream release is mutable; if the input files have changed, the downloader
refuses to claim the old snapshot has been reproduced. Keep the original files
locally or explicitly run `python fetch_data.py --allow-new-snapshot` after
moving the original data directory aside, then rerun the analysis with a cutoff
in the last holding year. Do not commit raw vendor data. Only the derived annual
and monthly portfolio outputs plus the snapshot manifest are committed; daily
equity CSVs and PNG charts are generated locally.

## Data and method

- Upstream: [Johnbrick123/sp500-data](https://github.com/Johnbrick123/sp500-data),
  point-in-time membership intervals and daily split- and dividend-adjusted
  closes, with historical company identities (suffixes distinguish dead or
  recycled tickers). The source documents its validation and limitations;
  this analysis does not independently audit every price or membership record.
- Selection: at the last trading close of the signal year, use only securities
  in the index on that date. Rank total return from the prior year's last close
  to the signal close, or from the first available tradable close for newly
  listed/spun-off securities (e.g., SNDK in February 2025). No requirement to be
  in the index for the entire signal year. Break exact ties by ticker. Retain
  historical labels, not today's reused tickers. This differs from screens
  that backfill today's index membership or rank only full-year constituents.
- Report all universe and eligible counts; do not rank a stock that has no
  tradable price on the signal date. There is one such observed exclusion,
  BCR-201712 in December 2017, when [BD completed its acquisition of Bard](https://www.sec.gov/Archives/edgar/data/10795/000119312517383523/d517273d8k.htm).
  Missing entire member histories or missing/ halted entries/exits in the
  selected stock halt the backtest instead of treating stale prices as tradable
  or silently dropping the position. The upstream exit gaps file is retained
  for audit; no selected holding required an acquisition/delisting assumption
  in the reported window. A future occurrence requires explicit treatment.
- Calendar-close model: compound the winner from signal close through the
  next calendar year's last trading close. This is an idealized model: the
  final ranking isn't known until the same closing price is printed.
- Next-close model: rank after year-end, enter at the first trading close of
  the following year, sell/rotate at the first trading close of the subsequent
  year (or mark to market at the latest snapshot cutoff). No same-close
  foresight; these returns differ slightly from calendar-year performance.
- Fractional shares, dividends reinvested, no leverage, fees, slippage, or tax
  by default. Optional `--cost-bps` applies one-way entry/exit costs, but not
  when the same stock remains the winner; no assumed final liquidation.
  SPY total return is an unrebalanced comparison over each mode's exact dates.
- The reported drawdown comes from daily portfolio valuations and can exceed
  anything visible in an annual table or monthly chart. 2026 YTD ranking is
  provisional; 2027 is not part of the realized backtest.

This is historical research, not investment advice. Concentration risk,
data revisions, strategy selection after observing history, and execution
assumptions limit extrapolation.
