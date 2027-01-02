# Annual S&P 500 winner rotation

A hypothetical, fully invested, single-stock portfolio: invest $1,000 after the
1996 ranking, then hold the prior calendar year's best-performing S&P 500
constituent for each of the 30 holding years 1997–2026 (2026 is partial).

## Reproduce

Python 3.11+ with `pip install -r requirements.txt`. Run this directory:

```sh
python fetch_data.py
python -m unittest -v test_backtest test_buy_hold test_biweekly test_extensions
python backtest.py --data-dir data --as-of 2026-12-24
python buy_hold.py --data-dir data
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

## Buy and hold all prior-year winners

The companion strategy deposits a fresh $1,000 on the first trading close
of each holding year and retains the original positions indefinitely. Repeated
winners receive separate lots. SPY receives the same deposits; report total
ROI (net gain / contributions) and money-weighted annualized return (XIRR).
The calendar-close sensitivity enters at each signal close, and its annual
history reports balances before the next year's deposit.

Dividends are reinvested using adjusted prices. Spin-off distributions follow
the upstream adjustment convention, rather than maintaining a separate
spin-off share ledger. Acquisitions in `corporate_actions.csv` use documented
cash and stock consideration, including successor positions; the cash portion
earns no interest and is never reinvested. Washington Mutual is conservatively
marked to zero after its last covered trade in September 2008, excluding
later bankruptcy recoveries. The date is a coverage/valuation assumption,
not a claimed sale or legal cancellation. Missing quotes without an explicit
action halt the simulation. The buy-and-hold manifest records the action file
hash and cutoff; the engine verifies the original rotation input hashes.

The derived `hold_*_lots.csv` files reconcile the ending balance by vintage,
`hold_*_annual.csv` report year-end valuations, `hold_*_monthly.csv` support the
growth chart, and `hold_summary.json` reports summary metrics for both timing
modes. Fractional shares are permitted; taxes, fees, cash interest, and
slippage are excluded.


## Biweekly-funded annual rotation (Strategy 3)

The third strategy starts with zero and contributes $1,000 at the first market
close (January 2, 1997) and every 14 calendar days thereafter. A non-session
payday executes at the next available SPY trading close, with no deposit after
the cutoff. Contributions on a rotation date buy the new winner, and the
entire existing balance is rotated using the existing next-close engine.
No fees, taxes or slippage; SPY gets identical flows. XIRR measures the
money-weighted return; total ROI is gain divided by cumulative deposits.
Cash-flow-adjusted drawdown uses the underlying unit value, not a balance
inflated by new contributions. An untradable contribution fails explicitly.

```sh
# Reproduce the labeled preliminary estimate from the tracked source:
python biweekly.py --approximate

# Exact daily simulation when the original hash-matched inputs are available:
python biweekly.py
```

At the time of adding this strategy, the recorded upstream release's
`prices.parquet` URL returned HTTP 404 and its asset was not listed in the
release manifest. The exact 1997–2026 result could not be regenerated. The
tracked `biweekly_estimate_*` artifacts use geometric interpolation between
the existing monthly unit value samples (no trading-calendar adjustment).
This is a retrospective approximation of intramonth values, not executable
daily prices; the drawdown estimate can miss intramonth losses. It reproduces
the preliminary calculation of 783 deposits ($783,000), roughly $165.0M
strategy value versus $5.06M SPY, before taxes/fees. The exact runner verifies
the original input hashes and reproduces the baseline winners and final unit
values before emitting separately named `biweekly_*` artifacts. It never
silently changes inputs or labels an estimate exact. The R Markdown report
uses the exact outputs when available and otherwise prominently labels the
estimate. No original scenario results are overwritten.

## Rolling five-year windows and industry research

```sh
python extensions.py --rolling-only  # reproduce from tracked monthly NAVs
python extensions.py --download      # refresh independent French monthly inputs
python extensions.py                 # reproduce from locally saved source ZIPs
```

Rolling five-year Scenario 3 windows restart at each observed monthly NAV
anchor, with identical $1,000 every-14-day deposits into the winner and SPY.
They use the same **retrospective monthly log interpolation** method as the
preliminary biweekly estimate; windows overlap and are not independent.
Report best/worst, median ROI/XIRR, loss and benchmark-outperformance rates.

Industry research uses the [Kenneth R. French Data Library](https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/data_library.html)
12- and 49-industry monthly value-weighted research portfolios and the
Fama/French market return (Mkt-RF + RF). These are US research industry
portfolios, not GICS sectors, ETF prices, or the S&P 500 universe. The source
ZIPs are not committed; hashes and exact download URLs are recorded in
industry_research_summary.json. The source may revise history in later
releases, so retain the original ZIPs to reproduce the snapshot exactly.
Snapshot coverage is through October 2026; incomplete calendar years are
excluded from the annual industry rotation. The 12-industry winner rotates
using the preceding full calendar year's compounded returns. It is an
idealized year-end comparison, not an execution-lag or vintage-data study.

Technology and chip crashes are separately defined as month-end drawdowns
of at least 20% from a high-water mark to the lowest month before recovery.
Broad healthcare and market performance use the same peak-to-trough dates.
An unrecovered qualifying event is explicitly identified; overlapping events
from the two trigger series are not independent. Historical drawdowns are
descriptive, not crash predictions or advice.
