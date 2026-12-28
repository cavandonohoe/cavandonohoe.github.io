"""Point-in-time annual S&P 500 winner rotation. No orders are placed."""
from __future__ import annotations

import argparse
import hashlib
import json
from pathlib import Path

import matplotlib
matplotlib.use("Agg")
import matplotlib.pyplot as plt
import pandas as pd

BASE = "https://github.com/Johnbrick123/sp500-data/releases/download/data"
FILES = ("prices.parquet", "membership_intervals.parquet", "no_trade_days.csv", "exit_gaps.csv")


def load(data_dir: Path, first_year: int, as_of: str):
    start = pd.Timestamp(first_year - 2, 12, 1)
    cutoff = pd.Timestamp(as_of)
    p = pd.read_parquet(data_dir / FILES[0], columns=["date", "ticker", "adj_close"],
                       filters=[("date", ">=", start), ("date", "<=", cutoff)])
    if p.duplicated(["date", "ticker"]).any():
        raise ValueError("Duplicate date/ticker keys in price data")
    if (p.adj_close <= 0).any() or p.adj_close.isna().any():
        raise ValueError("Nonpositive or missing adjusted close")
    prices = p.pivot(index="date", columns="ticker", values="adj_close").sort_index()
    sessions = prices.index[prices["SPY"].notna()]
    prices = prices.loc[sessions]
    membership = pd.read_parquet(data_dir / FILES[1])
    membership["start"] = pd.to_datetime(membership.start)
    membership["end"] = pd.to_datetime(membership.end)
    no_trade = pd.read_csv(data_dir / FILES[2], parse_dates=["date"])
    halted = set(zip(no_trade.ticker, no_trade.date))
    return prices, membership, halted


def last_session(prices: pd.DataFrame, year: int):
    dates = prices.index[prices.index.year == year]
    if len(dates) == 0:
        raise ValueError(f"No benchmark trading sessions in {year}")
    return dates[-1]


def first_session(prices, year):
    dates = prices.index[prices.index.year == year]
    if not len(dates):
        raise ValueError(f"No benchmark sessions in {year}")
    return dates[0]


def select_winner(prices, membership, halted, year):
    end = last_session(prices, year)
    start = last_session(prices, year - 1)
    # Interval end is exclusive; membership known at signal close only.
    members = sorted(set(membership.loc[(membership.start <= end) &
                   (membership.end.isna() | (membership.end > end)), "ticker"]))
    if not 480 <= len(members) <= 520:
        raise ValueError(f"Unexpected membership count {year}: {len(members)}")
    missing = set(members) - set(prices.columns)
    if missing:
        raise ValueError(f"Missing price series for {year}: {sorted(missing)}")
    window = prices.loc[start:end, members]
    rows = []
    excluded = []
    for ticker in members:
        valid = window[ticker].dropna()
        if valid.empty or valid.index[-1] != end:
            excluded.append(ticker + ":missing_signal_close")
            continue
        # A suspended name cannot be bought at the signal close. Exclude and count.
        if (ticker, end) in halted:
            excluded.append(ticker + ":halted_signal_close")
            continue
        valid = valid[[ (ticker,d) not in halted for d in valid.index ]]
        if valid.empty:
            raise ValueError(f"No trade for {ticker} during {year}")
        basis_date = valid.index[0]
        # If a newly listed/spun-off firm has no previous year-end observation,
        # use its first recorded trade (e.g. SNDK in February 2025).
        rows.append((ticker, valid.iloc[-1] / valid.iloc[0] - 1, basis_date))
    rank = pd.DataFrame(rows, columns=["ticker", "signal_return", "signal_start"]).sort_values(
        ["signal_return", "ticker"], ascending=[False, True])
    winner = rank.iloc[0].to_dict()
    winner.update(signal_year=year, signal_date=end, universe_count=len(members),
                  eligible_count=len(rank), excluded=";".join(excluded), runner_up=rank.iloc[1].ticker,
                  runner_up_return=rank.iloc[1].signal_return)
    return winner


def interval_path(prices, halted, ticker, start, end):
    if (ticker, start) in halted:
        raise ValueError(f"{ticker} halted on entry {start.date()}")
    if (ticker, end) in halted:
        raise ValueError(f"{ticker} halted at exit {end.date()}; resolve actual liquidation")
    path = prices.loc[start:end, ticker]
    if path.empty or path.isna().any():
        missing = path.index[path.isna()]
        raise ValueError(f"{ticker}: missing hold-period valuation, {start.date()} to {end.date()}; "
                         f"resolve merger/delisting before reporting results. First missing: {list(missing[:3])}")
    return path / path.iloc[0]


def run(prices, membership, halted, first_year, last_year, initial, mode, cost_bps=0):
    if initial <= 0 or not 0 <= cost_bps < 10000:
        raise ValueError("Invalid initial balance or trading cost")
    cost = cost_bps / 10000
    rows, equity = [], []
    value = benchmark = initial
    previous = None
    for year in range(first_year, last_year + 1):
        pick = select_winner(prices, membership, halted, year - 1)
        ticker = pick["ticker"]
        calendar_start = pick["signal_date"]
        calendar_end = last_session(prices, year)
        if mode == "calendar":
            start, end = calendar_start, calendar_end
        elif mode == "next_close":
            start = first_session(prices, year)
            end = first_session(prices, year + 1) if year < last_year else calendar_end
        else:
            raise ValueError(mode)
        # If same winner again, stay invested without churning.
        factor = (1 - cost) ** (1 if previous is None else 2 if previous != ticker else 0)
        rel = interval_path(prices, halted, ticker, start, end)
        bm = interval_path(prices, halted, "SPY", start, end)
        calendar = interval_path(prices, halted, ticker, calendar_start, calendar_end).iloc[-1] - 1
        start_value = value
        value *= factor * rel.iloc[-1]
        start_benchmark = benchmark
        benchmark *= bm.iloc[-1]
        daily = pd.DataFrame({"date": rel.index, "holding_year": year, "ticker": ticker,
                              "strategy_value": start_value * factor * rel.to_numpy(),
                              "spy_value": start_benchmark * bm.to_numpy()})
        equity.append(daily)
        rows.append({**pick, "holding_year": year, "entry_date": start, "exit_date": end,
                     "partial_year": year == last_year and calendar_end < pd.offsets.BDay().rollback(pd.Timestamp(year,12,31)),
                     "calendar_stock_return": calendar, "hold_return": rel.iloc[-1] - 1,
                     "net_return": value / start_value - 1,
                     "spy_return": bm.iloc[-1] - 1, "starting_value": start_value,
                     "ending_value": value, "spy_ending_value": benchmark})
        previous = ticker
    annual = pd.DataFrame(rows)
    daily = pd.concat(equity, ignore_index=True).drop_duplicates("date", keep="last")
    return annual, daily


def summarize(annual, daily, initial):
    elapsed = (daily.date.iloc[-1] - daily.date.iloc[0]).days / 365.2425
    end = annual.ending_value.iloc[-1]
    bm = annual.spy_ending_value.iloc[-1]
    def dd(s):
        wealth = pd.concat([pd.Series([initial]), s], ignore_index=True)
        return float((wealth / wealth.cummax() - 1).min())
    trough = (daily.strategy_value / daily.strategy_value.cummax() - 1).idxmin()
    peak = daily.loc[:trough, "strategy_value"].idxmax()
    return {
        "drawdown_peak_date": str(daily.loc[peak, "date"].date()),
        "drawdown_peak_value": float(daily.loc[peak, "strategy_value"]),
        "drawdown_trough_date": str(daily.loc[trough, "date"].date()),
        "drawdown_trough_value": float(daily.loc[trough, "strategy_value"]),
        "start": str(daily.date.iloc[0].date()), "as_of": str(daily.date.iloc[-1].date()),
        "initial": initial, "ending_value": float(end), "spy_ending_value": float(bm),
        "cumulative_return": float(end/initial-1), "spy_cumulative_return": float(bm/initial-1),
        "cagr": float((end/initial)**(1/elapsed)-1),
        "spy_cagr": float((bm/initial)**(1/elapsed)-1),
        "max_drawdown": dd(daily.strategy_value), "spy_max_drawdown": dd(daily.spy_value),
        "positive_years": int((annual.net_return>0).sum()),
        "beat_spy_years": int((annual.net_return>annual.spy_return).sum()),
        "holding_years": int(len(annual))
    }


def plot_result(daily, annual, dest):
    fig, (ax, bx) = plt.subplots(2, 1, figsize=(12, 8), height_ratios=[1.3, 1], layout="constrained")
    ax.plot(daily.date, daily.strategy_value, color="#147d73", label="Prior-year winner")
    ax.plot(daily.date, daily.spy_value, color="#64748b", label="SPY")
    ax.set(yscale="log", ylabel="Portfolio value (USD, log)", title="Annual winner rotation vs. SPY")
    ax.grid(alpha=.2); ax.legend(frameon=False)
    bx.bar(annual.holding_year - .18, annual.net_return*100, width=.36,
           color=["#147d73" if x>=0 else "#bb4a42" for x in annual.net_return], label="Strategy")
    bx.bar(annual.holding_year + .18, annual.spy_return*100, width=.36, color="#a6b1bd", label="SPY")
    bx.axhline(0,color="#333",lw=.7); bx.set(ylabel="Holding period return (%)", xlabel="Holding year")
    bx.legend(frameon=False); bx.grid(axis="y",alpha=.2)
    fig.savefig(dest,dpi=160); plt.close(fig)


def sha256(path):
    h=hashlib.sha256()
    with open(path,"rb") as f:
        for block in iter(lambda:f.read(1024*1024), b""):
            h.update(block)
    return h.hexdigest()


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--data-dir", type=Path, default=Path("data"))
    parser.add_argument("--output", type=Path, default=Path("results"))
    parser.add_argument("--first-year", type=int, default=1997)
    parser.add_argument("--last-year", type=int, default=2026)
    parser.add_argument("--as-of", default="2026-12-24")
    parser.add_argument("--initial", type=float, default=1000)
    parser.add_argument("--cost-bps", type=float, default=0)
    args=parser.parse_args()
    if args.first_year > args.last_year or pd.Timestamp(args.as_of).year != args.last_year:
        parser.error("First year must precede last year; as-of date must be in last year")
    args.output.mkdir(parents=True,exist_ok=True)
    prices, membership, halted=load(args.data_dir,args.first_year,args.as_of)
    metadata={"source":BASE,"cutoff":args.as_of,"cost_bps":args.cost_bps,
              "files":{f:sha256(args.data_dir/f) for f in FILES}}
    for mode in ("calendar", "next_close"):
        annual,daily=run(prices,membership,halted,args.first_year,args.last_year,args.initial,mode,args.cost_bps)
        annual.to_csv(args.output/f"{mode}_annual.csv",index=False)
        daily.to_csv(args.output/f"{mode}_daily.csv",index=False)
        monthly = pd.concat([daily.iloc[:1], daily.groupby(daily.date.dt.to_period("M")).tail(1)]).drop_duplicates("date")
        monthly.to_csv(args.output/f"{mode}_monthly.csv",index=False)
        summary=summarize(annual,daily,args.initial)
        metadata[mode]=summary
        plot_result(daily,annual,args.output/f"{mode}.png")
    next_pick=select_winner(prices,membership,halted,args.last_year)
    metadata["latest_year_candidate"]={k: str(v.date()) if isinstance(v,pd.Timestamp) else v for k,v in next_pick.items()}
    metadata["candidate_note"]="Provisional until the final trading close of the signal year."
    (args.output/"summary.json").write_text(json.dumps(metadata,indent=2,default=float)+"\n")
    print(json.dumps(metadata,indent=2,default=float))

if __name__ == "__main__":
    main()
