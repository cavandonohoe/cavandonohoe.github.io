"""Scenario 3: recurring contributions to the prior-year winner rotation.

Use the next-close unit value path from backtest.py and fund it every 14
calendar days. SPY receives identical deposits. No live trades are placed.
"""
from __future__ import annotations

import argparse
import json
from pathlib import Path

import numpy as np
import pandas as pd

from backtest import FILES, load, run, sha256
from buy_hold import xirr


def simulate(unit_path, amount=1000., *, interval_days=14, halted=frozenset(),
             estimate=False):
    """Buy fractional units at the first available close on/after each payday.

    unit_path contains positive daily strategy/SPY unit valuations BEFORE
    contributions. The first trading close anchors the 14-calendar-day schedule.
    On a rotation date the new winner receives the contribution after rotation.
    For the explicitly approximate mode it instead contains interpolated calendar
    days; those cannot represent the actual execution dates.
    """
    if not np.isfinite(amount) or amount <= 0 or interval_days < 1:
        raise ValueError("Positive contribution and interval required")
    p = unit_path.copy().reset_index(drop=True)
    p["date"] = pd.to_datetime(p.date)
    if (len(p) < 2 or p.date.duplicated().any() or
            not p.date.is_monotonic_increasing or p.date.isna().any()):
        raise ValueError("Need an ordered, unique valuation path")
    nav = p[["strategy_value", "spy_value"]].to_numpy(dtype=float)
    if not np.isfinite(nav).all() or (nav <= 0).any():
        raise ValueError("Invalid unit valuations")
    sessions = pd.DatetimeIndex(p.date)
    paydays = pd.date_range(sessions[0], sessions[-1], freq=f"{interval_days}D")
    entries = sessions.searchsorted(paydays, side="left")
    valid = entries < len(sessions)
    entries = entries[valid]
    deposits = np.zeros(len(p))
    for i in entries:
        if not estimate and ((p.ticker.iloc[i], sessions[i]) in halted or
                             ("SPY", sessions[i]) in halted):
            raise ValueError(f"Untradable contribution on {sessions[i].date()}")
        deposits[i] += amount
    contribution_dates = sessions[entries]
    # A contribution buys units at the close, so earns no preceding return.
    units = np.cumsum(deposits[:, None] / nav, axis=0)
    values = units * nav
    contributed = deposits.cumsum()
    out = pd.DataFrame({
        "date": sessions, "contribution": deposits, "contributions": contributed,
        "strategy_value": values[:, 0], "spy_value": values[:, 1],
        "roi": values[:, 0] / contributed - 1,
        "spy_roi": values[:, 1] / contributed - 1,
    })
    terminal = out.iloc[-1]
    cashflows = [amount] * len(entries)
    # Remove deposits from the drawdown measure: repeated cash additions should
    # not hide losses in the underlying strategy. Also report dollar-balance DD.
    unit_dd = (nav / np.maximum.accumulate(nav, axis=0) - 1).min(axis=0)
    balance_dd = (values / np.maximum.accumulate(values, axis=0) - 1).min(axis=0)
    summary = {
        "method": "monthly_log_interpolation_estimate" if estimate else "daily_next_close",
        "start": str(sessions[0].date()), "as_of": str(sessions[-1].date()),
        "contribution_amount": amount, "interval_days": interval_days,
        "contribution_count": len(entries), "contributions": float(contributed[-1]),
        "ending_value": float(terminal.strategy_value),
        "spy_ending_value": float(terminal.spy_value),
        "roi": float(terminal.roi), "spy_roi": float(terminal.spy_roi),
        "xirr": xirr(list(contribution_dates), cashflows, sessions[-1], terminal.strategy_value),
        "spy_xirr": xirr(list(contribution_dates), cashflows, sessions[-1], terminal.spy_value),
        "unit_max_drawdown": float(unit_dd[0]),
        "spy_unit_max_drawdown": float(unit_dd[1]),
        "balance_max_drawdown": float(balance_dd[0]),
        "spy_balance_max_drawdown": float(balance_dd[1]),
    }
    return out, summary


def estimate_path(monthly):
    """Retrospective log interpolation between published monthly NAV samples.

    This is NOT a daily-price backtest or execution model. Calendar-day paydays
    are not shifted for holidays, and intramonth volatility is unobserved.
    """
    p = monthly.copy()
    p["date"] = pd.to_datetime(p.date)
    p = p.set_index("date")
    nav = p[["strategy_value", "spy_value"]]
    if not np.isfinite(nav).all().all() or (nav <= 0).any().any():
        raise ValueError("Invalid monthly unit valuations")
    index = pd.date_range(p.index[0], p.index[-1], freq="D")
    interpolated = np.exp(np.log(nav).reindex(index).interpolate(method="time"))
    return interpolated.rename_axis("date").reset_index()


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--data-dir", type=Path, default=Path("data"))
    parser.add_argument("--output", type=Path, default=Path("results"))
    parser.add_argument("--approximate", action="store_true",
                        help="Use published monthly NAVs; label all outputs as estimates")
    args = parser.parse_args()
    results = args.output
    meta = json.loads((results / "summary.json").read_text())
    if meta["cost_bps"] != 0:
        raise ValueError("Scenario 3 assumes the no-cost baseline")
    if args.approximate:
        source = results / "next_close_monthly.csv"
        path = estimate_path(pd.read_csv(source))
        halted = frozenset()
        source_hash = {"next_close_monthly.csv": sha256(source)}
        prefix = "biweekly_estimate"
    else:
        source_hash = {f: sha256(args.data_dir / f) for f in FILES}
        if source_hash != meta["files"]:
            raise ValueError("Original snapshot required; do not mix inputs")
        first = pd.Timestamp(meta["next_close"]["start"]).year
        last = pd.Timestamp(meta["cutoff"]).year
        prices, membership, halted = load(args.data_dir, first, meta["cutoff"])
        annual, path = run(prices, membership, halted, first, last,
                           meta["next_close"]["initial"], "next_close")
        saved = pd.read_csv(results / "next_close_annual.csv")
        if annual.ticker.tolist() != saved.ticker.tolist():
            raise ValueError("Winner series differed from the published baseline")
        for key in ("ending_value", "spy_ending_value"):
            if not np.isclose(annual[key].iloc[-1], meta["next_close"][key], rtol=1e-10):
                raise ValueError("Terminal unit valuation differed from baseline")
        prefix = "biweekly"
    if str(pd.Timestamp(path.date.iloc[-1]).date()) != meta["cutoff"]:
        raise ValueError("Cutoff differs from baseline")
    portfolio, summary = simulate(path, halted=halted, estimate=args.approximate)
    summary["source_hashes"] = source_hash
    summary["cutoff"] = meta["cutoff"]
    monthly = pd.concat([portfolio.iloc[:1],
                         portfolio.groupby(portfolio.date.dt.to_period("M")).tail(1)])
    monthly.drop_duplicates("date").to_csv(results / f"{prefix}_monthly.csv", index=False)
    annual = portfolio.groupby(portfolio.date.dt.year).tail(1).copy()
    annual.insert(0, "year", annual.date.dt.year)
    annual.to_csv(results / f"{prefix}_annual.csv", index=False)
    (results / f"{prefix}_summary.json").write_text(json.dumps(summary, indent=2) + "\n")
    print(json.dumps(summary, indent=2))


if __name__ == "__main__":
    main()
