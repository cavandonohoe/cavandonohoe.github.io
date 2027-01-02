"""Independent industry research and rolling Scenario 3 sensitivity.

Monthly industry returns are value-weighted research portfolios, not GICS
sectors, ETFs, or the S&P 500 universe. Results are descriptive, not forecasts.
"""
from __future__ import annotations

import argparse
import hashlib
import io
import json
import re
import urllib.request
import zipfile
from pathlib import Path

import numpy as np
import pandas as pd

from biweekly import estimate_path, simulate

BASE = "https://mba.tuck.dartmouth.edu/pages/faculty/ken.french/ftp/"
FILES = ("12_Industry_Portfolios_CSV.zip", "49_Industry_Portfolios_CSV.zip",
         "F-F_Research_Data_Factors_CSV.zip")
INDUSTRIES = ["NoDur", "Durbl", "Manuf", "Enrgy", "Chems", "BusEq", "Telcm",
              "Utils", "Shops", "Hlth", "Money", "Other"]


def monthly_returns(payload, industry=True):
    """Read only the first monthly value-weighted block (percent to decimal)."""
    with zipfile.ZipFile(io.BytesIO(payload)) as z:
        raw = z.read(z.namelist()[0]).decode("latin1")
    if industry:
        raw = raw.split("Average Value Weighted Returns -- Monthly", 1)[1]
    lines = raw.splitlines()
    start = next(i for i, line in enumerate(lines) if line.lstrip().startswith(","))
    end = start + 1
    while end < len(lines) and re.match(r"^\s*\d{6},", lines[end]):
        end += 1
    df = pd.read_csv(io.StringIO("\n".join(lines[start:end])), index_col=0)
    df.columns = df.columns.str.strip()
    df.index = pd.PeriodIndex(df.index.astype(str), freq="M", name="month")
    if not df.index.is_unique or not df.index.is_monotonic_increasing:
        raise ValueError("Unexpected monthly index")
    return df.replace([-99.99, -999], np.nan) / 100


def require_complete(df):
    if (df.empty or df.isna().any().any() or (df <= -1).any().any()
            or not df.index.equals(pd.period_range(df.index[0], df.index[-1], freq="M",
                                                   name=df.index.name))):
        raise ValueError("Missing, noncontiguous or invalid monthly returns")


def sector_rotation(industry, market, first_year=1997):
    """Choose each prior complete year's winner; hold through the next full year."""
    returns = industry[INDUSTRIES].join(market.rename("market"), how="inner")
    require_complete(returns)
    full = returns.groupby(returns.index.year).filter(lambda x: len(x) == 12)
    years = (1 + full).groupby(full.index.year).prod() - 1
    rows = []
    for year in years.index:
        if year < first_year or year - 1 not in years.index:
            continue
        signal = years.loc[year - 1, INDUSTRIES]
        winner = sorted(INDUSTRIES, key=lambda c: (-signal[c], c))[0]
        current = years.loc[year]
        rows.append(dict(year=int(year), winner=winner, signal_return=signal[winner],
                         winner_return=current[winner], market_return=current.market,
                         healthcare_return=current.Hlth, technology_return=current.BusEq,
                         repeated_winner=current[winner] >= current[INDUSTRIES].max(),
                         beat_market=current[winner] > current.market,
                         positive=current[winner] > 0))
    out = pd.DataFrame(rows)
    if out.empty:
        raise ValueError("No complete consecutive year pair")
    return out


def crash_episodes(returns, trigger="BusEq", threshold=.20):
    """One >=20% peak-to-trough event per high-water-mark recovery cycle.

    Monthly trigger peaks/troughs are determined retrospectively. A final
    unrecovered episode is retained and explicitly marked as such.
    """
    require_complete(returns)
    nav = (1 + returns).cumprod()
    initial = returns.index[0] - 1
    nav = pd.concat([pd.DataFrame([np.ones(len(returns.columns))],
                    columns=returns.columns, index=pd.PeriodIndex([initial], freq="M")), nav])
    peak = trough = nav.index[0]
    rows = []

    def append(recovery):
        loss = nav.loc[trough, trigger] / nav.loc[peak, trigger] - 1
        if loss <= -threshold + 1e-12:
            r = nav.loc[trough] / nav.loc[peak] - 1
            rows.append(dict(trigger=trigger, peak=str(peak), trough=str(trough),
                             recovery=str(recovery) if recovery is not None else "",
                             ongoing=recovery is None,
                             **{f"{k}_return": float(r[k]) for k in returns.columns},
                             healthcare_outperformed=bool(r.Hlth > r[trigger])))

    for date, value in nav[trigger].iloc[1:].items():
        if value >= nav.loc[peak, trigger]:
            append(date)
            peak = trough = date
        elif value < nav.loc[trough, trigger]:
            trough = date
    append(None)
    return pd.DataFrame(rows)


def rolling_five_year(monthly, amount=1000.):
    """Restart Scenario 3 at each observed monthly close (plus first anchor).

    Use the same calendar-day log-interpolation model as Scenario 3 estimate;
    end exactly five calendar years later (Feb 29 -> Feb 28). No session shifts.
    The windows overlap and are not independent observations.
    """
    daily = estimate_path(monthly)
    by_date = daily.set_index("date")
    rows = []
    for start in pd.to_datetime(monthly.date):
        end = start + pd.DateOffset(years=5)
        if end > by_date.index[-1]:
            continue
        _, s = simulate(by_date.loc[start:end].reset_index(), amount, estimate=True)
        rows.append({k: s[k] for k in (
            "start", "as_of", "contribution_count", "contributions", "ending_value",
            "spy_ending_value", "roi", "spy_roi", "xirr", "spy_xirr",
            "unit_max_drawdown", "spy_unit_max_drawdown")})
    out = pd.DataFrame(rows)
    if out.empty:
        raise ValueError("No full five-year windows")
    return out


def rolling_summary(windows):
    best = windows.loc[windows.roi.idxmax()]
    worst = windows.loc[windows.roi.idxmin()]
    return dict(windows=len(windows), best=best.to_dict(), worst=worst.to_dict(),
                median_ending_value=windows.ending_value.median(),
                median_roi=windows.roi.median(), median_xirr=windows.xirr.median(),
                loss_frequency=(windows.roi < 0).mean(),
                underperform_frequency=(windows.roi < windows.spy_roi).mean(),
                outperform_frequency=(windows.roi > windows.spy_roi).mean())


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--data-dir", type=Path, default=Path("data"))
    parser.add_argument("--results", type=Path, default=Path("results"))
    parser.add_argument("--download", action="store_true",
                        help="Download fresh French inputs (history may be revised)")
    parser.add_argument("--rolling-only", action="store_true")
    args = parser.parse_args()
    folder = args.results
    source = folder / "next_close_monthly.csv"
    rolling = rolling_five_year(pd.read_csv(source))
    rolling.to_csv(folder / "rolling_five_year_estimate.csv", index=False)
    rs = rolling_summary(rolling)
    rs.update(method="monthly_log_interpolation_estimate",
              source_sha256=hashlib.sha256(source.read_bytes()).hexdigest())
    (folder / "rolling_five_year_estimate_summary.json").write_text(
        json.dumps(rs, indent=2, default=lambda x: x.item()) + "\n")
    if args.rolling_only:
        return
    if args.download:
        args.data_dir.mkdir(parents=True, exist_ok=True)
        for name in FILES:
            with urllib.request.urlopen(BASE + name, timeout=60) as response:
                payload = response.read()
            (args.data_dir / name).write_bytes(payload)
    payloads = [(args.data_dir / f).read_bytes() for f in FILES]
    industry = monthly_returns(payloads[0])
    detail = monthly_returns(payloads[1])
    factors = monthly_returns(payloads[2], industry=False)
    market = factors["Mkt-RF"] + factors.RF
    # Last complete month before the original stock snapshot cutoff.
    cutoff = pd.Timestamp(pd.read_csv(source).date.iloc[-1]).to_period("M") - 1
    panel = industry[INDUSTRIES].join(detail[["Chips"]], how="inner").join(market.rename("market"), how="inner")
    panel = panel.loc["1996-01":cutoff]
    require_complete(panel)
    if panel.index[0] != pd.Period("1996-01", freq="M"):
        raise ValueError("Expected January 1996 signal history")
    annual = sector_rotation(panel, panel.market)
    crash_panel = panel.loc["1997-01":,
                                                     ["BusEq", "Chips", "Hlth", "market"]]
    crashes = pd.concat([crash_episodes(crash_panel, trigger) for trigger in ("BusEq", "Chips")],
                        ignore_index=True)
    annual.to_csv(folder / "industry_rotation_annual.csv", index=False)
    crashes.to_csv(folder / "technology_crashes.csv", index=False)
    stats = dict(source="Kenneth R. French Data Library",
                 source_urls={name: BASE + name for name in FILES},
                 source_sha256={name: hashlib.sha256(blob).hexdigest()
                                for name, blob in zip(FILES, payloads)},
                 through=str(panel.index[-1]), first_holding_year=int(annual.year.min()),
                 last_holding_year=int(annual.year.max()), years=len(annual),
                 beat_market_frequency=annual.beat_market.mean(),
                 repeat_winner_frequency=annual.repeated_winner.mean(),
                 positive_frequency=annual.positive.mean(),
                 winner_cagr=(1 + annual.winner_return).prod() ** (1 / len(annual)) - 1,
                 market_cagr=(1 + annual.market_return).prod() ** (1 / len(annual)) - 1,
                 crash_threshold=.20,
                 crash_counts={k: int(v) for k, v in crashes.groupby("trigger").size().items()},
                 healthcare_outperformance_by_trigger={
                     k: float(v) for k, v in crashes.groupby("trigger").healthcare_outperformed.mean().items()})
    (folder / "industry_research_summary.json").write_text(
        json.dumps(stats, indent=2, default=lambda x: x.item()) + "\n")
    print(json.dumps(stats, indent=2, default=lambda x: x.item()))


if __name__ == "__main__":
    main()
