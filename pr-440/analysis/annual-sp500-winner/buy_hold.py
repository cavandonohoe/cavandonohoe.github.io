"""Annual contributions to last year's winner; no voluntary sales.

Mergers use explicit consideration data. Daily price series are total-return
adjusted, implying fractional dividend reinvestment; spinoff distributions
follow the upstream adjustment convention, not an independent share ledger.
"""
from __future__ import annotations
import argparse
import json
from pathlib import Path
import pandas as pd
from backtest import sha256


def xirr(dates, contributions, final_date, final_value):
    """Annualized money-weighted return for all-negative flows then one terminal inflow."""
    origin = pd.Timestamp(dates[0])
    years = [(pd.Timestamp(d) - origin).days / 365.2425 for d in dates]
    end_years = (pd.Timestamp(final_date) - origin).days / 365.2425
    def f(rate):
        return final_value / (1+rate) ** end_years - sum(
            c/(1+rate)**t for c,t in zip(contributions,years))
    lo, hi = -.99, 1.
    while f(hi)>0:
        hi=2*hi+1
    for _ in range(140):
        mid=(lo+hi)/2
        if f(mid)>0:
            lo=mid
        else:
            hi=mid
    return (lo+hi)/2


def load_prices(data_dir, picks, actions, cutoff):
    tickers=set(picks.ticker)|set(actions.ticker)|set(actions.successor.dropna())|{"SPY"}
    p=pd.read_parquet(data_dir/"prices.parquet",
        columns=["date","ticker","close","adj_close"],
        filters=[("ticker","in",sorted(tickers)),("date","<=",cutoff)])
    if p.duplicated(["ticker","date"]).any():
        raise ValueError("Duplicate quotes")
    adj=p.pivot(index="date",columns="ticker",values="adj_close").sort_index()
    raw=p.pivot(index="date",columns="ticker",values="close").sort_index()
    dates=adj.index[adj.SPY.notna()]
    return adj.loc[dates],raw.loc[dates]


def lot_path(ticker, entry, amount, adj, raw, actions, halted):
    """Return daily value, terminal stock/cash, and merger trail for one contribution."""
    dates=adj.index[adj.index>=entry]
    value=pd.Series(index=dates,dtype=float)
    cash=0.
    current=ticker
    entry_date=entry
    amount_in_stock=amount
    trail=[]
    while current:
        if current not in adj.columns or pd.isna(adj.loc[entry_date,current]):
            raise ValueError(f"Missing {current} price at {entry_date}")
        if (current,entry_date) in halted:
            raise ValueError(f"Untradable entry for {current} at {entry_date}")
        action=actions.loc[(actions.ticker==current)&(actions.effective_date>=entry_date)]
        action=action.sort_values("effective_date")
        event=action.iloc[0] if len(action) else None
        if event is not None and event.effective_date<=dates[-1]:
            # Use close immediately before event, or same-day terminal quote if
            # the source includes one. Never use a quote after the merger.
            eligible=adj.loc[entry_date:event.effective_date,current].dropna()
            last=eligible.index[-1]
            if event.effective_date-last>pd.Timedelta(days=7):
                raise ValueError(f"Stale terminal quote for {current} before merger")
            transfer=dates[dates>=event.effective_date][0]
            # Mark daily equity until the conversion date. For a cash or
            # stock deal the actual consideration supersedes the final close.
            mark=adj.loc[entry_date:transfer,current]
            pre=mark[mark.index<transfer]
            if pre.isna().any():
                raise ValueError(f"Missing pre-merger marks for {current}")
            value.loc[pre.index]=cash+amount_in_stock*pre/adj.loc[entry_date,current]
            last_equity=amount_in_stock*adj.loc[last,current]/adj.loc[entry_date,current]
            final_shares=last_equity/raw.loc[last,current]
            cash+=final_shares*event.cash_per_share
            previous=current
            current=event.successor if pd.notna(event.successor) and event.shares_per_share>0 else None
            trail.append(f"{previous} → {current or 'cash'} ({event.effective_date.date()})")
            if current:
                if pd.isna(raw.loc[transfer,current]):
                    raise ValueError(f"Missing successor quote {current}, {transfer}")
                amount_in_stock=final_shares*event.shares_per_share*raw.loc[transfer,current]
                entry_date=transfer
            else:
                value.loc[transfer:]=cash
                return value, None, cash, 0., " | ".join(trail)
        else:
            series=adj.loc[entry_date:,current]
            if series.isna().any():
                raise ValueError(f"Unresolved missing prices or acquisition of {current}")
            value.loc[series.index]=cash+amount_in_stock*series/series.iloc[0]
            return value,current,cash,float(value.iloc[-1]-cash)," | ".join(trail)
    raise AssertionError("Unreachable")


def simulate(picks, adj, raw, actions, halted, contribution, mode):
    lots=[]
    combined=pd.DataFrame(index=adj.index)
    combined["strategy_value"]=0.
    combined["spy_value"]=0.
    combined["contributions"]=0.
    for row in picks.itertuples():
        entry=pd.Timestamp(row.signal_date) if mode=="calendar" else adj.index[adj.index.year==row.holding_year][0]
        path, current, cash, equity, notes=lot_path(row.ticker,entry,contribution,adj,raw,actions,halted)
        spy=adj.loc[entry:,"SPY"]/adj.loc[entry,"SPY"]*contribution
        combined.loc[path.index,"strategy_value"]+=path
        combined.loc[spy.index,"spy_value"]+=spy
        combined.loc[entry:,"contributions"]+=contribution
        lots.append(dict(holding_year=row.holding_year,entry_date=entry,ticker=row.ticker,
                         signal_return=row.signal_return,contribution=contribution,
                         current_ticker=current or "Cash",cash_value=cash,equity_value=equity,
                         ending_value=float(path.iloc[-1]),roi=float(path.iloc[-1]/contribution-1),
                         spy_ending_value=float(spy.iloc[-1]),corporate_actions=notes))
    lots=pd.DataFrame(lots)
    combined=combined[combined.contributions>0].rename_axis("date").reset_index()
    combined["net_gain"]=combined.strategy_value-combined.contributions
    combined["roi"]=combined.strategy_value/combined.contributions-1
    combined["spy_roi"]=combined.spy_value/combined.contributions-1
    final=combined.iloc[-1]
    summary=dict(
        start=str(combined.date.iloc[0].date()),as_of=str(final.date.date()),
        annual_contribution=contribution,contributions=float(final.contributions),
        contribution_count=len(lots),ending_value=float(final.strategy_value),
        spy_ending_value=float(final.spy_value),net_gain=float(final.net_gain),
        roi=float(final.roi),spy_roi=float(final.spy_roi),
        xirr=xirr(lots.entry_date.tolist(),lots.contribution.tolist(),final.date,final.strategy_value),
        spy_xirr=xirr(lots.entry_date.tolist(),lots.contribution.tolist(),final.date,final.spy_value),
        cash_value=float(lots.cash_value.sum()),equity_value=float(lots.equity_value.sum()))
    if abs(lots.ending_value.sum()-summary["ending_value"])>1e-6:
        raise ValueError("Lot totals do not reconcile")
    return lots,combined,summary


def main():
    parser=argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--data-dir",type=Path,default=Path("data"))
    parser.add_argument("--results",type=Path,default=Path("results"))
    parser.add_argument("--actions",type=Path,default=Path(__file__).parent/"corporate_actions.csv")
    parser.add_argument("--contribution",type=float,default=1000)
    args=parser.parse_args()
    if args.contribution<=0:
        parser.error("Contribution must be positive")
    metadata=json.loads((args.results/"summary.json").read_text())
    for filename,digest in metadata["files"].items():
        if sha256(args.data_dir/filename)!=digest:
            raise ValueError(f"Data differs from rotation snapshot: {filename}")
    picks=pd.read_csv(args.results/"calendar_annual.csv")
    actions=pd.read_csv(args.actions,parse_dates=["effective_date"])
    no_trade=pd.read_csv(args.data_dir/"no_trade_days.csv",parse_dates=["date"])
    halted=set(zip(no_trade.ticker,no_trade.date))
    adj,raw=load_prices(args.data_dir,picks,actions,pd.Timestamp(metadata["cutoff"]))
    summaries={"corporate_actions_sha256":sha256(args.actions),"cutoff":metadata["cutoff"]}
    for mode in ("next_close","calendar"):
        lots,history,summary=simulate(picks,adj,raw,actions,halted,args.contribution,mode)
        lots.to_csv(args.results/f"hold_{mode}_lots.csv",index=False)
        annual=history.groupby(history.date.dt.year).tail(1).copy()
        annual["year"]=annual.date.dt.year
        annual=annual[annual.year>=picks.holding_year.min()].copy()
        # Calendar-close signals are traded at the last close of the previous
        # year. Report each year-end balance before the next year's deposit.
        if mode=="calendar":
            next_deposit=annual.date.isin(lots.entry_date) & (annual.year<picks.holding_year.max())
            annual.loc[next_deposit,["strategy_value","spy_value","contributions"]]-=args.contribution
            annual["net_gain"]=annual.strategy_value-annual.contributions
            annual["roi"]=annual.strategy_value/annual.contributions-1
            annual["spy_roi"]=annual.spy_value/annual.contributions-1
        annual.to_csv(args.results/f"hold_{mode}_annual.csv",index=False)
        # Chart only the first and final observations of each month.
        monthly=pd.concat([history.iloc[:1],history.groupby(history.date.dt.to_period("M")).tail(1)]).drop_duplicates("date")
        monthly.to_csv(args.results/f"hold_{mode}_monthly.csv",index=False)
        summaries[mode]=summary
    (args.results/"hold_summary.json").write_text(json.dumps(summaries,indent=2)+"\n")
    print(json.dumps(summaries,indent=2))


if __name__=="__main__":
    main()
