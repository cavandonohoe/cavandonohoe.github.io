import unittest
from pathlib import Path
import json
import pandas as pd
from backtest import select_winner, run, interval_path

class TestBacktest(unittest.TestCase):
    def setUp(self):
        dates = pd.to_datetime(["2022-12-30", "2023-01-03", "2023-12-29",
                                "2024-01-02", "2024-12-31", "2025-01-02", "2025-12-31"])
        self.prices = pd.DataFrame({f"S{i:03d}": [100]*7 for i in range(500)}, index=dates)
        self.prices["SPY"] = [100,101,110,111,120,121,130]
        self.prices["S000"] = [100,105,200,220,100,95,500]
        self.prices["S001"] = [100,103,110,111,330,330,660]
        self.prices["IPO"] = [float("nan"),float("nan"),10,11,20,22,25]
        self.prices["FUTURE"] = [1,2,100,101,102,103,104]
        self.members = pd.DataFrame({"ticker": [f"S{i:03d}" for i in range(500)] + ["IPO","FUTURE"],
            "start": pd.to_datetime(["2020-01-01"]*500+["2024-01-02","2025-01-02"]),
            "end": pd.NaT})

    def test_point_in_time_selection(self):
        self.assertEqual(select_winner(self.prices,self.members,set(),2023)["ticker"],"S000")
        self.assertEqual(select_winner(self.prices,self.members,set(),2024)["ticker"],"S001")

    def test_compound_and_trade_timing(self):
        a,d=run(self.prices,self.members,set(),2024,2025,1000,"calendar")
        self.assertAlmostEqual(a.ending_value.iloc[-1],1000*100/200*660/330)
        self.assertEqual(a.ticker.tolist(),["S000","S001"])
        self.assertEqual(len(d),len(set(d.date)))
        a,_=run(self.prices,self.members,set(),2024,2025,1000,"next_close")
        self.assertAlmostEqual(a.ending_value.iloc[-1],1000*95/220*660/330)
        self.assertEqual(str(a.entry_date.iloc[0].date()),"2024-01-02")
        self.assertEqual(a.exit_date.iloc[0],a.entry_date.iloc[1])

    def test_halted_or_missing_exit_raises(self):
        start,end=self.prices.index[0], self.prices.index[1]
        with self.assertRaises(ValueError):
            interval_path(self.prices,{("S000",end)},"S000",start,end)
        self.prices.loc[end,"S000"]=float("nan")
        with self.assertRaises(ValueError):
            interval_path(self.prices,set(),"S000",start,end)

    def test_partial_year_ipo_and_stale_exclusion(self):
        self.members.loc[self.members.ticker=="IPO","start"]=pd.Timestamp("2023-12-29")
        self.prices.loc[pd.Timestamp("2023-01-03"),"IPO"]=1
        pick=select_winner(self.prices,self.members,set(),2023)
        self.assertEqual(pick["ticker"],"IPO")
        self.assertEqual(pick["signal_start"],pd.Timestamp("2023-01-03"))
        pick=select_winner(self.prices,self.members,{("IPO",pd.Timestamp("2023-12-29"))},2023)
        self.assertEqual(pick["ticker"],"S000")
        self.assertIn("IPO:halted_signal_close",pick["excluded"])

    def test_snapshot(self):
        folder=Path(__file__).parent/"results"
        s=json.loads((folder/"summary.json").read_text())
        for mode in ("calendar","next_close"):
            a=pd.read_csv(folder/f"{mode}_annual.csv")
            self.assertEqual(list(a.holding_year),list(range(1997,2027)))
            self.assertEqual(a.ticker.iloc[-1],"SNDK")
            self.assertEqual(a.signal_year.tolist(),(a.holding_year-1).tolist())
            self.assertAlmostEqual(a.ending_value.iloc[-1],s[mode]["ending_value"])
            self.assertAlmostEqual(1000*(1+a.net_return).prod(),s[mode]["ending_value"])
            monthly=pd.read_csv(folder/f"{mode}_monthly.csv")
            self.assertAlmostEqual(monthly.strategy_value.iloc[-1],s[mode]["ending_value"])
        self.assertEqual(s["latest_year_candidate"]["ticker"],"MRNA")

if __name__=="__main__":
    unittest.main()
