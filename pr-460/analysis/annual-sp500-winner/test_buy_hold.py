import json
from pathlib import Path
import unittest
import pandas as pd
from buy_hold import lot_path, xirr

class BuyHoldTests(unittest.TestCase):
    def test_merger_cash_retained_successor_compounds(self):
        dates=pd.to_datetime(["2020-01-02","2020-01-03","2020-01-06","2020-01-07"])
        prices=pd.DataFrame({"A":[10.,12.,None,None], "B":[20.,21.,22.,44.]},index=dates)
        actions=pd.DataFrame([{"ticker":"A","effective_date":dates[2],
                               "cash_per_share":2.,"successor":"B","shares_per_share":.5}])
        path, current, cash, equity, notes=lot_path("A",dates[0],1000,prices,prices,actions,set())
        self.assertEqual(current,"B")
        self.assertAlmostEqual(cash,200.)
        self.assertAlmostEqual(equity,2200.)
        self.assertEqual(path.tolist(),[1000.,1200.,1300.,2400.])
        self.assertIn("A → B",notes)

    def test_cash_exit_retained_without_growth(self):
        dates=pd.to_datetime(["2020-01-02","2020-01-03","2020-01-06"])
        prices=pd.DataFrame({"A":[10.,12.,None]},index=dates)
        actions=pd.DataFrame([{"ticker":"A","effective_date":dates[2],
                               "cash_per_share":15.,"successor":None,"shares_per_share":0.}])
        path, current, cash, equity, _=lot_path("A",dates[0],1000,prices,prices,actions,set())
        self.assertIsNone(current)
        self.assertAlmostEqual(cash,1500.)
        self.assertEqual(equity,0.)
        self.assertEqual(path.tolist(),[1000.,1200.,1500.])

    def test_unexplained_gap_raises(self):
        dates=pd.to_datetime(["2020-01-02","2020-01-03","2020-01-06"])
        prices=pd.DataFrame({"A":[10.,12.,None]},index=dates)
        actions=pd.DataFrame(columns=["ticker","effective_date","cash_per_share","successor","shares_per_share"])
        with self.assertRaisesRegex(ValueError,"Unresolved missing prices"):
            lot_path("A",dates[0],1000,prices,prices,actions,set())

    def test_timed_cashflows(self):
        result=xirr(pd.to_datetime(["2020-01-01","2021-01-01"]),[1000,1000],"2022-01-01",2310)
        self.assertAlmostEqual(result,.1,places=3)

    def test_snapshot_reconciles(self):
        path=Path(__file__).parent/"results"
        summary=json.loads((path/"hold_summary.json").read_text())
        for mode in ("next_close","calendar"):
            lots=pd.read_csv(path/f"hold_{mode}_lots.csv")
            annual=pd.read_csv(path/f"hold_{mode}_annual.csv")
            stats=summary[mode]
            self.assertEqual(lots.holding_year.tolist(),list(range(1997,2027)))
            self.assertEqual(annual.contributions.tolist(),[1000*i for i in range(1,31)])
            self.assertEqual(lots.ticker.iloc[-1],"SNDK")
            self.assertAlmostEqual(lots.ending_value.sum(),stats["ending_value"],places=6)
            self.assertAlmostEqual(lots.spy_ending_value.sum(),stats["spy_ending_value"],places=6)
            self.assertAlmostEqual(lots.cash_value.sum()+lots.equity_value.sum(),stats["ending_value"],places=6)
            self.assertAlmostEqual(annual.strategy_value.iloc[-1],stats["ending_value"],places=6)
            self.assertAlmostEqual(stats["roi"],stats["ending_value"]/stats["contributions"]-1)

if __name__=="__main__":
    unittest.main()
