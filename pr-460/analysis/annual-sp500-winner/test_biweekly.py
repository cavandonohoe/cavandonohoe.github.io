import json
import unittest
from pathlib import Path

import pandas as pd
from pandas.testing import assert_frame_equal
from biweekly import simulate, estimate_path
from backtest import run, sha256
import test_backtest


class TestBiweekly(unittest.TestCase):
    def test_payday_weekend_and_no_restart_at_new_year(self):
        dates = pd.to_datetime(["2023-12-22", "2023-12-29", "2024-01-02",
                                "2024-01-08", "2024-01-19", "2024-01-22"])
        p = pd.DataFrame({"date": dates, "ticker": ["A", "A", "B", "B", "B", "B"],
                          "strategy_value": [100, 110, 120, 150, 200, 250],
                          "spy_value": [100]*len(dates)})
        out, s = simulate(p)
        # Jan 5 is absent in fixture; first next session is Jan 8.
        self.assertEqual(out.loc[out.contribution > 0, "date"].tolist(),
                         list(pd.to_datetime(["2023-12-22", "2024-01-08", "2024-01-19"])))
        self.assertEqual(s["contributions"], 3000)
        self.assertAlmostEqual(s["ending_value"], 1000*250/100 + 1000*250/150 + 1000*250/200)
        self.assertEqual(s["spy_ending_value"], 3000)
        self.assertAlmostEqual(s["spy_xirr"], 0, places=10)
        self.assertAlmostEqual(out.strategy_value.iloc[3], 2500)

    def test_rotation_day_contribution_uses_new_unit_value(self):
        p = pd.DataFrame({"date": pd.to_datetime(["2023-12-19", "2024-01-02", "2024-01-16"]),
                          "ticker": ["A", "B", "B"], "strategy_value": [100, 50, 100],
                          "spy_value": [100, 100, 100]})
        out, s = simulate(p)
        self.assertAlmostEqual(s["ending_value"], 4000)
        self.assertAlmostEqual(s["unit_max_drawdown"], -.5)
        self.assertEqual(s["balance_max_drawdown"], 0)
        self.assertEqual(out.contribution.tolist(), [1000, 1000, 1000])
        with self.assertRaisesRegex(ValueError, "Untradable contribution"):
            simulate(p, halted={("B", pd.Timestamp("2024-01-02"))})

    def test_scaled_contributions_and_no_future_deposit(self):
        p = pd.DataFrame({"date": pd.date_range("2024-01-02", "2024-01-29"),
                          "ticker": "A", "strategy_value": 100., "spy_value": 100.})
        _, s = simulate(p)
        _, double = simulate(p, 2000)
        self.assertEqual(s["contribution_count"], 2)
        self.assertEqual(double["ending_value"], 2*s["ending_value"])
        self.assertAlmostEqual(double["xirr"], s["xirr"])

    def test_estimate_interpolates_and_is_labeled(self):
        p = pd.DataFrame({"date": ["2024-01-02", "2024-01-30"],
                          "strategy_value": [100., 400.], "spy_value": [100., 100.]})
        path = estimate_path(p)
        self.assertAlmostEqual(path.strategy_value.iloc[14], 200)
        _, s = simulate(path, estimate=True)
        self.assertEqual(s["method"], "monthly_log_interpolation_estimate")
        self.assertAlmostEqual(s["ending_value"], 7000)
        self.assertAlmostEqual(s["spy_ending_value"], 3000)

    def test_daily_rotation_integration(self):
        fixture = test_backtest.TestBacktest()
        fixture.setUp()
        annual, daily = run(fixture.prices, fixture.members, set(), 2024, 2025,
                            1000, "next_close")
        self.assertEqual(annual.ticker.tolist(), ["S000", "S001"])
        out, summary = simulate(daily)
        self.assertEqual(summary["method"], "daily_next_close")
        self.assertEqual(out.date.tolist(), daily.date.tolist())
        for date in out.loc[out.contribution > 0, "date"]:
            self.assertIn(date, fixture.prices.index)
        self.assertAlmostEqual(summary["ending_value"],
            sum(row.contribution * daily.strategy_value.iloc[-1] /
                daily.loc[daily.date == row.date, "strategy_value"].iloc[0]
                for row in out.itertuples() if row.contribution > 0))

    def test_committed_estimate_reproduces(self):
        folder = Path(__file__).parent / "results"
        expected = json.loads((folder / "biweekly_estimate_summary.json").read_text())
        path = estimate_path(pd.read_csv(folder / "next_close_monthly.csv"))
        out, s = simulate(path, estimate=True)
        self.assertEqual(expected["source_hashes"]["next_close_monthly.csv"],
                         sha256(folder / "next_close_monthly.csv"))
        self.assertEqual(s["contribution_count"], 783)
        self.assertEqual(s["contributions"], 783000)
        for key, val in s.items():
            if isinstance(val, float):
                self.assertAlmostEqual(val, expected[key], delta=max(1e-8, abs(val)*1e-10))
            else:
                self.assertEqual(val, expected[key])
        monthly = pd.concat([out.iloc[:1], out.groupby(out.date.dt.to_period("M")).tail(1)])
        expected_monthly = pd.read_csv(folder / "biweekly_estimate_monthly.csv", parse_dates=["date"])
        assert_frame_equal(monthly.drop_duplicates("date").reset_index(drop=True),
                           expected_monthly, check_dtype=False)
        annual = out.groupby(out.date.dt.year).tail(1).copy()
        annual.insert(0, "year", annual.date.dt.year)
        expected_annual = pd.read_csv(folder / "biweekly_estimate_annual.csv", parse_dates=["date"])
        assert_frame_equal(annual.reset_index(drop=True), expected_annual, check_dtype=False)


if __name__ == "__main__":
    unittest.main()
