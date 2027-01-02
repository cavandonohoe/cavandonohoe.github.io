import io
import json
import unittest
import zipfile
from pathlib import Path

import numpy as np
import pandas as pd
from pandas.testing import assert_frame_equal

from backtest import sha256
from extensions import (INDUSTRIES, crash_episodes, monthly_returns,
                        rolling_five_year, rolling_summary, sector_rotation)


class TestExtensions(unittest.TestCase):
    def test_parse_value_weighted_monthly_only(self):
        buffer = io.BytesIO()
        with zipfile.ZipFile(buffer, "w") as z:
            z.writestr("sample.csv", "Average Value Weighted Returns -- Monthly\n"
                       ", BusEq,Hlth \n199601,10,-99.99\n199602,0,2\n\n"
                       "Average Equal Weighted Returns -- Monthly\n"
                       ",BusEq,Hlth\n199601,80,80\n")
        data = monthly_returns(buffer.getvalue())
        self.assertEqual(list(data.columns), ["BusEq", "Hlth"])
        self.assertAlmostEqual(data.iloc[0, 0], .1)
        self.assertTrue(np.isnan(data.iloc[0, 1]))
        self.assertEqual(len(data), 2)

    def test_rotation_has_no_same_year_selection_and_excludes_partial(self):
        idx = pd.period_range("1996-01", "1998-02", freq="M")
        industry = pd.DataFrame(0., index=idx, columns=INDUSTRIES)
        industry.loc["1996", "Hlth"] = .02
        industry.loc["1997", "BusEq"] = .03
        industry.loc["1997", "Hlth"] = -.01
        market = pd.Series(.005, index=idx)
        annual = sector_rotation(industry, market)
        self.assertEqual(annual.year.tolist(), [1997])
        self.assertEqual(annual.winner.tolist(), ["Hlth"])
        self.assertAlmostEqual(annual.winner_return.iloc[0], .99**12 - 1)
        self.assertFalse(annual.beat_market.iloc[0])

    def test_one_crash_per_recovery_cycle_and_ongoing(self):
        idx = pd.period_range("2000-01", periods=6, freq="M")
        data = pd.DataFrame({"BusEq": [.1, -.25, -.1, .8, -.15, -.2],
                             "Hlth": [0, .03, -.01, 0, .01, .01],
                             "Chips": [0]*6, "market": [0]*6}, index=idx)
        result = crash_episodes(data)
        self.assertEqual(len(result), 2)
        self.assertEqual(result.peak.tolist(), ["2000-01", "2000-04"])
        self.assertEqual(result.trough.tolist(), ["2000-03", "2000-06"])
        self.assertEqual(result.ongoing.tolist(), [False, True])
        self.assertAlmostEqual(result.Hlth_return.iloc[0], 1.03*.99 - 1)
        self.assertTrue(result.healthcare_outperformed.all())

    def test_rolling_reset(self):
        dates = pd.date_range("2000-01-31", periods=62, freq="ME")
        monthly = pd.DataFrame({"date": dates, "strategy_value": 100.,
                                "spy_value": 100.})
        result = rolling_five_year(monthly)
        self.assertEqual(len(result), 2)
        self.assertEqual(result.start.tolist(), ["2000-01-31", "2000-02-29"])
        self.assertEqual(result.as_of.tolist(), ["2005-01-31", "2005-02-28"])
        self.assertTrue(np.allclose(result.ending_value, result.contributions))
        self.assertTrue(np.allclose(result.xirr, 0))
        self.assertEqual(rolling_summary(result)["loss_frequency"], 0)

    def test_committed_rolling_and_industry_metrics_reconcile(self):
        folder = Path(__file__).parent / "results"
        source = folder / "next_close_monthly.csv"
        expected = json.loads((folder / "rolling_five_year_estimate_summary.json").read_text())
        self.assertEqual(expected["source_sha256"], sha256(source))
        windows = rolling_five_year(pd.read_csv(source))
        saved = pd.read_csv(folder / "rolling_five_year_estimate.csv")
        assert_frame_equal(windows, saved, check_dtype=False)
        stats = rolling_summary(windows)
        self.assertEqual(stats["windows"], 300)
        for k in ("loss_frequency", "outperform_frequency", "underperform_frequency",
                  "median_roi", "median_xirr"):
            self.assertAlmostEqual(stats[k], expected[k])
        for k in ("best", "worst"):
            self.assertEqual(stats[k]["start"], expected[k]["start"])
            self.assertAlmostEqual(stats[k]["ending_value"], expected[k]["ending_value"])
        annual = pd.read_csv(folder / "industry_rotation_annual.csv")
        crashes = pd.read_csv(folder / "technology_crashes.csv")
        industry = json.loads((folder / "industry_research_summary.json").read_text())
        self.assertEqual(len(annual), industry["years"])
        self.assertAlmostEqual(annual.beat_market.mean(), industry["beat_market_frequency"])
        self.assertAlmostEqual(annual.repeated_winner.mean(), industry["repeat_winner_frequency"])
        for trigger, rows in crashes.groupby("trigger"):
            self.assertEqual(len(rows), industry["crash_counts"][trigger])
            self.assertAlmostEqual(rows.healthcare_outperformed.mean(),
                                   industry["healthcare_outperformance_by_trigger"][trigger])
            self.assertTrue((rows[f"{trigger}_return"] <= -.20).all())


if __name__ == "__main__":
    unittest.main()
