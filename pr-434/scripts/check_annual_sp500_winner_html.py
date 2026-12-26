"""Fail the site build if the annual-winner summary cards are not rendered."""
import argparse
from html.parser import HTMLParser
import json
from pathlib import Path


class MetricParser(HTMLParser):
    def __init__(self):
        super().__init__(convert_charrefs=True)
        self.groups = {}
        self.group = None
        self.depth = 0
        self.card = None
        self.capture = None
        self.pre_depth = 0
        self.leaked_markup = False

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        classes = attrs.get("class", "").split()
        if tag == "pre":
            self.pre_depth += 1
        if tag == "div":
            if attrs.get("id") in ("rotation-summary", "hold-summary"):
                if self.group is not None or self.pre_depth or attrs["id"] in self.groups:
                    raise ValueError("Duplicated or invalid summary card group")
                if "sp500-metric-cards" not in classes:
                    raise ValueError("Summary group lacks its layout class")
                self.group = attrs["id"]
                self.groups[self.group] = []
                self.depth = 1
            elif self.group is not None:
                self.depth += 1
                if "sp500-metric-card" in classes:
                    if self.depth != 2:
                        raise ValueError("Summary cards must be direct children of their group")
                    self.card = {"value": "", "label": "", "growth": "", "annualized": ""}
                    self.groups[self.group].append(self.card)
        elif self.card is not None:
            if tag == "strong" and "sp500-metric-value" in classes:
                self.capture = "value"
            if tag == "span" and "sp500-metric-label" in classes:
                self.capture = "label"
            if tag == "span" and "sp500-metric-growth" in classes:
                self.capture = "growth"
            if tag == "span" and "sp500-metric-annualized" in classes:
                self.capture = "annualized"

    def handle_endtag(self, tag):
        if tag == "pre":
            self.pre_depth -= 1
        if tag in ("strong", "span"):
            self.capture = None
        if tag == "div" and self.group is not None:
            if self.depth == 2:
                self.card = None
                self.capture = None
            self.depth -= 1
            if not self.depth:
                self.group = None

    def handle_data(self, data):
        if self.pre_depth and ("<div" in data and ("col-sm-4" in data or "sp500-metric" in data)):
            self.leaked_markup = True
        if self.card is not None and self.capture is not None:
            self.card[self.capture] += data


def validate(html, results_dir):
    def money(value):
        return f"${value:,.0f}"

    def pct(value):
        return f"{value * 100:+,.2f}%" if value else "0.00%"

    def investment_card(ending, label, invested, rate, growth_label, rate_label):
        return (money(ending), label,
                f"{pct(ending / invested - 1)} {growth_label}",
                f"{pct(rate)} {rate_label}")

    rotation = json.loads((results_dir / "summary.json").read_text())
    hold = json.loads((results_dir / "hold_summary.json").read_text())["next_close"]
    calendar = rotation["calendar"]
    next_close = rotation["next_close"]
    expected = {
        "rotation-summary": [
            investment_card(calendar["ending_value"], "Calendar-close strategy",
                            calendar["initial"], calendar["cagr"],
                            "total growth", "annualized (CAGR)"),
            investment_card(next_close["ending_value"], "Next-close strategy",
                            next_close["initial"], next_close["cagr"],
                            "total growth", "annualized (CAGR)"),
            investment_card(calendar["spy_ending_value"], "Buy and hold SPY",
                            calendar["initial"], calendar["spy_cagr"],
                            "total growth", "annualized (CAGR)"),
        ],
        "hold-summary": [
            investment_card(hold["ending_value"], "Winner portfolio",
                            hold["contributions"], hold["xirr"],
                            "total ROI", "annualized (XIRR)"),
            investment_card(hold["spy_ending_value"], "SPY portfolio",
                            hold["contributions"], hold["spy_xirr"],
                            "total ROI", "annualized (XIRR)"),
            (money(hold["contributions"]), "Total contributed",
             f'{hold["contribution_count"]} annual deposits of {money(hold["annual_contribution"])}', ""),
        ],
    }

    parsed = MetricParser()
    parsed.feed(html)
    if parsed.leaked_markup:
        raise ValueError("Summary card markup was rendered as literal code")
    for group, values in expected.items():
        actual = [tuple(c[k].strip() for k in ("value", "label", "growth", "annualized"))
                  for c in parsed.groups.get(group, [])]
        if actual != values:
            raise ValueError(f"{group}: expected three rendered cards {values}; got {actual}")
    print("Verified six summary cards, their values, total growth/ROI and annualized returns.")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("html", type=Path)
    parser.add_argument(
        "--results-dir", type=Path,
        default=Path(__file__).resolve().parents[1] / "analysis" / "annual-sp500-winner" / "results",
    )
    args = parser.parse_args()
    validate(args.html.read_text(encoding="utf-8"), args.results_dir)
