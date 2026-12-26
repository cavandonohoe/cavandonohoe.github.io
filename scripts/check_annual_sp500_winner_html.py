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
                    self.card = {"value": "", "label": ""}
                    self.groups[self.group].append(self.card)
        elif self.card is not None:
            if tag == "strong" and "sp500-metric-value" in classes:
                self.capture = "value"
            if tag == "span" and "sp500-metric-label" in classes:
                self.capture = "label"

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

    rotation = json.loads((results_dir / "summary.json").read_text())
    hold = json.loads((results_dir / "hold_summary.json").read_text())["next_close"]
    expected = {
        "rotation-summary": [
            (money(rotation["calendar"]["ending_value"]), "Calendar-close strategy"),
            (money(rotation["next_close"]["ending_value"]), "Next-close strategy"),
            (money(rotation["calendar"]["spy_ending_value"]), "Buy and hold SPY"),
        ],
        "hold-summary": [
            (money(hold["ending_value"]), "Winner portfolio"),
            (money(hold["spy_ending_value"]), "SPY portfolio"),
            (money(hold["contributions"]), "Total contributed"),
        ],
    }

    parsed = MetricParser()
    parsed.feed(html)
    if parsed.leaked_markup:
        raise ValueError("Summary card markup was rendered as literal code")
    for group, values in expected.items():
        actual = [(c["value"].strip(), c["label"].strip()) for c in parsed.groups.get(group, [])]
        if actual != values:
            raise ValueError(f"{group}: expected three rendered cards {values}; got {actual}")
    print("Verified six rendered summary cards and their values; no escaped card markup.")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("html", type=Path)
    parser.add_argument(
        "--results-dir", type=Path,
        default=Path(__file__).resolve().parents[1] / "analysis" / "annual-sp500-winner" / "results",
    )
    args = parser.parse_args()
    validate(args.html.read_text(encoding="utf-8"), args.results_dir)
