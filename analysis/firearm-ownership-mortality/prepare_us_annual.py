"""Build yearly US estimated firearm sales and firearm mortality (1999-2025).

Requires Python 3 and Poppler's pdftotext. Downloaded inputs are cached only
when --cache is supplied; the output CSV and source manifest are committed.
"""
import argparse
import csv
import hashlib
import json
import re
import subprocess
import tempfile
from collections import defaultdict
from pathlib import Path
from urllib.request import Request, urlopen

HERE = Path(__file__).resolve().parent
START, END = 1999, 2025
URLS = {
    "nics.csv": (
        "https://raw.githubusercontent.com/data-liberation-project/"
        "nics-firearm-background-checks/main/data/nics-firearm-background-checks.csv"
    ),
    "cdc-historical.pdf": (
        "https://www.cdc.gov/nchs/data/nvsr/nvsr70/nvsr70-08-tables-508.pdf"
    ),
    "cdc.json": (
        "https://data.cdc.gov/resource/t6u2-f84c.json?$limit=1000&"
        "$where=type%3D%27year%27"
    ),
    "population.json": (
        "https://api.worldbank.org/v2/country/USA/indicator/SP.POP.TOTL?"
        "date=1999:2025&format=json&per_page=100"
    ),
}
TERRITORIES = {"American Samoa", "Guam", "Mariana Islands", "Puerto Rico",
               "Virgin Islands"}


def download(cache, name):
    path = cache / name
    if not path.exists():
        request = Request(URLS[name], headers={"User-Agent": "Research data fetch/1.0"})
        with urlopen(request, timeout=90) as response:
            path.write_bytes(response.read())
    return path


def sales(path):
    """Brauer/NYT approximation: 1.1 single-category checks, 2 multiple."""
    counts = defaultdict(lambda: [0, 0, 0])
    seen = set()
    states_by_month = defaultdict(set)
    with path.open(encoding="utf-8-sig", newline="") as stream:
        for row in csv.DictReader(stream):
            year, month = map(int, row["month"].split("-"))
            state = row["state"]
            if not START <= year <= END or state in TERRITORIES:
                continue
            key = (year, month, state)
            assert key not in seen, key
            seen.add(key)
            states_by_month[year, month].add(state)
            # These three fields are populated throughout the selected years.
            h, long, multiple = (int(row[k]) for k in ("handgun", "long_gun", "multiple"))
            assert min(h, long, multiple) >= 0
            counts[year][0] += h
            counts[year][1] += long
            # California multiple-check reporting is inconsistent (NYT method).
            if state != "California":
                counts[year][2] += multiple
    states = states_by_month[START, 1]
    assert len(states) == 51 and "District of Columbia" in states
    assert all(states_by_month[y, m] == states
               for y in range(START, END + 1) for m in range(1, 13))
    return counts


def historical_deaths(path):
    # NVSR 70(8), Table I-26, PDF page 88, total both-sexes number.
    page = subprocess.check_output(
        ["pdftotext", "-layout", "-f", "88", "-l", "88", str(path), "-"],
        text=True,
    )
    assert "Table I–26." in page and "injury by firearms" in page
    result = {}
    for line in page.splitlines():
        match = re.match(r"^\s*(\d{4})[.\s]+(\d{1,3}(?:,\d{3})+)\s+", line)
        if not match:
            continue
        year, count = int(match[1]), int(match[2].replace(",", ""))
        if year in result:
            assert result[year] == count
        result[year] = count
    assert set(result) == set(range(START, 2020))
    return result


def current_deaths(path):
    result = {}
    stamps = {}
    for row in json.loads(path.read_text()):
        if (row["geoid"], row["intent"], row["type"]) != ("USA", "FA_Deaths", "year"):
            continue
        year = int(row["period"][:4])
        if not START <= year <= END:
            continue
        assert year not in result
        result[year] = int(row["count"])
        stamps[year] = row["data_as_of"][:10]
    assert set(result) == set(range(2019, END + 1))
    return result, stamps


def population(path):
    meta, rows = json.loads(path.read_text())
    assert meta["pages"] == 1
    result = {int(row["date"]): int(row["value"]) for row in rows
              if row["countryiso3code"] == "USA" and row["value"] is not None}
    assert set(result) == set(range(START, END + 1))
    assert all(v > 0 for v in result.values())
    return result


def main(cache):
    paths = {name: download(cache, name) for name in URLS}
    counts = sales(paths["nics.csv"])
    old = historical_deaths(paths["cdc-historical.pdf"])
    current, stamps = current_deaths(paths["cdc.json"])
    assert old[2019] == current[2019] == 39707
    deaths = {**old, **current}
    pop = population(paths["population.json"])
    fields = ["year", "handgun_checks", "long_gun_checks", "multiple_checks_ex_ca",
              "estimated_sales", "firearm_deaths", "population",
              "estimated_sales_per_100k", "firearm_deaths_per_100k",
              "mortality_source", "cdc_data_as_of"]
    with (HERE / "us_annual.csv").open("w", encoding="utf-8", newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=fields, lineterminator="\n")
        writer.writeheader()
        for year in range(START, END + 1):
            h, long, multi = counts[year]
            estimate = (11 * (h + long) + 20 * multi + 5) // 10
            writer.writerow(dict(
                year=year, handgun_checks=h, long_gun_checks=long,
                multiple_checks_ex_ca=multi, estimated_sales=estimate,
                firearm_deaths=deaths[year], population=pop[year],
                estimated_sales_per_100k=round(100000 * estimate / pop[year], 6),
                firearm_deaths_per_100k=round(100000 * deaths[year] / pop[year], 6),
                mortality_source="CDC NVSR Table I-26" if year < 2019 else "CDC national injury dashboard",
                cdc_data_as_of=stamps.get(year, ""),
            ))
    manifest = {name: {"url": URLS[name],
                       "sha256": hashlib.sha256(path.read_bytes()).hexdigest()}
                for name, path in paths.items()}
    (HERE / "us_annual_sources.json").write_text(
        json.dumps(manifest, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    print(f"Verified {END - START + 1} complete years, including 2019 CDC overlap.")


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--cache", type=Path)
    args = parser.parse_args()
    if args.cache:
        args.cache.mkdir(parents=True, exist_ok=True)
        main(args.cache)
    else:
        with tempfile.TemporaryDirectory() as directory:
            main(Path(directory))
