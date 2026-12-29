"""Build US firearm deaths by intent (1999-2025) and state suicide/homicide
by method (2022-2024 pooled).

Requires Python 3 and Poppler's pdftotext. Downloaded inputs are cached only
when --cache is supplied; the output CSVs and source manifest are committed.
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
from urllib.parse import quote
from urllib.request import Request, urlopen

HERE = Path(__file__).resolve().parent
START, END = 1999, 2025
STATE_YEARS = (2022, 2023, 2024)
NT65_FILTER = ("injury_mechanism=Firearm&sex=Both%20sexes&age_years=All%20Ages"
               "&race=All%20races")
URLS = {
    "nchs-injury-mortality.json": (
        "https://data.cdc.gov/resource/nt65-c7a7.json?$limit=5000&" + NT65_FILTER
    ),
    "nvsr68-09-final-2017.pdf": (
        "https://www.cdc.gov/nchs/data/nvsr/nvsr68/nvsr68_09-508.pdf"
    ),
    "nvsr69-13-final-2018.pdf": (
        "https://www.cdc.gov/nchs/data/nvsr/nvsr69/nvsr69-13-508.pdf"
    ),
    "nvsr70-08-tables-2019.pdf": (
        "https://www.cdc.gov/nchs/data/nvsr/nvsr70/nvsr70-08-tables-508.pdf"
    ),
    "cdc-national.json": (
        "https://data.cdc.gov/resource/t6u2-f84c.json?$limit=1000&"
        "$where=type%3D%27year%27"
    ),
    "cdc-state.json": (
        "https://data.cdc.gov/resource/fpsi-y8tj.json?$limit=50000&$where="
        + quote("period in ('2022','2023','2024')", safe="")
    ),
    "census-state-population.csv": (
        "https://www2.census.gov/programs-surveys/popest/datasets/2020-2024/"
        "state/totals/NST-EST2024-ALLDATA.csv"
    ),
}
# (file, PDF page, year) for the injury mechanism-and-intent tables.
NVSR_TABLES = [
    ("nvsr68-09-final-2017.pdf", 51, 2017),
    ("nvsr69-13-final-2018.pdf", 57, 2018),
    ("nvsr70-08-tables-2019.pdf", 54, 2019),
]
INTENTS = {
    "Suicide": "suicide",
    "Homicide": "homicide",
    "Unintentional": "unintentional",
    "Undetermined": "undetermined",
    "Legal intervention/war": "legal_intervention",
}


def download(cache, name):
    path = cache / name
    if not path.exists():
        request = Request(URLS[name], headers={"User-Agent": "Research data fetch/1.0"})
        with urlopen(request, timeout=90) as response:
            path.write_bytes(response.read())
    return path


def nchs_injury(path):
    """NCHS Injury Mortality: United States, firearm rows, 1999-2016."""
    result = defaultdict(dict)
    for row in json.loads(path.read_text()):
        year, intent = int(row["year"]), row["injury_intent"]
        key = "total" if intent == "All Intentions" else INTENTS[intent]
        assert key not in result[year], (year, key)
        result[year][key] = int(row["deaths"])
    assert set(result) == set(range(START, 2017))
    for year, values in result.items():
        assert len(values) == 6, year
        assert sum(values[k] for k in INTENTS.values()) == values["total"], year
    return result


def nvsr_firearm(path, page, year):
    text = subprocess.check_output(
        ["pdftotext", "-layout", "-f", str(page), "-l", str(page), str(path), "-"],
        text=True,
    )
    assert "mechanism and intent of death" in text and str(year) in text
    lines = text.splitlines()
    starts = [i for i, line in enumerate(lines)
              if re.match(r"^\s*Firearm[ .]", line) and "U01.4" in line]
    assert len(starts) == 1, (path, starts)
    number = r"(\d{1,3}(?:,\d{3})*)\s+\d+\.\d"

    def count(line):
        return int(re.search(r"\)\s+" + number, line)[1].replace(",", ""))

    values = {"total": count(lines[starts[0]])}
    for line in lines[starts[0] + 1:starts[0] + 6]:
        label = re.match(r"^\s*([A-Za-z/ ]+?)[ .]*\(", line)[1].strip()
        values[INTENTS[label]] = count(line)
    assert len(values) == 6
    assert sum(values[k] for k in INTENTS.values()) == values["total"], year
    return values


def dashboard_national(path):
    result = defaultdict(dict)
    stamps = {}
    keys = {"FA_Deaths": "total", "FA_Suicide": "suicide", "FA_Homicide": "homicide"}
    for row in json.loads(path.read_text()):
        if row["geoid"] != "USA" or row["type"] != "year" or row["intent"] not in keys:
            continue
        year = int(row["period"][:4])
        if not 2019 <= year <= END:
            continue
        key = keys[row["intent"]]
        assert key not in result[year]
        result[year][key] = int(row["count"])
        stamps[year] = row["data_as_of"][:10]
    assert set(result) == set(range(2019, END + 1))
    assert all(len(v) == 3 for v in result.values())
    return result, stamps


def census_population(path):
    result = {}
    with path.open(encoding="latin-1", newline="") as stream:
        for row in csv.DictReader(stream):
            if row["SUMLEV"] != "040" or row["STATE"] == "72":
                continue
            result[row["STATE"]] = {
                year: int(row[f"POPESTIMATE{year}"]) for year in STATE_YEARS
            }
    assert len(result) == 51 and "11" in result
    return result


def dashboard_state(path, population):
    counts = defaultdict(lambda: defaultdict(int))
    names = {}
    seen = set()
    stamps = set()
    worst = 0.0
    for row in json.loads(path.read_text()):
        year = int(row["period"])
        assert year in STATE_YEARS
        key = (row["geoid"], row["intent"], year)
        assert key not in seen, key
        seen.add(key)
        stamps.add(row["data_as_of"][:10])
        if row["intent"] == "Drug_OD":
            continue
        # Suppressed cells ("1-9") would make pooled counts inexact.
        assert row["count_sup"].isdigit(), key
        count = int(row["count_sup"])
        counts[row["geoid"]][row["intent"]] += count
        names[row["geoid"]] = row["name"]
        # The dashboard publishes crude rates (one decimal) using its own
        # population vintage. Census Vintage 2024 (with revised migration)
        # should agree within a few percent where counts are not tiny.
        if count >= 20:
            recomputed = 100000 * count / population[row["geoid"]][year]
            worst = max(worst, abs(recomputed / float(row["rate"]) - 1))
    assert set(counts) == set(population), set(counts) ^ set(population)
    assert len(seen) == 51 * 6 * len(STATE_YEARS)
    assert len(stamps) == 1
    assert worst < 0.05, worst
    return counts, names, stamps.pop(), worst


def main(cache):
    paths = {name: download(cache, name) for name in URLS}
    intent = nchs_injury(paths["nchs-injury-mortality.json"])
    for name, page, year in NVSR_TABLES:
        intent[year] = nvsr_firearm(paths[name], page, year)
    current, stamps = dashboard_national(paths["cdc-national.json"])
    for key in ("total", "suicide", "homicide"):
        assert current[2019][key] == intent[2019][key], key
    detail = ["unintentional", "undetermined", "legal_intervention"]
    fields = ["year", "total", "suicide", "homicide", "other", *detail,
              "source", "cdc_data_as_of"]
    with (HERE / "us_firearm_intent.csv").open("w", encoding="utf-8",
                                               newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=fields, lineterminator="\n")
        writer.writeheader()
        for year in range(START, END + 1):
            values = intent[year] if year <= 2019 else current[year]
            other = values["total"] - values["suicide"] - values["homicide"]
            assert other >= 0
            if year <= 2016:
                source = "NCHS Injury Mortality: United States"
            elif year <= 2019:
                source = "CDC/NCHS NVSR final death data"
            else:
                source = "CDC national injury dashboard"
            writer.writerow(dict(
                year=year, total=values["total"], suicide=values["suicide"],
                homicide=values["homicide"], other=other,
                **{k: values.get(k, "") for k in detail},
                source=source, cdc_data_as_of=stamps[year] if year > 2019 else "",
            ))

    population = census_population(paths["census-state-population.csv"])
    counts, names, state_stamp, worst = dashboard_state(
        paths["cdc-state.json"], population)
    rows = []
    for geoid in sorted(counts):
        c = counts[geoid]
        pop = sum(population[geoid].values())
        assert c["All_Suicide"] >= c["FA_Suicide"] > 0
        assert c["All_Homicide"] >= c["FA_Homicide"] > 0

        def rate(n):
            return round(100000 * n / pop, 4)

        rows.append(dict(
            fips=geoid, state=names[geoid], person_years=pop,
            firearm_deaths=c["FA_Deaths"],
            firearm_suicide=c["FA_Suicide"],
            nonfirearm_suicide=c["All_Suicide"] - c["FA_Suicide"],
            firearm_homicide=c["FA_Homicide"],
            nonfirearm_homicide=c["All_Homicide"] - c["FA_Homicide"],
            firearm_suicide_per_100k=rate(c["FA_Suicide"]),
            nonfirearm_suicide_per_100k=rate(c["All_Suicide"] - c["FA_Suicide"]),
            firearm_homicide_per_100k=rate(c["FA_Homicide"]),
            nonfirearm_homicide_per_100k=rate(c["All_Homicide"] - c["FA_Homicide"]),
        ))
    with (HERE / "state_suicide_homicide.csv").open("w", encoding="utf-8",
                                                    newline="") as stream:
        writer = csv.DictWriter(stream, fieldnames=list(rows[0]), lineterminator="\n")
        writer.writeheader()
        writer.writerows(rows)

    manifest = {name: {"url": URLS[name],
                       "sha256": hashlib.sha256(path.read_bytes()).hexdigest()}
                for name, path in paths.items()}
    manifest["cdc-state.json"]["data_as_of"] = state_stamp
    (HERE / "intent_states_sources.json").write_text(
        json.dumps(manifest, indent=2, sort_keys=True) + "\n", encoding="utf-8")
    print(f"Wrote {END - START + 1} national years and {len(rows)} states "
          f"(max relative rate difference vs CDC {worst:.1%}).")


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
