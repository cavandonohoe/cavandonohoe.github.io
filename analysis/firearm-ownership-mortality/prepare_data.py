"""Rebuild the paired source snapshot from the two original PDFs.

Usage: python analysis/firearm-ownership-mortality/prepare_data.py
Requires pdftotext (Poppler). Downloads two PDFs to a temporary directory.
"""
import csv
import re
import subprocess
import tempfile
from pathlib import Path
from urllib.request import urlretrieve

OWNERSHIP_URL = (
    "https://www.smallarmssurvey.org/sites/default/files/resources/"
    "SAS-BP-Civilian-held-firearms-annexe.pdf"
)
MORTALITY_URL = (
    "https://ntc-legacy-assets.s3.amazonaws.com/document_dev/2018/09/02/"
    "jama_Naghavi_2018_oi_180081_1535921122756_13028291_ver1.0.pdf"
)
OECD_2017 = set(
    ("AUS AUT BEL CAN CHL CZE DNK EST FIN FRA DEU GRC HUN ISL IRL ISR "
     "ITA JPN KOR LVA LUX MEX NLD NZL NOR POL PRT SVK SVN ESP SWE CHE "
     "TUR GBR USA").split()
)


def extract_ownership(text):
    rows = {}
    for line in text.splitlines():
        parts = re.split(r"\s{2,}", line.strip())
        if not re.fullmatch(r"[A-Z]{3}", parts[0]):
            continue
        # Do not rely on exact alignment of region fields (Kosovo, etc.).
        match = re.search(
            r"([\d,]+)\s{2,}([\d,]+|-)\s{2,}(\d+\.\d)\s{2,}[123]\s{2,}",
            line,
        )
        if not match:
            raise ValueError(f"Unparsed ownership row: {line}")
        population, guns = (int(x.replace(",", "")) if x != "-" else 0 for x in match.groups()[:2])
        code = parts[0]
        assert code not in rows, code
        rows[code] = (population, guns, float(match[3]))
    # The UK is represented by three constituent reporting areas in the annex.
    population = sum(rows[x][0] for x in ("ENG", "NIR", "SCO"))
    guns = sum(rows[x][1] for x in ("ENG", "NIR", "SCO"))
    rows["GBR"] = (population, guns, round(100 * guns / population, 1))
    assert rows["USA"][2] == 120.5
    return rows


def extract_mortality(text):
    rows = {}
    for page in text.split("\f"):
        if not re.search(r"Figure [1-8]\. Number of Firearm Deaths", page):
            continue
        lines = page.splitlines()
        for i, line in enumerate(lines):
            parts = re.split(r"\s{2,}", line.strip())
            if len(parts) < 7 or not re.fullmatch(r"\d+\.\d", parts[4]):
                continue
            if not re.fullmatch(r"\d[\d .]*", parts[1]):
                continue
            name = parts[0]
            next_name = re.split(r"\s{2,}", lines[i + 1].strip())[0]
            code_match = re.search(r"\(([A-Z]{3})\)", name)
            if not code_match:
                code_match = re.search(r"\(([A-Z]{3})\)", next_name)
                if code_match:
                    name += " " + next_name
            if not code_match:
                continue  # Global totals and subcauses, not country rows.
            code = code_match[1]
            assert code not in rows, code
            rows[code] = (name.split(" (")[0], float(parts[4]))
    assert len(rows) == 195, len(rows)
    assert rows["USA"][1] == 10.6
    return rows


def main():
    with tempfile.TemporaryDirectory() as temp:
        texts = []
        for url in (OWNERSHIP_URL, MORTALITY_URL):
            pdf = Path(temp) / "source.pdf"
            urlretrieve(url, pdf)
            texts.append(subprocess.check_output(
                ["pdftotext", "-layout", str(pdf), "-"], text=True
            ))
    write_snapshot(*texts)


def write_snapshot(ownership_text, mortality_text):
    ownership = extract_ownership(ownership_text)
    mortality = extract_mortality(mortality_text)
    missing = sorted(set(mortality) - set(ownership))
    print("GBD rows without Small Arms Survey ownership:", missing)
    assert set(missing) == set(), missing
    path = Path(__file__).with_name("data.csv")
    with path.open("w", newline="", encoding="utf-8") as file:
        writer = csv.writer(file, lineterminator="\n")
        writer.writerow(("code", "country", "guns_per_100", "deaths_per_100k",
                         "oecd_2017"))
        for code, (name, rate) in sorted(mortality.items()):
            if code in ownership:
                writer.writerow((code, name, ownership[code][2], rate,
                                 int(code in OECD_2017)))


if __name__ == "__main__":
    main()
