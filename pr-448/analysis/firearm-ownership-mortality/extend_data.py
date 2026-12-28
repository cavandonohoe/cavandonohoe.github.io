"""Create same-year, country-level mortality and covariate snapshots.

Run from any directory: python extend_data.py [--cache /path/to/downloads].
No third-party Python packages required. Only derived country rates are saved;
large original files remain in a temporary or explicitly supplied cache.
"""
import argparse
import csv
import hashlib
import io
import json
import tempfile
import zipfile
from collections import defaultdict
from pathlib import Path
from urllib.request import Request, urlopen

HERE = Path(__file__).resolve().parent
YEAR = "2017"
OWID = "https://ourworldindata.org/grapher/"
QUERY = "?v=1&csvType=full&useColumnShortNames=false"
WHO = ("https://cdn.who.int/media/docs/default-source/"
       "world-health-data-platform/mortality-raw-data/")
WB = "https://api.worldbank.org/v2/country/all/indicator/"
INDICATORS = {
    "NY.GDP.PCAP.PP.KD": "gdp_ppp",
    "SI.POV.GINI": "gini",
    "SP.URB.TOTL.IN.ZS": "urban_pct",
    "SP.POP.1564.TO.ZS": "working_age_pct",
    "SP.POP.TOTL": "wb_population",
}
URLS = {
    "all.csv": OWID + "homicide-rate-unodc.csv" + QUERY,
    "firearm.csv": OWID + "homicide-rates-from-firearms.csv" + QUERY,
    "mort_country_codes.zip": WHO + "mort_country_codes.zip?sfvrsn=800faac2_5&ua=1",
    "mort_pop.zip": WHO + "mort_pop.zip?sfvrsn=937039fc_26&ua=1",
    "morticd10_part5.zip": WHO + "morticd10_part5.zip?sfvrsn=ad970d0b_34&ua=1",
}
URLS.update({
    indicator + ".json": WB + indicator + "?date=2017&format=json&per_page=500"
    for indicator in INDICATORS
})

# Explicit WHO Mortality Database national-area codes mapped to ISO alpha-3
# for the matched source locations. UK national total, never its constituent
# regions. Unmapped WHO territories are not in the original paired dataset.
WHO_CODES = dict(item.split(":") for item in (
    "1125:EGY 1250:LBY 1300:MUS 1430:ZAF 1520:TUN "
    "2010:ATG 2020:ARG 2045:BLZ 2050:BMU 2070:BRA 2090:CAN "
    "2120:CHL 2130:COL 2140:CRI 2150:CUB 2160:DMA 2170:DOM "
    "2180:ECU 2190:SLV 2230:GRD 2250:GTM 2260:GUY 2290:JAM "
    "2310:MEX 2340:NIC 2350:PAN 2360:PRY 2370:PER 2380:PRI "
    "2385:KNA 2400:LCA 2420:VCT 2440:TTO 2450:USA 2455:VIR "
    "2460:URY 3030:BRN 3080:CYP 3130:IRN 3150:ISR 3160:JPN "
    "3170:JOR 3190:KWT 3236:MYS 3255:MDV 3260:MNG 3285:OMN "
    "3300:PHL 3320:QAT 3325:KOR 3350:SGP 3380:THA 3400:TUR "
    "4007:ARM 4010:AUT 4020:BEL 4025:BIH 4030:BGR 4038:HRV "
    "4045:CZE 4050:DNK 4055:EST 4070:FIN 4080:FRA 4084:GEO "
    "4085:DEU 4140:GRC 4150:HUN 4160:ISL 4170:IRL 4180:ITA "
    "4182:KAZ 4184:KGZ 4186:LVA 4188:LTU 4190:LUX 4195:MKD "
    "4200:MLT 4207:MNE 4210:NLD 4230:POL 4240:PRT 4260:MDA "
    "4270:ROU 4273:SRB 4274:SVK 4276:SVN 4280:ESP 4290:SWE "
    "4300:CHE 4301:TJK 4308:GBR 4335:UZB 5020:AUS 5150:NZL "
    "5198:SLB"
).split())


def fetch(cache, name):
    path = cache / name
    if not path.exists():
        request = Request(URLS[name], headers={
            "User-Agent": "Research data fetch/1.0"
        })
        with urlopen(request, timeout=90) as response:
            path.write_bytes(response.read())
    return path


def zipped_rows(path):
    with zipfile.ZipFile(path) as archive:
        with archive.open(archive.namelist()[0]) as stream:
            yield from csv.DictReader(io.TextIOWrapper(stream, encoding="utf-8-sig"))


def owid_rates(path, prefix, codes):
    result = {}
    with path.open(encoding="utf-8-sig") as file:
        reader = csv.DictReader(file)
        column, = [c for c in reader.fieldnames if c.startswith("Homicide rate")]
        for row in reader:
            code = row["Code"]
            if row["Year"] != YEAR or code not in codes or not row[column]:
                continue
            assert code not in result, code
            result[code] = {
                prefix: float(row[column]),
                "region": row["World region according to OWID"],
            }
    return result


def wb_values(path, codes):
    info, observations = json.loads(path.read_text())
    assert info["pages"] == 1
    result = {}
    for row in observations:
        code = row["countryiso3code"]
        if code in codes and row["date"] == YEAR and row["value"] is not None:
            assert code not in result
            result[code] = float(row["value"])
    return result


def who_rates(paths, codes, wb_population):
    # WHO file documentation: Admin1 and SubDiv blank = national reporting;
    # ICD-10 lists 103/104 = detailed 3/4-character cause codes; Deaths1/Pop1
    # contain all-age deaths/population. Do not combine nested geographic rows.
    names = {r["country"]: r["name"]
             for r in zipped_rows(paths["mort_country_codes.zip"])}
    assert set(WHO_CODES) <= set(names)
    populations = defaultdict(dict)
    for row in zipped_rows(paths["mort_pop.zip"]):
        code = WHO_CODES.get(row["Country"])
        if (code not in codes or row["Year"] != YEAR or row["Admin1"]
                or row["SubDiv"] or row["Sex"] not in ("1", "2")
                or not row["Pop1"]):
            continue
        assert row["Sex"] not in populations[code], code
        populations[code][row["Sex"]] = float(row["Pop1"])

    counts = defaultdict(lambda: defaultdict(int))
    sexes = defaultdict(set)
    lists = defaultdict(set)
    seen = set()
    for row in zipped_rows(paths["morticd10_part5.zip"]):
        code = WHO_CODES.get(row["Country"])
        if (code not in codes or row["Year"] != YEAR or row["Admin1"]
                or row["SubDiv"] or row["List"] not in ("103", "104")):
            continue
        sexes[code].add(row["Sex"])
        lists[code].add(row["List"])
        cause = row["Cause"][:3]
        outcome = None
        if "X72" <= cause <= "X74":
            outcome = "firearm_suicide"
        elif "X93" <= cause <= "X95":
            outcome = "firearm_homicide"
        elif "W32" <= cause <= "W34":
            outcome = "firearm_unintentional"
        is_assault = "X85" <= cause <= "X99" or "Y00" <= cause <= "Y09"
        if outcome or is_assault:
            key = (code, row["Sex"], row["Cause"])
            assert key not in seen, key
            seen.add(key)
            assert row["Deaths1"], key
            deaths = int(row["Deaths1"])
            if outcome:
                counts[code][outcome] += deaths
            if is_assault:
                counts[code]["all_homicide"] += deaths
    result = {}
    for code, members in sexes.items():
        if not {"1", "2"} <= members or code not in wb_population:
            continue
        assert len(lists[code]) == 1, code
        pop = wb_population[code]
        # All rates use national WDI population consistently, even where WHO
        # does not supply a 2017 reference population (e.g. USA).
        # Screen markedly mismatched registration boundaries where available.
        ref_pop = (sum(populations[code].values())
                   if set(populations[code]) == {"1", "2"} else None)
        if ref_pop is not None and not 0.8 <= ref_pop / pop <= 1.2:
            continue
        c = counts[code]
        c["firearm_deaths"] = (c["firearm_suicide"] + c["firearm_homicide"]
                               + c["firearm_unintentional"])
        c["other_homicide"] = c["all_homicide"] - c["firearm_homicide"]
        assert c["other_homicide"] >= 0, code
        result[code] = {"who_reference_population": ref_pop, **{
            "who_" + k: 100000 * v / pop for k, v in c.items()
        }}
    return result


def main(cache):
    paths = {name: fetch(cache, name) for name in URLS}
    with (HERE / "data.csv").open(encoding="utf-8") as file:
        base = {r["code"]: r for r in csv.DictReader(file)}
    codes = set(base)
    all_h = owid_rates(paths["all.csv"], "unodc_all_homicide", codes)
    gun_h = owid_rates(paths["firearm.csv"], "unodc_firearm_homicide", codes)
    wdi = {name: wb_values(paths[indicator + ".json"], codes)
           for indicator, name in INDICATORS.items()}
    who = who_rates(paths, codes, wdi["wb_population"])
    fields = [
        "code", "region", "unodc_all_homicide", "unodc_firearm_homicide",
        "who_reference_population", "who_firearm_deaths", "who_firearm_homicide",
        "who_firearm_suicide", "who_firearm_unintentional",
        "who_all_homicide", "who_other_homicide",
        *INDICATORS.values(),
    ]
    with (HERE / "expanded_data.csv").open("w", newline="", encoding="utf-8") as file:
        writer = csv.DictWriter(file, fieldnames=fields, lineterminator="\n")
        writer.writeheader()
        for code in sorted(codes):
            row = {"code": code}
            row.update(all_h.get(code, {}))
            row.update(gun_h.get(code, {}))
            row.update(who.get(code, {}))
            row.update({name: vals.get(code, "") for name, vals in wdi.items()})
            writer.writerow(row)
    provenance = {name: {
        "url": URLS[name],
        "sha256": hashlib.sha256(path.read_bytes()).hexdigest(),
    } for name, path in paths.items()}
    (HERE / "expanded_sources.json").write_text(
        json.dumps(provenance, indent=2, sort_keys=True) + "\n", encoding="utf-8"
    )
    print(f"UNODC all: {len(all_h)}; firearm: {len(gun_h)}; WHO: {len(who)}")
    assert "USA" in all_h and "USA" in gun_h and "USA" in who


if __name__ == "__main__":
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--cache", type=Path)
    args = parser.parse_args()
    if args.cache:
        args.cache.mkdir(parents=True, exist_ok=True)
        main(args.cache)
    else:
        with tempfile.TemporaryDirectory() as temp:
            main(Path(temp))
