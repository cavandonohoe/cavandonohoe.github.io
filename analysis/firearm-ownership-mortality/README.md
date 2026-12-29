# Gun ownership vs. firearm mortality

Data for [`firearm_ownership_mortality.Rmd`](../../firearm_ownership_mortality.Rmd).
There is no separate build step: the R code in the page fetches every input
from its source URL, parses it, and writes the tidy CSVs in this folder.
Click **Code** on the rendered page to see each step next to the chart it
feeds.

## How a build gets its data

Each input goes through `from_source()` (the first code chunk on the page):

1. Download the file from its source URL with httr2.
2. Parse it (pdftools for PDFs, jsonlite for APIs, base R or readr for CSV
   and zip files).
3. If the download or the parse fails, use the copy of the same raw file in
   `raw/` instead.

The **Source log** at the bottom of the page lists every input, whether the
build used the live source or the committed copy, and its SHA-256.
`raw/manifest.csv` has the full checksum, URL and retrieval date of each
committed copy.

```sh
# Normal build (live sources, falls back to raw/):
Rscript -e 'rmarkdown::render("firearm_ownership_mortality.Rmd")'
# Use only the committed copies (no network):
FIREARM_OFFLINE=1 Rscript -e 'rmarkdown::render("firearm_ownership_mortality.Rmd")'
# Replace raw/ with fresh downloads and rewrite raw/manifest.csv:
FIREARM_REFRESH_RAW=1 Rscript -e 'rmarkdown::render("firearm_ownership_mortality.Rmd")'
```

Live sources can be revised (the CDC dashboards update monthly, NICS adds a
month at a time), so a live build can differ slightly from the committed
copies. The source log flags that as "changed since committed copy".

## Generated outputs (written by the page, not inputs)

| File | What it is |
|---|---|
| `data.csv` | Small Arms Survey 2017 guns per 100 paired with GBD 2016 firearm death rates (195 locations) |
| `expanded_data.csv` | 2017 WHO registered deaths, UNODC homicide (via OWID) and World Bank covariates by country |
| `us_annual.csv` | US NICS-based estimated sales and CDC firearm deaths, 1999-2025 |
| `us_firearm_intent.csv` | US firearm deaths by intent, 1999-2025 |
| `state_suicide_homicide.csv` | Firearm and other-method suicide and homicide by state, 2022-2024 pooled |

Blank fields are missing values, not zeroes.

## Sources (`raw/`)

Cross-country:

- [Small Arms Survey 2017 annex](https://www.smallarmssurvey.org/sites/default/files/resources/SAS-BP-Civilian-held-firearms-annexe.pdf)
  (civilian firearms per 100 residents). The UK value aggregates England and
  Wales, Scotland and Northern Ireland using their reported firearms and
  population counts.
- [GBD 2016 Injury Collaborators, JAMA 2018](https://doi.org/10.1001/jama.2018.10060),
  Figures 1-8, 2016 age-standardized firearm deaths per 100,000.
  [PDF copy](https://ntc-legacy-assets.s3.amazonaws.com/document_dev/2018/09/02/jama_Naghavi_2018_oi_180081_1535921122756_13028291_ver1.0.pdf).
- [OECD membership accession dates](https://www.oecd.org/en/about/legal.html):
  the 35 members at the end of 2017 are listed in the code.
- [WHO Mortality Database](https://www.who.int/data/data-collection-tools/who-mortality-database):
  ICD-10 detailed file part 5 (2017-2020), population and country code files.
  National reports, lists 103/104, all ages, both sexes. W32-W34 unintentional,
  X72-X74 suicide and X93-X95 homicide by firearm; X85-Y09 all homicide.
  Rates use World Bank population; national reports whose WHO reference
  population is outside 80-120% of it are dropped. A cause absent from a
  detailed report counts as zero reported deaths.
- UNODC via Our World in Data: [all homicide](https://ourworldindata.org/grapher/homicide-rate-unodc)
  and [firearm homicide](https://ourworldindata.org/grapher/homicide-rates-from-firearms).
- [World Development Indicators](https://data.worldbank.org/) 2017: population,
  GDP per capita PPP, urban share, share aged 15-64, Gini.

US annual:

- FBI NICS checks via the
  [Data Liberation Project](https://github.com/data-liberation-project/nics-firearm-background-checks).
  Sales estimate is 1.1 x (handgun + long gun) + 2 x multiple (no California
  multiple checks), 50 states and DC, every month present.
- [NVSR 70(8) tables](https://www.cdc.gov/nchs/data/nvsr/nvsr70/nvsr70-08-tables-508.pdf):
  Table I-26 (PDF page 88) for 1999-2019 firearm deaths, and Table I-14
  (PDF page 54) for 2019 firearm deaths by intent.
- [CDC Mapping Injury, Overdose, and Violence, national](https://data.cdc.gov/Injury-Violence/Mapping-Injury-Overdose-and-Violence-National/t6u2-f84c):
  2019-2025 firearm total, suicide and homicide. The 2019 counts must match
  NVSR.
- [World Bank US population](https://data.worldbank.org/indicator/SP.POP.TOTL?locations=US).

US by intent and by state:

- [NCHS Injury Mortality: United States](https://data.cdc.gov/NCHS/NCHS-Injury-Mortality-United-States/nt65-c7a7),
  firearm deaths by intent, 1999-2016.
- [NVSR 68(9)](https://www.cdc.gov/nchs/data/nvsr/nvsr68/nvsr68_09-508.pdf)
  Table 11 (PDF page 51, 2017) and
  [NVSR 69(13)](https://www.cdc.gov/nchs/data/nvsr/nvsr69/nvsr69-13-508.pdf)
  Table 11 (PDF page 57, 2018).
- [CDC Mapping Injury, Overdose, and Violence, state](https://data.cdc.gov/Injury-Violence/Mapping-Injury-Overdose-and-Violence-State/fpsi-y8tj):
  2022-2024 suicide and homicide counts, all methods and firearm, by state of
  residence. No cell may be suppressed.
- [Census Vintage 2024 state population estimates](https://www2.census.gov/programs-surveys/popest/datasets/2020-2024/state/totals/NST-EST2024-ALLDATA.csv).

RAND's state household firearm ownership estimates would be the natural
exposure for the state comparison, but rand.org returned HTTP 403 to
automated requests when this was built, so the state section uses no
ownership measure.

## Caveats

Gun holdings are not an ownership prevalence. GBD rates are age-standardized;
the WHO, UNODC, CDC and state rates are crude. Each country or state counts
once regardless of size. Everything here is ecological and descriptive; none
of the correlations or models are causal estimates.
