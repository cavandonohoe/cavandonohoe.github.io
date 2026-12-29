# Gun ownership vs. firearm mortality

A fixed historical data snapshot pairing the Small Arms Survey's 2017
civilian firearms per 100 residents with GBD 2016 age-standardized firearm
deaths per 100,000 residents (homicide, suicide and unintentional injury,
excluding conflict and terrorism). The 195 rows represent countries and
territories; every GBD location is matched by code. The UK value aggregates
SAS estimates for England and Wales, Scotland, and Northern Ireland using
their reported firearms and population counts.

## Reproduce

From the repository root, with Python 3 and Poppler (pdftotext):

```sh
python analysis/firearm-ownership-mortality/prepare_data.py
```

The script extracts a small set of published numeric facts from these sources:

- [Small Arms Survey 2017 annex](https://www.smallarmssurvey.org/sites/default/files/resources/SAS-BP-Civilian-held-firearms-annexe.pdf).
- [GBD 2016 Injury Collaborators, JAMA 2018](https://doi.org/10.1001/jama.2018.10060),
  Figures 1-8. [PDF copy](https://ntc-legacy-assets.s3.amazonaws.com/document_dev/2018/09/02/jama_Naghavi_2018_oi_180081_1535921122756_13028291_ver1.0.pdf).
- [OECD membership accession dates](https://www.oecd.org/en/about/legal.html);
  membership at the end of 2017 (35 members).

The source data snapshot is checked in to make rendering repeatable and avoid
network access during site builds. Gun holdings are not an ownership prevalence
percentage. The death rate is age-standardized, unlike the ownership measure.
The sources are separated by one year. OECD is a comparison group, not all
high-income economies. Statistics are unweighted by population and do not
adjust for confounding.

Render the R Markdown page using the repository's R environment:

```r
rmarkdown::render("firearm_ownership_mortality.Rmd")
```

## Same-year expansion (2017)

`extend_data.py` joins the original ownership estimates by country code to
WHO Mortality Database registered deaths and UNODC homicide statistics from
2017, plus World Bank WDI covariates. It uses only Python's standard library:

```sh
python analysis/firearm-ownership-mortality/extend_data.py
# Optionally reuse/cache source downloads for reproducibility:
python analysis/firearm-ownership-mortality/extend_data.py --cache /tmp/firearm-sources
```

The derived `expanded_data.csv` and a manifest of source URLs and SHA-256
checksums (`expanded_sources.json`) are checked in. This snapshot was
collected December 28, 2026; upstream revisions may change it. The WHO files
are not redistributed. Blank fields are missing values, not zeroes.

Sources:
- [WHO Mortality Database](https://www.who.int/data/data-collection-tools/who-mortality-database):
  detailed ICD-10 2017-2020 files, national reports, both sexes, all ages.
  For 2017 use W32-W34 (unintentional firearms), X72-X74 (firearm suicide),
  X93-X95 (firearm homicide), X85-Y09 (all homicide); total firearm deaths
  sum the first three groups, omitting undetermined intent, legal
  intervention and war. Other/unknown-method homicide is the remainder.
  A cause absent from a detailed report counts as zero reported deaths.
  Use World Bank population for all rates; exclude national reports with
  a WHO reference population outside 80–120% of the WDI population when
  available. National reports may still have incomplete registration.
- UNODC via Our World in Data: [all homicide](https://ourworldindata.org/grapher/homicide-rate-unodc)
  and [firearm homicide](https://ourworldindata.org/grapher/homicide-rates-from-firearms).
  Source reporting and definitions can differ from WHO.
- [World Development Indicators](https://data.worldbank.org/):
  2017 population, GDP per capita PPP (constant international dollars),
  urban population share, share aged 15-64, Gini index.

The page compares Pearson and Spearman correlations by outcome and sample,
including the OECD and excluding the USA. It also compares WHO/UNODC
homicide outcomes in a common reporting sample, and fits complete-case
OLS models with HC3 confidence intervals (log GDP per capita, urban share,
working-age share; Gini as sensitivity). The new mortality rates are crude
rather than age-standardized. The analysis remains ecological and
cross-sectional; the estimates are not causal effects.

## US annual estimated firearm sales and mortality (1999-2025)

`prepare_us_annual.py` produces `us_annual.csv` and
`us_annual_sources.json` (input URLs and SHA-256 checksums). Run:

```sh
python analysis/firearm-ownership-mortality/prepare_us_annual.py
# Or reuse a directory containing the source downloads:
python analysis/firearm-ownership-mortality/prepare_us_annual.py --cache /tmp/us-firearm-sources
```

Requires Python 3 and Poppler's pdftotext. Inputs:

- FBI NICS state/month/type counts via the
  [Data Liberation Project](https://github.com/data-liberation-project/nics-firearm-background-checks).
  The 50 states and DC must have all 12 months for each year. The historical
  Brauer/NYT formula documented in that repository approximates sales as
  1.1 times handgun and long-gun checks plus 2 times multiple-gun checks
  (excluding California multiple checks due to inconsistent reporting).
  Exclude other categories, territories, and separate private-sale checks;
  these are estimated transactions, not a census of firearm sales or holdings.
- [CDC/NCHS NVSR 70(8), Table I-26](https://www.cdc.gov/nchs/data/nvsr/nvsr70/nvsr70-08-tables-508.pdf)
  PDF page 88, total both-sexes firearm injury deaths (1999-2018).
- [CDC national injury dashboard](https://data.cdc.gov/Injury-Violence/Mapping-Injury-Overdose-and-Violence-National/t6u2-f84c),
  API annual FA_Deaths counts (2019-2025). Validate the common 2019 count
  against Table I-26. The dashboard may be revised; the manifest and annual
  data-as-of field document the source snapshot.
- [World Bank US total population](https://data.worldbank.org/indicator/SP.POP.TOTL?locations=US)
  provides a consistent denominator for both crude rates.

Both the count overlay and the 1999-indexed per-capita plot use complete
years only. Correlations compare counts, rates, and rate first differences;
none establish causality. 2026 is excluded because it is incomplete.

## US firearm deaths by intent and state method check

`prepare_intent_states.py` produces `us_firearm_intent.csv`,
`state_suicide_homicide.csv` and `intent_states_sources.json` (input URLs
and SHA-256 checksums). Run:

```sh
python analysis/firearm-ownership-mortality/prepare_intent_states.py
# Or reuse a directory containing the source downloads:
python analysis/firearm-ownership-mortality/prepare_intent_states.py --cache /tmp/intent-sources
```

Requires Python 3 and Poppler's pdftotext. Inputs:

- [NCHS Injury Mortality: United States](https://data.cdc.gov/NCHS/NCHS-Injury-Mortality-United-States/nt65-c7a7),
  firearm deaths by intent for 1999-2016 (both sexes, all ages, all races).
  Intents must sum to the all-intent total.
- CDC/NCHS final death data, injury deaths by mechanism and intent, for
  2017 ([NVSR 68(9)](https://www.cdc.gov/nchs/data/nvsr/nvsr68/nvsr68_09-508.pdf),
  Table 11, PDF page 51), 2018 ([NVSR 69(13)](https://www.cdc.gov/nchs/data/nvsr/nvsr69/nvsr69-13-508.pdf),
  Table 11, PDF page 57) and 2019 ([NVSR 70(8) tables](https://www.cdc.gov/nchs/data/nvsr/nvsr70/nvsr70-08-tables-508.pdf),
  Table I-14, PDF page 54).
- [CDC national injury dashboard](https://data.cdc.gov/Injury-Violence/Mapping-Injury-Overdose-and-Violence-National/t6u2-f84c)
  for 2020-2025 firearm total, suicide and homicide. Its 2019 counts must
  match Table I-14. The other intents are not split out, so `other` is the
  total minus suicide and homicide; the detail columns are blank after 2019.
  Every annual total matches `us_annual.csv`.
- [CDC state injury dashboard](https://data.cdc.gov/Injury-Violence/Mapping-Injury-Overdose-and-Violence-State/fpsi-y8tj),
  2022-2024 All_Suicide, FA_Suicide, All_Homicide and FA_Homicide counts by
  state of residence (50 states and DC). No cell may be suppressed. Other
  methods are all-method minus firearm.
- [Census Vintage 2024 state population estimates](https://www2.census.gov/programs-surveys/popest/datasets/2020-2024/state/totals/NST-EST2024-ALLDATA.csv),
  summed over 2022-2024 as the denominator for pooled crude rates. The
  script checks these reproduce CDC's published annual rates within 5%
  (CDC uses an earlier population vintage).

RAND's state household firearm ownership estimates would be the natural
exposure for the state comparison, but rand.org returned HTTP 403 to
automated requests when this was built, so the state section uses no
ownership measure. All results are descriptive and ecological.

