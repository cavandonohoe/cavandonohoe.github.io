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
