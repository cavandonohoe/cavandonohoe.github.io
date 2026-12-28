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
