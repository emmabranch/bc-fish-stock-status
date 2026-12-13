# BC fish stock status: an exploratory rapid assessment toolkit

[![Monthly build check](https://github.com/emmabranch/bc-fish-stock-status/actions/workflows/monthly-check.yml/badge.svg)](https://github.com/emmabranch/bc-fish-stock-status/actions/workflows/monthly-check.yml)

An exploratory, open-data project that compiles the status of ten British Columbia fish and shellfish stocks into a documented database, and produces standardised figures, a parameterised 2-page report for each stock, and a website.

**Live site:** https://emmabranch.github.io/bc-fish-stock-status/ · **More projects:** [github.com/emmabranch](https://github.com/emmabranch)

![Screenshot of the BC fish stock status website](images/screenshot.png)

> **Disclaimer.** This is a personal learning project. It is not an official stock assessment, it does not reproduce the methodology of any seafood recommendation program, and it makes no recommendations about what to buy or eat. Assessment time series end between 2018 and 2021 and may lag DFO's latest advice.

## What it does

- **A small relational database** (`data/processed/`): one row per stock (`stocks.csv`), long-format time series (`timeseries.csv`), BC landings by species group (`landings.csv`), and a data dictionary covering every field (`data_dictionary.csv`).
- **A common indicator**: biomass divided by each stock's limit reference point (LRP), so stocks with different reference points can be compared. Values below 1 are below the limit.
- **Rule-based data gaps**: each stock is assigned a data tier (A to D) and a list of caveats generated from simple written rules (for example, "time series ends in 2018; the DFO zone is from 2024").
- **Cross-checks**: herring limits derived from RAM Legacy are compared with the values reported in DFO's 2024 survey (differences of 0.2% to 11.8%), and each stock's latest indicator is compared with its DFO 2024 status zone (7 of 7 consistent).
- **Figures**: biomass "stripes", Kobe plots (static and animated), and trend panels.
- **Reports**: a parameterised Quarto template (`reports/rapid_assessment.qmd`) that renders a 2-page PDF for any stock.
- **Website**: an interactive map with stock cards, an Explore page, an Analysis page (episodes below the limit with a Kaplan-Meier estimate of time to recovery, a sensitivity analysis of the limit reference points, and recent trends with 95% confidence intervals), a scrolling story, and a Methods and data page.

## Stocks and data tiers

| Tier | Meaning | Stocks |
|:--|:--|:--|
| A | Biomass and fishing pressure relative to MSY | Sablefish; Pacific halibut |
| B | Biomass relative to MSY only | Pacific cod (5ABCD) |
| C | Biomass and catch trends, no MSY ratios | Pacific herring: Strait of Georgia, West Coast of Vancouver Island, Central Coast, Prince Rupert District, Haida Gwaii |
| D | DFO status zone only, no time series compiled | Spot prawn; Dungeness crab |

## Data and licences

| Source | Used for | Version | Licence |
|:--|:--|:--|:--|
| DFO Sustainability Survey for Fisheries | Status zones, reference point descriptions, management plans | 2024 results | Open Government Licence, Canada |
| RAM Legacy Stock Assessment Database | Assessment time series and reference points | v4.66, assessment-only | CC BY 4.0 |
| DFO Commercial Seafisheries Landings | Landings by species group (background only) | 1990 to 2024 | Open Government Licence, Canada |

Raw files are not committed. `R/01_download.R` downloads them into `data/raw/`.

Code: MIT licence (see [`LICENSE`](LICENSE)). Data keep their original licences, listed above.

### Citation for data

- Fisheries and Oceans Canada. Sustainability Survey for Fisheries, 2024 results. Open Government Portal.
- RAM Legacy Stock Assessment Database (2024). Version 4.66. Zenodo.
- Ricard, D., Minto, C., Jensen, O.P. and Baum, J.K. (2012). Evaluating the knowledge base and status of commercially exploited marine species with the RAM Legacy Stock Assessment Database. *Fish and Fisheries* 13(4): 380 to 398.

## Repository structure

```
R/                 analysis scripts and shared functions
data/processed/    tidy tables and data dictionary (committed)
data/raw/          downloaded source files (not committed)
figures/           saved figures
images/            README screenshot
reports/           parameterised report template and PDF outputs
stocks/            one website page per stock (generated)
docs/              rendered website (served by GitHub Pages)
```

## How to reproduce

Requires R (4.3 or later), Quarto (1.4 or later), and the packages installed by `R/00_setup.R`. From the project root, run the scripts in order:

1. `R/00_setup.R`: folders and packages
2. `R/01_download.R`: download raw data
3. `R/04_build_database.R`: build the tidy tables and data dictionary
4. `R/05_herring_stripes.R`: herring biomass stripes for the Explore page (static and interactive)
5. `R/06_harmonise_lrp.R`: add the biomass-to-limit indicator and cross-checks
6. `R/07_make_figures.R`: figures
7. `R/08_map_cards.R`: standalone map and card preview
8. `R/09_render_reports.R`: one PDF per stock in `reports/output/`
9. `R/10_make_site_files.R`: stock pages and card styles
10. `R/11_make_banner.R`: the stripe banner on the home page
11. `R/12_analysis.R`: data for the Analysis page (episodes, sensitivity analysis, trends)
12. `quarto render`: builds the website into `docs/`

Scripts `02_inspect.R` and `03_explore_stocks.R` are exploratory checks and are not needed to rebuild the outputs.

## Limitations

- RAM Legacy copies published assessments, so time series end between 2018 and 2021.
- Limit reference points used for the common indicator are approximate; some are derived rather than official.
- Point estimates only; assessment uncertainty is not shown.
- Map pins mark general areas, not stock boundaries.
- National landings data group several BC species together and are not used for stock-level conclusions.

## About me

I'm new to fisheries science, and built this as a way to learn the field's core concepts through its public data. Corrections are welcome through GitHub issues.

I'm Emma Branch, an epidemiologist and data analyst in British Columbia, and a PhD candidate in Population and Public Health at the University of British Columbia. I've spent about 10 years working with health research data, including registry analytics, REDCap database design, data governance, and performance measurement. I mostly work in R, SAS, and SQL, and build reports and tools with Quarto, Shiny, leaflet, and Power BI. Lately I've been applying the same habits to environmental and ocean data, mostly because I like maps and fish.

[More projects](https://github.com/emmabranch) · [LinkedIn](https://www.linkedin.com/in/embranch/) · emma.branch@gmail.com
