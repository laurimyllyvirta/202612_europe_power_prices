# Power generation mix and wholesale electricity prices in Europe

Monthly regressions of wholesale power prices on the generation mix, fuel and carbon prices, for European countries from 2015 to November 2026. Results are correlations; they do not establish causality.

![Price against the generation mix](output/price_vs_mix.png)

## Findings

- Countries with tightly linked prices are merged into price zones (every pair has at least a 0.90 correlation in day-to-day price changes since 2023), giving 22 zones from 33 countries.
- At 2026 gas and carbon prices, 10 percentage points more clean power goes with prices about 11 EUR/MWh lower, or 9% of the 2026 average price (12% in a log-price version of the model).
- Wind and the total clean share are significant with either fuel prices or month effects as controls (clean only borderline with month effects at zone level). Solar and hydro are significant only in the model with fuel price interactions.
- A higher clean share goes with much lower pass-through of carbon prices into power prices, but no clear difference for gas prices.
- Country (zone) dummies are needed.

![Linked markets](output/price_linkage.png)

## Run

```bash
Rscript run_all.R
```

Needs R with `tidyverse`, `jsonlite`, `sysfonts` and CREA's `rcrea` plotting package. Input data are downloaded into `data/`; newer data releases will change the numbers.

| Script | Content |
|---|---|
| `01_load`, `02_model`, `03_chart` | Baseline model: mix and country, with and without month effects |
| `04_clean`, `05_demand` | Total clean share; demand in place of month effects |
| `06_prices`, `07_interactions`, `08_chart_passthrough` | Gas and carbon prices and their interactions with the mix |
| `09_linkage`, `10_zones`, `11_chart_linkage` | Price linkage between countries and the zone models |
| `12_chart_relationships`, `13_dummy_test` | Price against the mix; test of the zone dummies |

## Data sources

- [Ember](https://ember-energy.org): wholesale electricity prices (daily, monthly) and monthly generation
- [FRED](https://fred.stlouisfed.org/series/PNGASEUUSDM) (IMF): European gas price; November 2026 from Yahoo Finance
- [Instrat](https://energy-api.instrat.pl): EU ETS carbon price
- European Central Bank: EUR/USD exchange rate
