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
| `15_retail_download`, `16_retail_models` | Eurostat household and industry prices (half-yearly, to 2026 H1) matched to the zone mix; shared setup for the scripts below |
| `21_change_2019`, `22_change_2019_sources`, `23_change_charts` | Did price changes since 2019 depend on the starting clean share? Cross-country regressions, by source, and charts |

## Retail prices and the 2019 starting share

Price rises from 2019 to 2025 were smaller where the clean share of generation was higher in 2019: about 5% smaller for household prices excluding tax (7% for wholesale, 6% for industry) per 10 points, and the result holds when controlling for the 2019 gas share. The change in clean share since 2019 shows no clear link to household prices. By source, the 2019 hydro and nuclear shares carry the effect; wind and solar do not. About 27 countries, so correlations rather than causal effects.

## Data sources

- [Eurostat](https://ec.europa.eu/eurostat): household and industry electricity prices (`nrg_pc_204`, `nrg_pc_205`)
- [Ember](https://ember-energy.org): wholesale electricity prices (daily, monthly) and monthly generation
- [FRED](https://fred.stlouisfed.org/series/PNGASEUUSDM) (IMF): European gas price; November 2026 from Yahoo Finance
- [Instrat](https://energy-api.instrat.pl): EU ETS carbon price
- European Central Bank: EUR/USD exchange rate
