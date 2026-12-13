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
| `27_end_share_charts` | Price changes 2019 to 2025 against the clean share in 2025, controlling for the starting price; scatter and group price-path charts |
| `29_tariff_download` | Eurostat price components and solar capacity by plant size; Ember annual generation |
| `32_component_data`, `33_component_regressions_sources`, `37_solar_by_size` | Household and industry price components against the source of power, with solar also split by plant size |

## Retail prices and the clean share in 2025

Countries with more clean power in 2025 saw smaller electricity price rises from 2019 to 2025, after controlling for the starting price and the change in demand: per 10 points of clean share, wholesale prices rose about 9% less, household prices excluding tax about 6% less and industry prices about 6% less (about 27 countries; all significant at the 5% level). Correlations rather than causal effects. A test with 2015 as the start year gave weaker and less consistent results, so it is not included. Splitting the effect on total prices by technology was mostly not significant; the split by price component is below.

## Price components and the source of power

The change in each component of household and industry electricity prices from 2019 to 2025 is regressed on the 2025 share of each source in the country's price zone, the starting total price and the change in demand (27 countries). Only results with p<0.1 are shown, not adjusted for the number of tests. Correlations rather than causal effects.

![Price components and the source of power](output/component_regressions_sources.png)

The second version splits solar into plants under 1 MW and of 1 MW and over, using 2024 capacity shares; Romania's size data look wrong and are replaced by the average of the other countries. The solar estimates are unstable and depend on a few countries.

![Price components with solar split by plant size](output/solarsize_change.png)

## Data sources

- [Eurostat](https://ec.europa.eu/eurostat): household and industry electricity prices (`nrg_pc_204`, `nrg_pc_205`), price components (`nrg_pc_204_c`, `nrg_pc_205_c`) and solar capacity by plant size (`nrg_inf_epcrw`)
- [Ember](https://ember-energy.org): wholesale electricity prices (daily, monthly), monthly and annual generation
- [FRED](https://fred.stlouisfed.org/series/PNGASEUUSDM) (IMF): European gas price; November 2026 from Yahoo Finance
- [Instrat](https://energy-api.instrat.pl): EU ETS carbon price
- European Central Bank: EUR/USD exchange rate
