# How healthy diet affordability followed Myanmar's conflict economy

Replication package for the paper by Hein Thu, Soye Shin, Yoshida Aussiana Samosir, Yeji Baek, Yuxuan Gu and Shahmir H. Ali.

The paper costs the Healthy Diet Basket in Myanmar from 2020 to 2026 with three humanitarian price sources: WFP market prices, the food-vendor prices collected by the Myanmar Household Welfare Survey (MHWS, an IFPRI phone panel) and the prices of the Joint Market Monitoring Initiative (JMMI). It then sets the cost of the diet against MHWS household incomes and remittances, daily wages, the official and parallel exchange rates and ACLED records of political violence, in order to ask whether a healthy diet stayed out of reach during the war, whether its cost followed the currency, how earnings moved against it, and whether diet prices followed local violence or the cutting of trade routes. This repository holds all the code, the exchange-rate series compiled by the research team and the derived estimates behind every figure and table. The underlying survey, price and conflict data belong to third parties and are read by the code in their published form.

## Repository layout

```
.
├── README.md                    this file
├── LICENSE                      MIT licence for the code; CC BY 4.0 note for data and outputs
├── code/
│   ├── paths.R                  every file location, relative to the repository root
│   ├── 01_harmonise_prices.R    step 1: harmonises WFP, JMMI and MHWS prices, wages, household incomes and the MEB files
│   ├── 02_harmonise_conflict_economy.R   step 2: prepares the inputs of the analysis (no estimates)
│   ├── 03_conflict_economy_analysis.R    step 3: every estimate, table and figure, and the sensitivity analyses
│   └── run_all.R                runs steps 1 to 3 in order
├── data/
│   ├── raw/README.md            where to obtain each third-party input and where to put it (the files are not included)
│   ├── exchange_rate/           parallel-market exchange rate compiled by the research team, and files derived from it
│   └── lookup/                  methods comparison table (text of Supplementary Material 1)
└── outputs/
    ├── numbers.csv              every number quoted in the paper
    ├── tables/                  Tables 1 and 2, Supplementary Materials 1 to 7c, robustness models, table titles and notes
    ├── figures/                 Figures 1 to 6 (PNG, 300 dpi)
    ├── sensitivity/             sensitivity analyses R1 to R7
    └── run_log.txt              settings, seeds, reproduction checks and session information of the run
```

The pipeline also writes `data/derived/` (intermediate files, some at household or vendor level), which is excluded from version control.

## Data

### Data created by the authors (included)

- `data/exchange_rate/Exchange Rate (Market Data).xlsx`: monthly parallel-market buying and selling rates of the kyat against the US dollar, February 2021 to September 2026, curated by the research team from secondary market sources for the early period and from rates published by Spring Development Bank thereafter.
- `data/exchange_rate/parallel_rate_monthly_compiled.csv`: the same series with the mid rate (`month`, `rate_mmk_per_usd`, `buy`, `sell`, `source`).
- `data/exchange_rate/parallel_rate_monthly.csv`: the monthly series used by the analysis, January 2021 to December 2026, with months outside the compiled range carried from the nearest observed month (written by step 1).
- `data/exchange_rate/mhws_round_fx.csv`: the MHWS fielding window of each round (from the published fielding dates) and the mean parallel rate over that window (written by step 1).
- `data/lookup/methods_pivot_table_final.csv`: the authors' comparison of the 2019 study design with the design of this study (text of Supplementary Material 1).

Step 1 rewrites the two files it derives (`parallel_rate_monthly.csv` and `mhws_round_fx.csv`); the rewritten files are identical to the distributed ones. The food-item composition table (food groups and energy per kilogram) is written by step 1 from values set in the code.

### Third-party data (not included)

The analysis reads WFP food prices from the Humanitarian Data Exchange, the JMMI datasets from the Myanmar Information Management Unit, MHWS microdata from the Harvard Dataverse (rounds 1 to 9), ACLED event data for Myanmar (January 2021 to September 2026), MIMU township boundaries and P-codes, FAOSTAT consumer price indices, the World Bank real-time currency prices and the poverty lines of the 2017 Myanmar Living Conditions Survey. None of these files, and nothing derived from them at household, vendor or event level, is included. **`data/raw/README.md` lists, for each source, the exact file names and folders the code expects, the URL or DOI, the version used where it is recorded, a checksum of the authors' copy and the terms of use.**

## Software

The analyses were run with R 4.6.0 (2026-04-24) on macOS (Apple silicon), with the following packages:

| Package | Version | Used in |
|---|---|---|
| dplyr | 1.2.1 | all steps |
| tidyr | 1.3.2 | all steps |
| purrr | 1.2.2 | all steps |
| readr | 2.2.0 | all steps |
| stringr | 1.6.0 | steps 1 and 3 |
| tibble | 3.3.1 | steps 2 and 3 |
| lubridate | 1.9.5 | steps 2 and 3 |
| data.table | 1.18.4 | steps 2 and 3 |
| readxl | 1.5.0 | steps 1 and 3 |
| haven | 2.5.5 | steps 1 and 2 |
| sf | 1.1-1 | step 2 |
| fixest | 0.14.1 | step 3 |
| sandwich | 3.1-1 | step 3 |
| ggplot2 | 4.0.3 | step 3 |
| patchwork | 1.3.2 | step 3 |
| scales | 1.4.0 | step 3 |
| quadprog | 1.5-8 | step 3 |
| ragg | 1.5.2 | step 3 (PNG device used by `ggsave()` when installed) |

The full session information of the published run is at the end of `outputs/run_log.txt`. The scripts were run with the C locale for collation (environment variable `LANG` unset); step 3 sets only the character type to UTF-8 so that table text keeps its en dashes and minus signs. Running under another collation locale may change the order of some rows.

## How to run

1. Obtain the third-party data and place them as described in `data/raw/README.md`.
2. Install R and the packages above.
3. From the repository root, run the three steps in order, either one by one:

   ```
   Rscript code/01_harmonise_prices.R
   Rscript code/02_harmonise_conflict_economy.R
   Rscript code/03_conflict_economy_analysis.R
   ```

   or all at once with `Rscript code/run_all.R`. Every script stops with a message if it is not started from the repository root.

Runtime on an Apple-silicon Mac: about 10 seconds each for steps 1 and 2 and 2.5 to 3 minutes for step 3 (about 3 minutes in all), most of it in the bootstraps of step 3. Seeds are fixed, so repeated runs give identical results. For a quick test, the environment variable `CE_N_BOOT` lowers the number of bootstrap replicates of step 3 (for example `CE_N_BOOT=20`); the published values need the default of 500.

Each script checks its own work and stops if a check fails (the checks are listed in the script headers and their results are written to the logs). Some checks compare the diet-costing functions with the outputs of a companion national costing pipeline that is not part of this repository; they run only if those reference files are placed in `data/reference_checks/` and are otherwise skipped without changing any estimate (see the end of `data/raw/README.md`).

## What each script writes

| Script | Reads | Writes |
|---|---|---|
| `01_harmonise_prices.R` | `data/raw/` (JMMI, WFP, MHWS, MIMU P-codes); `data/exchange_rate/parallel_rate_monthly_compiled.csv` | `data/derived/core/`: `price_long.csv` (one row per price quote), `wages_long.csv`, `mhws_household_income.csv`, `meb_food_basket.csv`, `meb_published_costs.csv`, `food_item_info.csv`, `build_log.txt`; `data/exchange_rate/parallel_rate_monthly.csv` and `mhws_round_fx.csv` |
| `02_harmonise_conflict_economy.R` | `data/derived/core/`; `data/raw/` (WFP, ACLED, MHWS, MIMU boundaries, FAOSTAT, World Bank, MLCS 2017); `data/exchange_rate/` | `data/derived/conflict_economy/`: WFP quotes from July 2020 and for all years, ACLED political violence by township-month and state-month, township neighbours and distance rings around WFP markets, the WFP market-to-township key, state populations, monthly exchange rates, MHWS household needs, the non-food line by round, income by source, seven-day food spending (each as `.rds` and `.csv`), `build_log.txt` |
| `03_conflict_economy_analysis.R` | `data/derived/`; `data/exchange_rate/`; `data/lookup/`; `data/raw/` (FAOSTAT, World Bank, WFP market list) | `outputs/`: `numbers.csv`, `tables/`, `figures/`, `run_log.txt`, `sensitivity/` |

## Outputs and the manuscript

| Manuscript item | File in `outputs/` | Section of `03_conflict_economy_analysis.R` |
|---|---|---|
| Figure 1. Study framework (a diagram, no data) | `figures/Figure1.png` | 12 |
| Figure 2. Share unable to afford the diet by round and season (a); median income relative to the household diet cost (b) | `figures/Figure2.png` | 2, 12 |
| Figure 3. Official and parallel exchange rates (a, b); the diet's cost in kyat and dollars, WFP (c) and MHWS (d) | `figures/Figure3.png` | 1, 3, 12 |
| Figure 4. Wage purchasing power by sex and sector (a); income by source by round (b) | `figures/Figure4.png` | 4, 12 |
| Figure 5. Conflict gradient (a); Rakhine event study (b); Rakhine prices by food (c) | `figures/Figure5.png` | 5, 6, 12 |
| Figure 6. Comparison with the 2015 zones: staple multiple (a), relative cost (b), share unable to afford by rule (c) | `figures/Figure6.png` | 7, 12 |
| Table 1. Data sources | `tables/Table1.csv` | 11 |
| Table 2. Headline estimates | `tables/Table2.csv` | 11 |
| Supplementary Material 1. Methods of the 2019 study against this study | `tables/SM1.csv` | 10 |
| Supplementary Material 2a. Share unable to afford, by survey round | `tables/SM2a.csv` | 2 |
| Supplementary Material 2b. Like-season changes and the season-adjusted trend | `tables/SM2b.csv` | 2 |
| Supplementary Material 3. Exchange-rate pass-through by food and horizon | `tables/SM3.csv` | 3 |
| Supplementary Material 4. Wages in person-days of the diet | `tables/SM4.csv` | 4 |
| Supplementary Material 5a. Remittances and affordability | `tables/SM5a.csv` | 4 |
| Supplementary Material 5b. Income by source in person-days of the diet | `tables/SM5b.csv` | 4 |
| Supplementary Material 6. Diet cost and local political violence, every specification | `tables/SM6.csv` | 5 |
| Supplementary Material 7a. Rakhine diet cost by quarter | `tables/SM7a.csv` | 6 |
| Supplementary Material 7b. Rakhine food prices by food | `tables/SM7b.csv` | 6 |
| Supplementary Material 7c. Robustness of the Rakhine estimates | `tables/SM7c.csv` | 6 |
| Spatial-exposure robustness models (neighbouring townships and distance rings) | `tables/spatial_exposure_models.csv` | 5.1 |
| Titles and notes of all tables | `tables/table_titles_and_notes.csv` | 1 to 11 |
| Every number quoted in the abstract, text, table notes and figure notes (key, value at full precision, unit, n, definition, location in the paper) | `numbers.csv` | all |
| Sensitivity analyses: affordability under other income, line and cost assumptions (R1); affordability definitions (R2); exchange-rate coverage (R3); minimum detectable differences (R4); inference behind Table 2 (R5); WFP market counts (R6); outlier screen and quote minimum (R7) | `sensitivity/` | 14 |

Tables are written in their published layout (UTF-8, with en dashes and minus signs). The values plotted in each figure are not written to separate files; the numbers each figure shows are in `numbers.csv` and the tables above. `sensitivity/R7_method_scenarios_from_frozen_pipeline.csv` holds scenario rows from the companion costing pipeline and is regenerated only when the optional reference files are present.

## Licence

- Code (`code/`): MIT licence (see `LICENSE`).
- Data created by the authors (`data/exchange_rate/`, `data/lookup/`) and the derived estimates in `outputs/`: Creative Commons Attribution 4.0 International (CC BY 4.0), https://creativecommons.org/licenses/by/4.0/
- Third-party data are not included and remain under their owners' terms (`data/raw/README.md`). Users of the outputs should also acknowledge the underlying sources: WFP, JMMI (CMWG and REACH, via MIMU), IFPRI's MHWS, ACLED, MIMU, FAOSTAT and the World Bank.

## Citation

If you use this code or these data, please cite the paper:

> Hein Thu, Soye Shin, Yoshida Aussiana Samosir, Yeji Baek, Yuxuan Gu and Shahmir H. Ali (2026). How healthy diet affordability followed Myanmar's conflict economy. Working paper. Full citation details will be added on publication.

and the replication package: https://github.com/heinthuhu1/myanmar-conflict-economy-cohd
