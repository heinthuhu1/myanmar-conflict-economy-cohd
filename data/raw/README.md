# Third-party input data

The analysis reads nine third-party datasets. They are owned by their publishers and are not redistributed in this repository. Download each one from its source, under the source's own terms, and place it in this folder exactly as shown below. All paths are set in `code/paths.R`; if you keep the files elsewhere, change that file only.

```
data/raw/
├── WFP/
│   ├── wfp_food_prices_mmr.csv
│   └── wfp_markets_mmr.csv                      (optional; one count in outputs/sensitivity/R6)
├── JMMI/
│   └── MMR_JMMI_Dataset_Round_*.xlsx            (16 files, rounds 1 to 16)
├── MHWS/
│   └── mhws_rd1.dta ... mhws_rd9.dta
├── ACLED/
│   └── one ACLED event export for Myanmar (.csv)
├── MIMU_boundaries/
│   └── mmr_adm3_mimu_v94/
│       └── mmr_polbnda_adm3_250k_mimu_1.shp, .shx, .dbf, .prj (and .cst)
├── MIMU_PCodes/
│   └── Myanmar_PCodes_Release_9.7_Jan2026_StRgn_Dist_Tsp_Town_Ward_VT.xlsm
├── FAOSTAT/
│   └── mmr_faostat_consumer_price_indices.csv
├── World_Bank/
│   └── real-time-currency-prices-for-myanmar.csv
└── MLCS_2017/
    └── MLCS_2017_poverty_lines_and_equivalence_scale.csv
```

The "Fingerprint" lines give the size and the first 16 characters of the SHA-256 checksum of the copy the authors used, so that you can tell whether your download is the same version. Sources are revised over time; a later version will run but may give slightly different estimates.

The columns "Read by" refer to the scripts in `code/`: 01 = `01_harmonise_prices.R`, 02 = `02_harmonise_conflict_economy.R`, 03 = `03_conflict_economy_analysis.R`.

## 1. WFP food prices (`WFP/`)

- **Files:** `wfp_food_prices_mmr.csv` (required; read by 01 and 02) and `wfp_markets_mmr.csv` (optional; read by 03 for one market count, which is left blank if the file is absent).
- **Source:** World Food Programme market price monitoring, "Myanmar - Food Prices", Humanitarian Data Exchange (HDX): https://data.humdata.org/dataset/wfp-food-prices-for-myanmar
- **Version used:** the download date is not recorded. The authors' copy holds 60,629 price rows, the last dated 15 July 2026.
- **Fingerprint:** `wfp_food_prices_mmr.csv` 7,456,273 bytes, SHA-256 `09dc69164b65d18a…`; `wfp_markets_mmr.csv` 15,608 bytes, `1220c20f310df157…`.
- **Columns used:** `date`, `admin1`, `admin2`, `market`, `market_id`, `latitude`, `longitude`, `commodity`, `unit`, `pricetype`, `price`.
- **Note on the first row:** both scripts drop the first row after the header, which in HDX downloads is the HXL hashtag row (`#date,#adm1+name,...`). The authors' copy had no hashtag row, so its first price row (Wai Maw market, rice, 15 January 2008) was dropped instead. This row lies outside every estimate window except the all-year WFP item indices used for panel B of the pass-through model (Supplementary Material 3). To reproduce the published values exactly, use a copy without the hashtag row; with the hashtag row the 2008 row is kept.
- **Terms:** see the licence stated on the HDX dataset page (see source).

## 2. Joint Market Monitoring Initiative (`JMMI/`)

- **Files (16, read by 01):**
  `MMR_JMMI_Dataset_Round_1_-_May_2025.xlsx`, `MMR_JMMI_Dataset_Round_2_-_June_2025.xlsx`, `MMR_JMMI_Dataset_Round_3_-_July_2025.xlsx`, `MMR_JMMI_Dataset_Round_4_-_August_2025.xlsx`, `MMR_JMMI_Dataset_Round_5_-_September_2025.xlsx`, `MMR_JMMI_Dataset_Round_6_-_October_2025.xlsx`, `MMR_JMMI_Dataset_Round_7_-_November_2025.xlsx`, `MMR_JMMI_Dataset_Round_8_-_December_2025.xlsx`, `MMR_JMMI_Dataset_Round_9_-_January_2026.xlsx`, `MMR_JMMI_Dataset_Round_10_-_February_2026.xlsx`, `MMR_JMMI_Dataset_Round_11_-_March_2026_0.xlsx`, `MMR_JMMI_Dataset_Round_12_-_April_2026.xlsx`, `MMR_JMMI_Dataset_Round_13_May_2026.xlsx`, `MMR_JMMI_Dataset_Round_14_June_2026_0.xlsx`, `MMR_JMMI_Dataset_Round_15_July2026.xlsx`, `MMR_JMMI_Dataset_Round_16_August_2026_0.xlsx`.
  Keep the published file names: the round number, month and year are read from them. Every `.xlsx` file in the folder is read, so keep nothing else there.
- **Sheets used:** the cleaned vendor data sheet (name containing "clean"), "Item list and MFS composition" (minimum expenditure basket quantities) and "Cost of baskets" (published basket costs).
- **Source:** Cash and Markets Working Group (CMWG) and REACH, Myanmar Joint Market Monitoring Initiative datasets, rounds 1 to 16 (May 2025 to August 2026), published by the Myanmar Information Management Unit (MIMU): https://themimu.info/joint-market-monitoring-initiative
- **Version used:** the files as named above; download dates are not recorded.
- **Fingerprint (bytes, SHA-256):** round 1 2,696,576 `e64bb39d1f6135a7…`; round 2 2,776,276 `ba734fe5886ddb12…`; round 3 2,443,725 `02bb5f3727de779b…`; round 4 2,107,936 `8cc2efb93feaabe8…`; round 5 2,326,056 `8af0c4a5d0e942c6…`; round 6 2,138,439 `dcd255275574c9c5…`; round 7 2,078,366 `5ad4ac13b3b2a58f…`; round 8 1,787,157 `f77830d7c1cc65a7…`; round 9 2,311,791 `0fdc5b6a4c06f2d8…`; round 10 1,631,989 `6d701da24b0214f7…`; round 11 2,407,556 `c9e475c7eca20d7f…`; round 12 3,509,086 `eb4f1722a1cb2ea0…`; round 13 5,967,825 `c4a1897579f26d7b…`; round 14 6,164,708 `e76fc19a49bf6270…`; round 15 6,216,909 `798ff9f2bd4797f0…`; round 16 5,678,393 `d317ddf5a70d8b6d…`.
- **Terms:** see the terms on the MIMU page (see source).

## 3. Myanmar Household Welfare Survey (`MHWS/`)

- **Files (read by 01 and 02):** `mhws_rd1.dta` to `mhws_rd9.dta`, the household data file of each round in Stata format. Rename the downloaded files to these names (lower case) if they differ. Codebooks and questionnaires are not read.
- **Source:** International Food Policy Research Institute (IFPRI), Myanmar Household Welfare Survey, Harvard Dataverse:

  | Round | Fielding | DOI | Version cited by the authors |
  |---|---|---|---|
  | 1 | Dec 2021 to Feb 2022 | https://doi.org/10.7910/DVN/1R3F3U | V2 |
  | 2 | Apr to Jun 2022 | https://doi.org/10.7910/DVN/LPNMTK | V3 |
  | 3 | Jul to Aug 2022 | https://doi.org/10.7910/DVN/GVJKAI | V2 |
  | 4 | Oct to Dec 2022 | https://doi.org/10.7910/DVN/IKGJWF | V3 |
  | 5 | Mar to Jun 2023 | https://doi.org/10.7910/DVN/H75AJW | V2 |
  | 6 | Aug to Nov 2023 | https://doi.org/10.7910/DVN/CVKOPF | V2 |
  | 7 | Apr to Jun 2024 | https://doi.org/10.7910/DVN/WA1P4X | V3 |
  | 8 | Oct to Dec 2024 | https://doi.org/10.7910/DVN/QM0VT0 | V2 |
  | 9 | Jul to Nov 2025 | https://doi.org/10.7910/DVN/DM37AG | V1 |

  The versions are those in the authors' data citations, checked on 29 November 2026; the download dates of the files used are not recorded.
- **Fingerprint (bytes, SHA-256):** rd1 12,079,781 `6f55cddb75da8b21…`; rd2 27,514,694 `61c1b6463610f45a…`; rd3 81,712,584 `5a113be56870e563…`; rd4 87,296,817 `a66a2c911a69da1d…`; rd5 69,386,948 `d14b508d2daa6ec3…`; rd6 63,501,365 `6a236771086d633b…`; rd7 84,846,773 `6d4227aed7cbe8a6…`; rd8 90,172,066 `6edfdb8d13093d7d…`; rd9 88,714,317 `879b2bad2ef21773…`.
- **Terms:** the terms of use and licence shown on each Dataverse record (see source).

## 4. ACLED event data (`ACLED/`)

- **File (read by 02; 01 lists it but does not use it):** one event-level export for Myanmar in `.csv` format. Only the first file in the folder is read, so keep a single file there. The authors used `ACLED Data_2026-09-20_event_date_from_2021-01-01_event_date_to_2026-09-20.csv`: exported on 20 September 2026, events from 1 January 2021 to 20 September 2026, country Myanmar. Estimates use months up to September 2026.
- **Columns used:** `event_date`, `event_type`, `sub_event_type`, `disorder_type`, `admin1`, `admin3`, `latitude`, `longitude`, `geo_precision`, `fatalities`.
- **Source:** Armed Conflict Location & Event Data (ACLED), https://acleddata.com (data export after registration; the exact export page is not recorded, see source).
- **Fingerprint:** 70,799,106 bytes, SHA-256 `db78496f0dce54d2…`.
- **Terms:** ACLED's terms of use and attribution policy. ACLED data may not be redistributed, so neither the events nor any event counts derived from them are included in this repository. ACLED asks academic users to cite Raleigh, C., Kishi, R. and Linke, A. (2023), Humanities and Social Sciences Communications 10, 74, https://doi.org/10.1057/s41599-023-01559-4, and to state the access date and filters.

## 5. MIMU township boundaries (`MIMU_boundaries/mmr_adm3_mimu_v94/`)

- **Files (read by 02):** `mmr_polbnda_adm3_250k_mimu_1.shp`, `.shx`, `.dbf`, `.prj` (the authors' copy also has `.cst`). Fields used: `TS_PCODE`, `ST_PCODE`.
- **Source:** Myanmar Information Management Unit (MIMU), Myanmar Township Boundaries MIMU v9.4 (Admin 3, P-code version 9.4, dataset date 18 June 2023), via HDX: https://data.humdata.org/dataset/mimu-geonode-myanmar-township-boundaries-mimu . The authors' copy was obtained from the MIMU GeoNode web feature service, layer `geonode:mmr_polbnda_adm3_250k_mimu_1`: http://geonode.themimu.info/geoserver/geonode/ows?format_options=charset%3AUTF-8&outputFormat=SHAPE-ZIP&version=1.0.0&service=WFS&request=GetFeature&typename=geonode:mmr_polbnda_adm3_250k_mimu_1
- **Fingerprint:** `.shp` 4,727,572 bytes, SHA-256 `7616d353dd931087…`; `.dbf` 598,249 bytes, `cf5502b4e82c8a75…`.
- **Terms:** free to use with attribution to MIMU; MIMU states that the boundaries cannot be used on an online platform without its prior written agreement.

## 6. MIMU P-codes (`MIMU_PCodes/`)

- **File (read by 01):** `Myanmar_PCodes_Release_9.7_Jan2026_StRgn_Dist_Tsp_Town_Ward_VT.xlsm`. The script takes the first file in the folder whose name contains `StRgn_Dist_Tsp`, and reads sheet `01_SR` (columns `SR_Pcode`, `SR_Name_Eng`) to code states and regions.
- **Source:** Myanmar Information Management Unit (MIMU), Myanmar P-codes, release 9.7, January 2026. The download URL is not recorded (see source).
- **Fingerprint:** 2,079,584 bytes, SHA-256 `11fff1b1eca8b1ff…`.
- **Terms:** see source.

## 7. FAOSTAT consumer price indices (`FAOSTAT/`)

- **File (read by 02 and 03):** `mmr_faostat_consumer_price_indices.csv`, the FAOSTAT consumer price indices for Myanmar, with columns `Iso3, StartDate, EndDate, Area Code, Area Code (M49), Area, Item Code, Item, Element Code, Element, Months Code, Months, Year Code, Year, Unit, Value, Flag, Note`. The general index (`Item Code` 23012, 2015 = 100) is used, with its flags.
- **Source:** FAO, FAOSTAT Consumer Price Indices (domain CP): https://www.fao.org/faostat/en/#data/CP . The authors cite the update of 20 October 2026; the copy used runs to December 2025.
- **Note on the first row:** the scripts drop the first row after the header (written for files with an HXL hashtag row). In the authors' copy this is a food-index row (item 23013), which is not used, so it has no effect.
- **Fingerprint:** 136,664 bytes, SHA-256 `dabf22ea0cc427f6…`.
- **Terms:** FAOSTAT terms of use (see source).

## 8. World Bank real-time currency prices (`World_Bank/`)

- **File (read by 02 and 03):** `real-time-currency-prices-for-myanmar.csv`. Columns used: `DATES` and `exchange_rate_unofficial`, averaged over markets by month. From August 2022 this column carries values close to the Central Bank of Myanmar reference rate (about 2,100 kyat per dollar), and the paper uses it as the official rate.
- **Source:** World Bank Group (producer B.P.J. Andrée), "Myanmar - Real Time Prices", resource "Real Time Currency Prices for Myanmar", HDX: https://data.humdata.org/dataset/myanmar-real-time-prices ; also World Bank Microdata Library catalogue 6150 (MMR_2023_RTFX_v01_M): https://microdata.worldbank.org/catalog/6150
- **Version used:** not recorded; the copy used has monthly dates up to 1 August 2026. The authors' data citation refers to the version of 17 November 2026.
- **Fingerprint:** 13,816,167 bytes, SHA-256 `df86d639a7215a14…`.
- **Terms:** Creative Commons Attribution (CC BY), as stated on HDX.

## 9. MLCS 2017 poverty lines (`MLCS_2017/`)

- **File (read by 02):** `MLCS_2017_poverty_lines_and_equivalence_scale.csv`, a small table typed from the published report. The code needs the columns `item` and `value` and three rows whose `item` is exactly `Poverty line`, `Food poverty line` and `Non-food poverty line`, with values in 2017 Q1 kyat per adult equivalent per day. The authors' file also has the columns `table`, `unit` and `source` and further rows (median expenditures and the adult-equivalence scale of Table A1.1); these are not used.
- **Source:** Central Statistical Organization, UNDP and World Bank (2019), Myanmar Living Conditions Survey 2017, Report 03: Poverty Report, Annex 1, Table A1.2: https://documents.worldbank.org/curated/en/921021561058201854/pdf/Myanmar-Living-Condition-Survey-2017-Report-3-Poverty-Report.pdf
- **Terms:** see source.

## Optional: reference series for the reproduction checks (`data/reference_checks/`)

Scripts 02 and 03 carry copies of the diet-costing functions of a companion national costing pipeline (`02_cohd_analysis.R`, which is not part of this repository). If that pipeline's outputs `cohd_state_month.csv`, `unaffordable_share_national_95ci.csv`, `hdb_vs_meb_by_state_jun_aug_2026.csv` and `method_scenarios.csv` are placed in `data/reference_checks/`, the scripts check that the copied functions reproduce them (checks 2, 0a, 0c and 9a in the run logs) and copy the relevant scenario rows to `outputs/sensitivity/R7_method_scenarios_from_frozen_pipeline.csv`. Without these files the checks are skipped and every other output is unchanged.
