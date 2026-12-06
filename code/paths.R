# =============================================================================
# paths.R
# Every file location used by the pipeline, relative to the repository root. Each script sources this file first, so the scripts
# must be run from the repository root, for example:  Rscript code/01_harmonise_prices.R
# Nothing here loads a package or changes the state of R; only character constants are defined.
# =============================================================================

# ---- Third-party inputs (not distributed; see data/raw/README.md for sources, file names and terms) ----------------------------------
PATH_RAW      <- file.path("data", "raw")
PATH_WFP      <- file.path(PATH_RAW, "WFP")                                   # wfp_food_prices_mmr.csv, wfp_markets_mmr.csv
PATH_JMMI     <- file.path(PATH_RAW, "JMMI")                                  # MMR_JMMI_Dataset_Round_*.xlsx (rounds 1 to 16)
PATH_MHWS     <- file.path(PATH_RAW, "MHWS")                                  # mhws_rd1.dta ... mhws_rd9.dta
PATH_ACLED    <- file.path(PATH_RAW, "ACLED")                                 # one ACLED event export (.csv) for Myanmar
PATH_MIMU_TSP <- file.path(PATH_RAW, "MIMU_boundaries", "mmr_adm3_mimu_v94")  # mmr_polbnda_adm3_250k_mimu_1.shp (+ .dbf, .shx, .prj)
PATH_PCODE    <- file.path(PATH_RAW, "MIMU_PCodes")                           # Myanmar_PCodes_Release_*_StRgn_Dist_Tsp_*.xlsm
PATH_FAOSTAT  <- file.path(PATH_RAW, "FAOSTAT")                               # mmr_faostat_consumer_price_indices.csv
PATH_WB_FX    <- file.path(PATH_RAW, "World_Bank")                            # real-time-currency-prices-for-myanmar.csv
PATH_MLCS     <- file.path(PATH_RAW, "MLCS_2017")                             # MLCS_2017_poverty_lines_and_equivalence_scale.csv

# ---- Data created by the authors (distributed with the repository) ----------------------------------------------------------------
PATH_FX       <- file.path("data", "exchange_rate")   # parallel-market exchange rate compiled by the research team and the files derived from it
PATH_LOOKUP   <- file.path("data", "lookup")          # methods_pivot_table_final.csv (text of Supplementary Material 1)

# ---- Files written by the pipeline -----------------------------------------------------------------------------------------------------
PATH_DERIVED_CORE <- file.path("data", "derived", "core")              # written by 01_harmonise_prices.R
PATH_DERIVED_CE   <- file.path("data", "derived", "conflict_economy")  # written by 02_harmonise_conflict_economy.R
PATH_OUT          <- "outputs"                                         # written by 03_conflict_economy_analysis.R

# ---- Optional reference series for reproduction checks ---------------------------------------------------------------------------------
# Outputs of the companion national costing pipeline (02_cohd_analysis.R, not part of this repository): cohd_state_month.csv,
# unaffordable_share_national_95ci.csv, hdb_vs_meb_by_state_jun_aug_2026.csv and method_scenarios.csv. When these files are placed
# here, scripts 02 and 03 check that the diet-costing functions they carry reproduce them; when they are absent the checks are skipped
# and no estimate changes.
PATH_REFCHECK <- file.path("data", "reference_checks")
