# =============================================================================
# 01_harmonise_prices.R
# Cost of a Healthy Diet in Myanmar: DATA HARMONISATION (core costing pipeline, step 1 of 3)
# Builds one long, quote-level price file from three sources, plus wages, the
# MHWS household income and composition file, the exchange-rate series, the
# JMMI minimum expenditure basket (MEB) food quantities and published costs,
# and the food-item composition table. Run from the repository root:
#   Rscript code/01_harmonise_prices.R
# All paths are set in code/paths.R.
#
# Sources
#   JMMI   Cash and Markets Working Group / REACH Joint Market Monitoring
#          Initiative, rounds 1-16 (May 2025 - Aug 2026), vendor level, township
#          P-codes. Kg-standardised prices as published by JMMI (pyi 2.16 kg,
#          viss 1.63 kg, banana bunch 1.4 kg, egg 20 per kg); palm oil per litre
#          is converted to kg at 0.92.
#   WFP    WFP market price monitoring via HDX, retail, Jan 2021 onward, market
#          level with coordinates and state names. Units KG, L (0.92 kg),
#          10 pcs eggs (0.5 kg), 1.6 KG (=1 viss, corrected to 1.63293).
#   MHWS   IFPRI Myanmar Household Welfare Survey rounds 1-9, food-vendor price
#          module H (asked of food-business households), state level (township
#          codes are anonymised). Units: pyi (rice, 2.13 kg, FAO GIEWS FPMA
#          factor for Emata), viss 1.63293 kg, 10 kyatthar 0.163293 kg,
#          hand of banana 1.4 kg (ASSUMPTION, flagged), egg 0.05 kg.
#          Leafy greens per bunch and pulses per can are dropped (no weight).
#          Note: the rice pyi is 2.13 kg in MHWS (FPMA Emata factor) but JMMI's
#          own kg standardisation uses 2.16 kg; JMMI prices are taken as
#          published, so the two sources differ by 1.4 percent in this factor.
#
# Outputs (data/derived/core/)
#   price_long.csv               one row per price quote, price_per_kg in MMK
#   wages_long.csv               unskilled daily wages (JMMI vendor reports from round 11;
#                                MHWS community wage items J.11-J.14 in MMK, all rounds,
#                                with the reporting household's weight and urban/rural code)
#   mhws_household_income.csv    one row per MHWS household and round: weights, size,
#                                income components and flags, composition counts by band
#   meb_food_basket.csv          JMMI MEB food quantities by round ('Item list and MFS composition')
#   meb_published_costs.csv      JMMI published MEB food basket costs by round, national and state
#   food_item_info.csv           HDB group, kcal per kg as purchased, sources
#   build_log.txt
# It also rewrites the two files derived from the authors' parallel exchange rate in data/exchange_rate/ (parallel_rate_monthly.csv
# and mhws_round_fx.csv); the rewritten files are identical to the distributed copies.
# ACLED processing in section 10 belongs to an earlier version of the project and is switched off (RUN_ACLED <- FALSE); the
# conflict data for this study are built in 02_harmonise_conflict_economy.R.
# =============================================================================

if (!file.exists(file.path("code", "paths.R"))) stop("Run this script from the repository root:  Rscript code/01_harmonise_prices.R")
source(file.path("code", "paths.R"))
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(purrr); library(stringr)
  library(readr); library(readxl); library(haven)
})
set.seed(20261113)
RUN_ACLED <- FALSE   # earlier ACLED township build (requires sf and the ACLED and MIMU files); off: not used by this study

# ---- 0. Paths -----------------------------------------------------------------
# Set in code/paths.R (relative to the repository root).
DIR_MHWS     <- PATH_MHWS                                        # raw MHWS .dta files
DIR_OUT      <- PATH_DERIVED_CORE; dir.create(DIR_OUT, recursive = TRUE, showWarnings = FALSE)
LOG <- character(0); logit <- function(...) { m <- paste0(...); message(m); LOG <<- c(LOG, m) }
t_start <- Sys.time()

# ---- 1. Unit ledger -----------------------------------------------------------
KG_VISS      <- 1.63293   # MPLCS 2017 Technical Report Table 3.1 (IHLCA-II App. 5)
KG_KYATTHA10 <- 0.163293  # 10 kyatthar = 0.1 viss
KG_PYI_RICE  <- 2.13      # FAO GIEWS FPMA metadata, CSO series, Emata medium (MHWS); JMMI standardises its own pyi at 2.16 kg
KG_EGG       <- 0.05      # JMMI factor (20 eggs per kg); FPN toolkit example 0.044
KG_BANANA_BUNCH <- 1.4    # JMMI factor for "1 bunch"; applied to MHWS "hand" as an ASSUMPTION
KG_PER_L_OIL <- 0.92      # FAO/INFOODS Density Database v2.0, vegetable oils 0.91-0.92
SENTINELS    <- c(9996, 9997, 9998, 9999)

# ---- 2. Food item information (HDB groups; kcal per kg AS PURCHASED) ---------
# Primary: Food Prices for Nutrition Food Item Information Database (toolkit v7.0),
# energy per 100 g edible x 10 x edible portion. Myanmar-specific items and items
# where FIID differs from MPLCS 2017 Table A2.2 by >15%: MPLCS value used and noted.
food_item_info <- tribble(
  ~item,           ~item_label,                       ~hdb_group,                ~kcal_per_kg_ap, ~energy_kcal_100g_edible, ~edible_portion, ~composition_source,                                              ~note,
  "rice",          "Rice (long grain)",              "Starchy staples",         3650,  365, 1.00, "FIID: USDA SR28 20444 white long-grain raw",            "MPLCS A2.2 Emata 3540, Ngasein 3820",
  "rice_short",    "Rice (short grain)",             "Starchy staples",         3600,  360, 1.00, "FIID: USDA SR28 20450 white medium-grain raw",          "MPLCS A2.2 Nga kywe 3570, Medone 3510",
  "potato",        "Potato",                          "Starchy staples",          578,   77, 0.75, "FIID: USDA SR28 11352",                                 "MPLCS A2.2 670 as purchased (EP 0.80)",
  "pulses",        "Pulses",                         "Legumes nuts and seeds",  3780,  378, 1.00, "FIID: USDA SR28 16056 chickpea raw",                    "MPLCS A2.2 chickpea 3680",
  "chickpea_split","Split chickpea",                 "Legumes nuts and seeds",  3780,  378, 1.00, "FIID: USDA SR28 16056 chickpea raw",                    "MPLCS A2.2 gram 3680",
  "onion",         "Onion",                           "Vegetables",               360,   40, 0.90, "FIID: USDA SR28 11282",                                 "not in MPLCS A2.2 (other veg 220)",
  "tomato",        "Tomato",                          "Vegetables",               164,   18, 0.91, "FIID: USDA SR28 11529",                                 "MPLCS A2.2 188 as purchased",
  "eggplant",      "Eggplant",                        "Vegetables",               203,   25, 0.81, "FIID: USDA SR28 11209",                                 "MPLCS A2.2 250",
  "longbean",      "Long bean (yardlong)",            "Vegetables",               447,   47, 0.95, "USDA SR28 11190 yardlong bean raw",                     "MPLCS A2.2 266 (>15% apart, USDA kept, flag)",
  "watercress",    "Watercress",                      "Vegetables",                99,   11, 0.90, "USDA SR28 11591",                                        "",
  "water_spinach", "Water spinach (water leaf)",      "Vegetables",               336,   NA,   NA, "MPLCS 2017 Table A2.2 item 8095 (wastage 20)",          "not in FIID",
  "banana",        "Banana",                          "Fruits",                   570,   89, 0.64, "FIID: USDA SR28 09040",                                 "MPLCS A2.2 600 as purchased",
  "egg",           "Chicken egg",                     "Animal source foods",     1258,  143, 0.88, "FIID: USDA SR28 01123",                                 "MPLCS A2.2 1390 (10% apart); unit weight 0.05 kg",
  "chicken_meat",  "Chicken",                        "Animal source foods",     1462,  215, 0.68, "FIID: USDA SR28 05006 broilers meat & skin raw",        "MPLCS A2.2 1220 (>15% apart, FIID kept, flag)",
  "pork_meat",     "Pork",                            "Animal source foods",     3359,   NA,   NA, "MPLCS 2017 Table A2.2 item 8037 medium-fat pork",       "FIID pork cuts 170-518 kcal/100g; Myanmar mixed cut used",
  "fresh_fish",    "Fresh fish",                     "Animal source foods",      626,   NA,   NA, "MPLCS 2017 Table A2.2 item 8058 (wastage 42)",          "FIID carp 117/0.53 = 620 agrees",
  "fish_dried",    "Dried fish",                      "Animal source foods",     2800,   NA,   NA, "MPLCS 2017 Table A2.2 item 8071 dried small river fish","FIID WA2019 whole dried fish 316/0.75 = 2370 (>15% apart, Myanmar value used)",
  "fish_paste",    "Fish paste (ngapi)",              "Exclude",                 1650,   NA,   NA, "MPLCS 2017 Table A2.2 item 8079 shrimp paste",          "condiment: excluded from selection per FPN protocol; set hdb_group to Animal source foods for a sensitivity",
  "shrimp",        "Shrimp, fresh",                   "Animal source foods",      377,   NA,   NA, "MPLCS 2017 Table A2.2 item 8064 (wastage 54)",          "",
  "palm_oil",      "Palm oil",                        "Oils and fats",           8840,  884, 1.00, "FIID: USDA SR28 oils 884",                              "MPLCS A2.2 8840; 0.92 kg per litre",
  "cooking_oil",   "Cooking oil",                    "Oils and fats",           8840,  884, 1.00, "FIID: USDA SR28 oils 884",                              "palm/groundnut/sesame/sunflower coalesced",
  "salt",          "Salt",                            "Exclude",                    0,   NA,   NA, "HDB excludes condiments",                                ""
)
write_csv(food_item_info, file.path(DIR_OUT, "food_item_info.csv"))

# ---- 3. Geography: MIMU state/region P-codes ---------------------------------
pcode_file <- list.files(PATH_PCODE, pattern = "StRgn_Dist_Tsp", full.names = TRUE)[1]
sr <- read_excel(pcode_file, sheet = "01_SR") %>% select(SR_Pcode, SR_Name_Eng) %>% mutate(key = tolower(gsub("[^a-z]", "", tolower(SR_Name_Eng))))
sr_lookup <- function(name) { k <- gsub("[^a-z]", "", tolower(name)); sr$SR_Pcode[match(k, sr$key)] }
# Comparison key: Bago East + West pooled (MHWS reports Bago as one region)
cmp_key <- function(pcode) ifelse(pcode %in% c("MMR007", "MMR008"), "MMR007_008", pcode)
sr_name <- function(pcode) ifelse(pcode == "MMR007_008", "Bago", sr$SR_Name_Eng[match(pcode, sr$SR_Pcode)])

# ---- 4. JMMI ------------------------------------------------------------------
jmmi_files <- list.files(PATH_JMMI, pattern = "\\.xlsx$", full.names = TRUE)
jmmi_files <- jmmi_files[order(as.integer(str_match(basename(jmmi_files), "Round_(\\d+)")[, 2]))]
jmmi_core <- c(rice = "rice_price_item", chickpea_split = "chickpea_split_price_item", onion = "onion_price_item",
               tomato = "tomato_price_item", banana = "banana_price_item", egg = "egg_price_kg_item",
               chicken_meat = "chicken_meat_price_item", pork_meat = "pork_meat_price_item", fish_dried = "fish_dried_price_item",
               fish_paste = "fish_paste_price_item", palm_oil = "palm_oil_price_item", salt = "salt_price_item")
jmmi_unit <- c(rice = "pyi", chickpea_split = "viss", onion = "viss", tomato = "viss", banana = "bunch", egg = "piece",
               chicken_meat = "viss", pork_meat = "viss", fish_dried = "viss", fish_paste = "viss", palm_oil = "litre", salt = "viss")
jmmi_extra <- c(eggplant = "eggplant_mmr_price_item", longbean = "longbean_mmr_price_item", watercress = "watercress_mmr_price_item",
                fresh_fish = "fresh_fish_mmr_price_item", shrimp = "shrimp_mmr_price_item")   # viss; rounds 14+ (mostly empty)
jmmi_round_month <- function(f) { m <- str_match(basename(f), "Round_(\\d+)_?-?_?([A-Za-z]+)_?(\\d{4})")
  list(round = as.integer(m[2]), month = format(as.Date(paste("01", m[3], m[4]), "%d %B %Y"), "%Y-%m")) }

read_jmmi <- function(f) {
  rm_ <- jmmi_round_month(f); rnd <- rm_$round; month <- rm_$month
  sh <- excel_sheets(f); sh <- sh[grepl("clean", sh, ignore.case = TRUE)][1]
  d <- read_excel(f, sheet = sh, guess_max = 5000)
  meta <- tibble(source = "JMMI", round = rnd, month = month,
                 admin1_pcode = d$admin1_code, admin1 = d$admin1_label,
                 admin3_pcode = d$admin3_code, admin3 = d$admin3_label,
                 # vendor (interview) identifier: `_uuid`; round 4 (August 2025) has no `_uuid` column, so its KoBo `_id` is used, prefixed by the round
                 vendor_id = if ("_uuid" %in% names(d)) d$`_uuid` else paste0("R", rnd, "_id_", d$`_id`), urban_rural = d$urban_rural, modality = d$survey_modality,
                 earthquake_affected = as.character(d$earthquake_affected),
                 # Rows with neither interview mode nor shop type are the WFP price-monitoring records that the JMMI README says
                 # supplement partner interviews (rounds 5 and 13 to 16; 1,497 rows). They are tagged here and excluded from the JMMI
                 # series in the analysis, so that JMMI and WFP remain independent sources.
                 jmmi_origin = if_else(is.na(d$survey_modality) & (if ("shop_type" %in% names(d)) is.na(d$shop_type) else TRUE), "wfp_supplement", "partner_interview"))
  core <- imap_dfr(jmmi_core, function(col, item) {
    if (!col %in% names(d)) return(NULL)
    p <- suppressWarnings(as.numeric(d[[col]])); it <- item; u <- unname(jmmi_unit[[item]])
    kg <- if (it == "palm_oil") p / KG_PER_L_OIL else p
    kb <- if (it == "palm_oil") "JMMI kg price; L->kg 0.92" else "JMMI standardised kg"
    meta %>% mutate(item = it, unit_sold = u, price_per_unit_mmr = NA_real_, price_per_kg = kg, kg_basis = kb) %>% filter(!is.na(price_per_kg))
  })
  extra <- imap_dfr(jmmi_extra, function(col, item) {
    if (!col %in% names(d)) return(NULL)
    p <- suppressWarnings(as.numeric(d[[col]])); it <- item
    meta %>% mutate(item = it, unit_sold = "viss", price_per_unit_mmr = p, price_per_kg = p / KG_VISS, kg_basis = "viss 1.63293") %>% filter(!is.na(price_per_kg))
  })
  wages <- if ("labor_unskilled_mmr_price_item" %in% names(d)) {
    meta %>% mutate(wage_type = "unskilled_daily_vendor_report", wage_mmk = suppressWarnings(as.numeric(d$labor_unskilled_mmr_price_item))) %>% filter(!is.na(wage_mmk), wage_mmk > 0)
  } else NULL
  logit(sprintf("JMMI R%d %s: %d rows (%d partner interviews, %d WFP-supplied), %d core quotes, %d extra quotes, %d wage reports", rnd, month, nrow(d), sum(meta$jmmi_origin == "partner_interview"), sum(meta$jmmi_origin == "wfp_supplement"), nrow(core), nrow(extra), if (is.null(wages)) 0 else nrow(wages)))
  list(prices = bind_rows(core, extra), wages = wages)
}
jm <- map(jmmi_files, read_jmmi)
jmmi_prices <- bind_rows(map(jm, "prices")); jmmi_wages <- bind_rows(map(jm, "wages"))

# ---- 5. WFP -------------------------------------------------------------------
w <- read_csv(file.path(PATH_WFP, "wfp_food_prices_mmr.csv"), skip = 0, show_col_types = FALSE) %>% filter(!startsWith(as.character(date), "#"))   # drop the HXL hashtag row if the download has one (see data/raw/README.md)
w <- w %>% mutate(date = as.Date(date), price = as.numeric(price)) %>% filter(date >= as.Date("2021-01-01"), pricetype == "Retail")
wfp_map <- c("Rice (low quality)" = "rice", "Pulses" = "pulses", "Oil (palm)" = "palm_oil", "Onions (local)" = "onion",
             "Tomatoes (local)" = "tomato", "Eggs (local)" = "egg", "Salt" = "salt")
w <- w %>% mutate(item = unname(wfp_map[commodity]),
                  kg_per_unit = case_when(unit == "KG" ~ 1, unit == "L" ~ KG_PER_L_OIL, unit == "10 pcs" ~ 10 * KG_EGG, unit == "1.6 KG" ~ KG_VISS, TRUE ~ NA_real_),
                  admin1_pcode = sr_lookup(admin1))
wfp_prices <- w %>% filter(!is.na(item), !is.na(kg_per_unit)) %>%
  transmute(source = "WFP", round = NA_integer_, month = format(date, "%Y-%m"), admin1_pcode, admin1, admin3_pcode = NA_character_, admin3 = admin2,
            vendor_id = paste(market_id, market, sep = "|"), urban_rural = NA_character_, modality = NA_character_, earthquake_affected = NA_character_,
            item, unit_sold = unit, price_per_unit_mmr = price, price_per_kg = price / kg_per_unit, kg_basis = "WFP unit ledger")
logit(sprintf("WFP: %d retail quotes from 2021-01, %d markets; unmatched states: %s", nrow(wfp_prices), n_distinct(wfp_prices$vendor_id),
              paste(unique(wfp_prices$admin1[is.na(wfp_prices$admin1_pcode)]), collapse = ",")))

# ---- 6. MHWS: food-vendor prices, community wages, household income and composition -------------
mhws_months <- c(`1` = "2022-01", `2` = "2022-05", `3` = "2022-08", `4` = "2022-11", `5` = "2023-05", `6` = "2023-10", `7` = "2024-05", `8` = "2024-11", `9` = "2025-09")
mhws_period <- c(`1` = "Dec 2021-Feb 2022", `2` = "Apr-Jun 2022", `3` = "Jul-Aug 2022", `4` = "Oct-Dec 2022", `5` = "Mar-Jun 2023", `6` = "Aug-Nov 2023", `7` = "Apr-Jun 2024", `8` = "Oct-Dec 2024", `9` = "Jul-Nov 2025")
mhws_state <- c(`1` = "MMR001", `2` = "MMR002", `3` = "MMR003", `4` = "MMR004", `5` = "MMR005", `6` = "MMR006", `7` = "MMR007_008", `8` = "MMR009", `9` = "MMR010",
                `10` = "MMR011", `11` = "MMR012", `12` = "MMR013", `14` = "MMR017", `15` = "MMR018", `131` = "MMR015", `132` = "MMR016", `133` = "MMR014")
clean_num <- function(x) { x <- suppressWarnings(as.numeric(x)); x[x %in% SENTINELS | x <= 0] <- NA; x }
coalesce_cols <- function(d, pattern) { cols <- grep(pattern, names(d), value = TRUE); if (!length(cols)) return(rep(NA_real_, nrow(d)))
  m <- sapply(cols, function(c) clean_num(d[[c]])); if (is.null(dim(m))) m <- matrix(m, ncol = 1); apply(m, 1, function(r) { r <- r[!is.na(r) & r > 10]; if (length(r)) min(r) else NA_real_ }) }
viss_or_10ky <- function(unit) case_when(unit == 1 ~ KG_VISS, unit == 2 ~ KG_KYATTHA10, TRUE ~ NA_real_)   # 1 = viss, 2 = 10 kyatthar
num   <- function(x) suppressWarnings(as.numeric(x))
isyes <- function(x) { f <- as.character(as_factor(x)); !is.na(f) & tolower(f) == "yes" }

# Household income and composition (module G, module I, module C and the round-4 roster):
#   activity income: 13 activities in the past month; unit code g_04_k (1 kyat, 2 lakh = 100,000 kyat, 9997/9998 refused/don't know);
#     value in g_04_k_in_mmk or g_04_k_in_lakh. When both value fields are filled the unit code decides.
#   remittances received in the past three months, domestic (i_02) and international (i_04), by round layout: rounds 1 to 3 a kyat value
#     (i_02, i_04, i_04_mmk); round 4 domestic per sender (i_02_kyats_01 for sender 1; i_02_mmk_0k hold lakh answers already in kyat;
#     senders 2 to 6 answering in kyat have no value field and are lost, see log); rounds 5 to 9 i_0x_kyats or i_0x_lakh (x 100,000).
#   income_status: activity_reported; partial_dk_refused (an activity amount refused or not known); no_income_flag (g_01_16); no_activity_listed
#     (kept, zero activity income); activity_listed_no_value. income_incomplete = partial_dk_refused or activity_listed_no_value (excluded in 02).
#   household size: nhhm where asked (rounds 7 to 9), otherwise floor(ppweight / hhweight), which recovers it exactly (verified on rounds 7 to 9).
#   composition counts by band: rounds 1, 7, 9 (c_01 0-4, c_02 5-14, c_03/c_04 women/men 15-64, c_05/c_06 women/men 65+); round 8 (c_01a 0-4,
#     c_01b 5-11, c_02 12-14, c_03 to c_06 as above); round 2 preloaded (c_0k_pre); round 4 from the roster (age hhm_c3_k, sex hhm_c2_k) counted
#     in the age classes of the MLCS 2017 Table A1.1 scale, by sex from age 10 (unknown sex kept separately). Equivalence scales and the
#     imputation of composition for rounds 3, 5 and 6 are computed in 02.
r4_band <- function(a) case_when(is.na(a) ~ NA_character_, a < 1 ~ "lt1", a <= 3 ~ "1_3", a <= 6 ~ "4_6", a <= 9 ~ "7_9", a <= 12 ~ "10_12", a <= 15 ~ "13_15", a <= 19 ~ "16_19", TRUE ~ "20p")
R4_COLS <- c("r4_lt1", "r4_1_3", "r4_4_6", "r4_7_9", as.vector(outer(c("r4_10_12", "r4_13_15", "r4_16_19", "r4_20p"), c("m", "f", "u"), paste, sep = "_")))

read_hh_income <- function(d, r) {
  n <- nrow(d)
  hhsize <- if ("nhhm" %in% names(d)) num(d$nhhm) else floor(d$ppweight / d$hhweight + 1e-6)
  act <- matrix(NA_real_, n, 13); act_dk <- matrix(FALSE, n, 13); both <- 0
  for (k in 1:13) {
    vm <- grep(sprintf("^g_04_0?%d_in_mmk$", k), names(d), value = TRUE); vl <- grep(sprintf("^g_04_0?%d_in_lakh$", k), names(d), value = TRUE)
    uc <- grep(sprintf("^g_04_0?%d$", k), names(d), value = TRUE)
    m <- if (length(vm)) num(d[[vm]]) else rep(NA, n); l <- if (length(vl)) num(d[[vl]]) else rep(NA, n)
    m[m %in% SENTINELS | m < 0] <- NA; l[l %in% SENTINELS | l < 0] <- NA
    u <- if (length(uc)) num(d[[uc]]) else rep(NA, n)
    both <- both + sum(!is.na(m) & !is.na(l))
    act[, k] <- case_when(u == 1 & !is.na(m) ~ m, u == 2 & !is.na(l) ~ l * 1e5,          # unit code decides when both fields are filled
                          is.na(u) & !is.na(m) ~ m, is.na(u) & !is.na(l) ~ l * 1e5, TRUE ~ NA_real_)
    act_dk[, k] <- u %in% c(9997, 9998)
  }
  g01 <- sapply(sprintf("g_01_%02d", 1:13), function(c) if (c %in% names(d)) isyes(d[[c]]) else rep(FALSE, n))
  no_income <- if ("g_01_16" %in% names(d)) isyes(d$g_01_16) else rep(FALSE, n)
  remit <- function(stem) {
    out <- rep(0, n); dk <- rep(FALSE, n); lost <- 0
    kv <- paste0(stem, "_kyats"); lv <- paste0(stem, "_lakh")
    if (kv %in% names(d) || lv %in% names(d)) {                                  # rounds 5 to 9
      kk <- if (kv %in% names(d)) num(d[[kv]]) else rep(NA, n); ll <- if (lv %in% names(d)) num(d[[lv]]) else rep(NA, n)
      kk[kk %in% SENTINELS | kk < 0] <- NA; ll[ll %in% SENTINELS | ll < 0] <- NA
      out <- coalesce(kk, 0) + coalesce(ll, 0) * 1e5
      dk <- num(d[[stem]]) %in% SENTINELS
    } else if (any(grepl(paste0("^", stem, "_mmk_0[1-6]$"), names(d)))) {        # round 4 domestic, per sender
      vals <- cbind(num(d[[paste0(stem, "_kyats_01")]]), sapply(grep(paste0("^", stem, "_mmk_0[1-6]$"), names(d), value = TRUE), function(c) num(d[[c]])))
      vals[vals %in% SENTINELS | vals < 0] <- NA; out <- rowSums(vals, na.rm = TRUE)
      units <- sapply(sprintf("%s_%02d", stem, 2:6), function(c) num(d[[c]]))
      lost <- sum(units == 1, na.rm = TRUE)
      dk <- rowSums(units == 9998, na.rm = TRUE) > 0 | num(d[[paste0(stem, "_01")]]) %in% SENTINELS
    } else {                                                                      # rounds 1 to 3 (and i_04_mmk in rounds 3 and 4)
      v <- if (paste0(stem, "_mmk") %in% names(d)) num(d[[paste0(stem, "_mmk")]]) else if (stem %in% names(d)) num(d[[stem]]) else rep(NA, n)
      dk <- v %in% SENTINELS; v[v %in% SENTINELS | v < 0] <- NA; out <- coalesce(v, 0)
    }
    list(v = out, dk = dk, lost = lost) }
  r2 <- remit("i_02"); r4 <- remit("i_04")
  cn <- function(v) if (v %in% names(d)) num(d[[v]]) else rep(NA_real_, n)
  comp <- tibble(n_c0_4 = NA_real_, n_c5_14 = NA_real_, n_c5_11 = NA_real_, n_c12_14 = NA_real_, n_f15_64 = NA_real_, n_m15_64 = NA_real_, n_f65p = NA_real_, n_m65p = NA_real_, comp_src = NA_character_, .rows = n)
  if (r %in% c(1, 7, 9)) comp <- comp %>% mutate(n_c0_4 = cn("c_01"), n_c5_14 = cn("c_02"), n_f15_64 = cn("c_03"), n_m15_64 = cn("c_04"), n_f65p = cn("c_05"), n_m65p = cn("c_06"), comp_src = "bands")
  if (r == 8) comp <- comp %>% mutate(n_c0_4 = cn("c_01a"), n_c5_11 = cn("c_01b"), n_c12_14 = cn("c_02"), n_f15_64 = cn("c_03"), n_m15_64 = cn("c_04"), n_f65p = cn("c_05"), n_m65p = cn("c_06"), comp_src = "bands")
  if (r == 2) comp <- comp %>% mutate(n_c0_4 = cn("c_01_pre"), n_c5_14 = cn("c_02_pre"), n_f15_64 = cn("c_03_pre"), n_m15_64 = cn("c_04_pre"), n_f65p = cn("c_05_pre"), n_m65p = cn("c_06_pre"), comp_src = "preloaded")
  ros <- as_tibble(setNames(rep(list(rep(NA_real_, n)), length(R4_COLS) + 1), c("r4_members_listed", R4_COLS)))
  if (r == 4) {
    ages <- sapply(sprintf("hhm_c3_%02d", 1:20), function(c) num(d[[c]])); sexes <- sapply(sprintf("hhm_c2_%02d", 1:20), function(c) num(d[[c]]))
    band <- matrix(r4_band(as.vector(ages)), n); sx <- matrix(ifelse(is.na(as.vector(sexes)), "u", ifelse(as.vector(sexes) == 1, "m", "f")), n)
    key <- matrix(ifelse(band %in% c("lt1", "1_3", "4_6", "7_9"), paste0("r4_", band), paste0("r4_", band, "_", sx)), n); key[is.na(band)] <- NA
    ros$r4_members_listed <- rowSums(!is.na(ages))
    for (k in R4_COLS) ros[[k]] <- rowSums(key == k, na.rm = TRUE)
    comp$comp_src <- "roster"
  }
  hh <- tibble(round = r, month = mhws_months[[as.character(r)]], hhid = as.character(d$hhid),
               admin1_cmp = unname(mhws_state[as.character(as.integer(d$b_06))]), hhweight = as.numeric(d$hhweight), ppweight = as.numeric(d$ppweight), hhsize = hhsize,
               urban_rural = case_when(num(d$b_07) == 2 ~ "urban", num(d$b_07) == 1 ~ "rural", TRUE ~ NA_character_),
               income_activity_mmk = rowSums(act, na.rm = TRUE), n_act_fields = rowSums(!is.na(act)), n_act_dk = rowSums(act_dk),
               n_act_listed = rowSums(g01), no_income_flag = no_income,
               remit_dom_3m = r2$v, remit_int_3m = r4$v, remit_dk = r2$dk | r4$dk) %>%
    mutate(remit_mmk_month = (remit_dom_3m + remit_int_3m) / 3, income_total_mmk = income_activity_mmk + remit_mmk_month,
           income_status = case_when(n_act_dk > 0 ~ "partial_dk_refused", n_act_fields > 0 ~ "activity_reported", no_income_flag ~ "no_income_flag",
                                     n_act_listed == 0 ~ "no_activity_listed", TRUE ~ "activity_listed_no_value"),
           income_incomplete = income_status %in% c("partial_dk_refused", "activity_listed_no_value")) %>%
    bind_cols(comp, ros)
  list(hh = hh, both = both, lost = r2$lost + r4$lost)
}

read_mhws <- function(r) {
  f <- file.path(DIR_MHWS, sprintf("mhws_rd%d.dta", r)); if (!file.exists(f)) { logit("MHWS round ", r, " file not found"); return(NULL) }
  d <- read_dta(f); names(d) <- tolower(names(d))
  n <- nrow(d)
  meta <- tibble(source = "MHWS", round = r, month = mhws_months[[as.character(r)]],
                 admin1_pcode = unname(mhws_state[as.character(as.integer(d$b_06))]), admin3_pcode = NA_character_, admin3 = NA_character_,
                 vendor_id = as.character(d$hhid), modality = "phone", earthquake_affected = NA_character_,
                 # B.07 "Do you live in a village tract (rural) or ward (urban)?": 1 village tract = rural, 2 ward = urban (labels in rounds 1 and 9)
                 urban_rural = case_when(num(d$b_07) == 2 ~ "urban", num(d$b_07) == 1 ~ "rural", TRUE ~ NA_character_)) %>%
    mutate(admin1 = sr_name(admin1_pcode))
  unit_kg <- function(ucol) if (ucol %in% names(d)) viss_or_10ky(clean_num(d[[ucol]])) else rep(KG_VISS, n)   # R1 lacks labels but codes are 1/2
  q <- list(
    rice        = list(p = if ("h_04_price" %in% names(d)) clean_num(d$h_04_price) else coalesce_cols(d, "^h_04_(0[1-3]|99)$"), kg = rep(KG_PYI_RICE, n), unit = "pyi", basis = "pyi 2.13 kg (FPMA Emata)"),
    rice_short  = list(p = if ("h_05_price" %in% names(d)) clean_num(d$h_05_price) else coalesce_cols(d, "^h_05_(0[1-3]|99)$"), kg = rep(KG_PYI_RICE, n), unit = "pyi", basis = "pyi 2.13 kg (FPMA Emata; short-grain variety not adjusted)"),
    potato      = list(p = clean_num(d$h_06), kg = unit_kg("h_06_unit"), unit = "viss/10ky", basis = "unit code"),
    pulses      = list(p = coalesce_cols(d, "^h_07_0[1-6]$"), kg = if ("h_07_unit" %in% names(d)) case_when(clean_num(d$h_07_unit) == 1 ~ KG_VISS, clean_num(d$h_07_unit) == 2 ~ KG_KYATTHA10, TRUE ~ NA_real_) else rep(KG_VISS, n), unit = "viss/10ky (can, pyi dropped)", basis = "unit code"),
    banana      = list(p = coalesce_cols(d, "^h_08_0[1-5]$"), kg = rep(KG_BANANA_BUNCH, n), unit = "hand", basis = "ASSUMED 1.4 kg per hand (JMMI bunch factor)"),
    onion       = list(p = clean_num(d$h_09), kg = unit_kg("h_09_unit"), unit = "viss/10ky", basis = "unit code"),
    chicken_meat= list(p = clean_num(d$h_11), kg = unit_kg("h_11_unit"), unit = "viss/10ky", basis = "unit code"),
    fish_dried  = list(p = coalesce_cols(d, "^h_12_0[1-7]$"), kg = unit_kg("h_12_unit"), unit = "viss/10ky", basis = "unit code"),
    fresh_fish  = list(p = coalesce_cols(d, "^h_13_(0[1-9]|1[01])$"), kg = unit_kg("h_13_unit"), unit = "viss/10ky", basis = "unit code"),
    cooking_oil = list(p = coalesce_cols(d, "^h_14_0[1-6]$"), kg = unit_kg("h_14_unit"), unit = "viss/10ky", basis = "unit code; oil sold by viss"),
    egg         = list(p = if ("h_14a" %in% names(d)) clean_num(d$h_14a) else rep(NA_real_, n), kg = rep(KG_EGG, n), unit = "piece", basis = "0.05 kg per egg (R8 label says dozen; values are per egg)")
  )
  out <- imap_dfr(q, function(z, item) { it <- item; meta %>% mutate(item = it, unit_sold = z$unit, price_per_unit_mmr = z$p, price_per_kg = z$p / z$kg, kg_basis = z$basis) %>% filter(!is.na(price_per_kg)) })
  wcols <- c(wage_constr_m = "j_11", wage_constr_f = "j_12", wage_ag_m = "j_13", wage_ag_f = "j_14")
  wages <- imap_dfr(wcols, function(v, wt) {
    col <- if (paste0(v, "_mmk") %in% names(d)) paste0(v, "_mmk") else if (v %in% names(d)) v else NA
    if (is.na(col)) return(NULL)
    x <- clean_num(d[[col]]); if (median(x, na.rm = TRUE) < 100) return(NULL)      # gate-coded variable, not a value
    meta %>% select(source, round, month, admin1_pcode, admin1, admin3_pcode, admin3, vendor_id) %>% mutate(wage_type = paste0(wt, "_daily_community"), wage_mmk = x) %>% filter(!is.na(wage_mmk))
  })
  inc <- read_hh_income(d, r)
  hh <- inc$hh
  logit(sprintf("MHWS R%d (%s): %d households, %d vendors with any price, %d quotes, %d wage reports; income: %d complete (%d incomplete), activity cells with both kyat and lakh %d, round-4 kyat senders without value field %d",
                r, mhws_period[[as.character(r)]], n, n_distinct(out$vendor_id), nrow(out), nrow(wages), sum(!hh$income_incomplete), sum(hh$income_incomplete), inc$both, inc$lost))
  list(prices = out, wages = wages, hh = hh)
}
mh <- map(1:9, read_mhws)
mhws_prices <- bind_rows(map(mh, "prices")); mhws_hh <- bind_rows(map(mh, "hh"))
# MHWS wage reports carry the reporting household's weight and urban/rural code (all reports match a household)
mhws_wages <- bind_rows(map(mh, "wages")) %>% left_join(mhws_hh %>% select(round, hhid, hhweight, urban_rural), by = c("round", "vendor_id" = "hhid"))
logit(sprintf("MHWS wage reports matched to household weights: %.4f", mean(!is.na(mhws_wages$hhweight))))
write_csv(mhws_hh, file.path(DIR_OUT, "mhws_household_income.csv"), na = "")
logit(sprintf("mhws_household_income.csv: %d household-rounds; income_status: %s", nrow(mhws_hh), paste(names(table(mhws_hh$income_status)), table(mhws_hh$income_status), sep = " ", collapse = "; ")))

# ---- 7. Assemble, sanity filters, write --------------------------------------
price_long <- bind_rows(jmmi_prices, wfp_prices, mhws_prices) %>%
  mutate(admin1_cmp = cmp_key(admin1_pcode), admin1_cmp_name = sr_name(admin1_cmp)) %>%
  filter(!is.na(price_per_kg), price_per_kg > 0) %>%
  # Outlier screen: a quote is flagged when it lies beyond 0.1x to 10x the median for the same source, item and month, so that
  # price levels are compared within a month and inflation across 2021 to 2026 cannot trigger the flag. Quotes are flagged, not
  # deleted; the analysis reports results with and without the screen. The earlier pooled rule is kept as outlier_pooled.
  group_by(source, item) %>% mutate(.med = median(price_per_kg), outlier_pooled = price_per_kg < .med / 10 | price_per_kg > .med * 10) %>%
  # The month medians exclude the WFP-supplied JMMI rows, so the screen is within one source; this changes the flag of a single
  # supplement quote (excluded from the analysis anyway) and no other flag. The pooled rule is left as it was.
  mutate(.supp = source == "JMMI" & !is.na(jmmi_origin) & jmmi_origin == "wfp_supplement") %>%
  group_by(source, item, month) %>% mutate(.medm = median(price_per_kg[!.supp]), .medm = if_else(is.na(.medm), median(price_per_kg), .medm),
                                           outlier = price_per_kg < .medm / 10 | price_per_kg > .medm * 10) %>% ungroup() %>% select(-.med, -.medm, -.supp)
logit(sprintf("Outliers flagged (beyond 0.1x-10x source-item-month median): %d of %d (pooled rule: %d)", sum(price_long$outlier), nrow(price_long), sum(price_long$outlier_pooled)))
write_csv(price_long, file.path(DIR_OUT, "price_long.csv"))
wages_long <- bind_rows(jmmi_wages %>% select(any_of(c("source","round","month","admin1_pcode","admin1","admin3_pcode","admin3","vendor_id","jmmi_origin","wage_type","wage_mmk"))), mhws_wages) %>%
  mutate(admin1_cmp = cmp_key(admin1_pcode))
write_csv(wages_long, file.path(DIR_OUT, "wages_long.csv"))
logit(sprintf("price_long: %d quotes (JMMI %d, WFP %d, MHWS %d); wages_long: %d", nrow(price_long), sum(price_long$source == "JMMI"), sum(price_long$source == "WFP"), sum(price_long$source == "MHWS"), nrow(wages_long)))

# ---- 8. Parallel-market exchange rate ------------------------------------------------------------------
# Monthly parallel-market buying and selling rates curated by the research team from secondary market sources for the early period
# and from rates published by Spring Development Bank thereafter; mid rate (data/exchange_rate/parallel_rate_monthly_compiled.csv). Months
# without a value take the nearest observed month. Fallback, only if the compiled file is absent: state-media informal quotes and DVB daily
# quotes, interpolated, held flat at 4,300 MMK/USD after June 2024 (flagged ASSUMED). The compiled file is distributed with the repository,
# so the fallback is never used and its input files are not supplied.
DIR_FX <- PATH_FX; dir.create(DIR_FX, recursive = TRUE, showWarnings = FALSE)
compiled <- file.path(DIR_FX, "parallel_rate_monthly_compiled.csv")
all_months <- format(seq(as.Date("2021-01-01"), as.Date("2026-12-01"), by = "month"), "%Y-%m")
if (file.exists(compiled)) {
  cf <- read_csv(compiled, show_col_types = FALSE) %>% transmute(month, rate = as.numeric(rate_mmk_per_usd), source = as.character(source))
  fx <- tibble(month = all_months) %>% left_join(cf, by = "month") %>%
    mutate(idx = row_number(), rate_mmk_per_usd = round(approx(idx[!is.na(rate)], rate[!is.na(rate)], xout = idx, rule = 2)$y),
           note = if_else(!is.na(rate), "observed (compiled series)", "carried from nearest observed month"),
           source = coalesce(source, "nearest observed month")) %>% select(month, rate_mmk_per_usd, source, note)
} else {
  obs <- list()
  pcf <- file.path(DIR_FX, "parallel_rate_point_checks.csv")
  if (file.exists(pcf)) obs$gnlm <- read_csv(pcf, show_col_types = FALSE) %>% filter(rate_type == "informal") %>% mutate(month = substr(as.character(date), 1, 7)) %>%
    group_by(month) %>% summarise(rate = median(rate_mmk_per_usd), .groups = "drop") %>% mutate(source = "state media informal quotes (GNLM/MOI)")
  dvb <- file.path(DIR_FX, "myanmar_currency_api_usd_daily.csv")
  if (file.exists(dvb)) obs$dvb <- read_csv(dvb, show_col_types = FALSE) %>% mutate(month = substr(as.character(date), 1, 7), mid = (usd_buy + usd_sell) / 2) %>%
    group_by(month) %>% summarise(rate = median(mid), .groups = "drop") %>% mutate(source = "DVB daily quotes via myanmar-currency-api")
  observed <- bind_rows(obs) %>% group_by(month) %>% summarise(rate = mean(rate), source = paste(unique(source), collapse = " + "), .groups = "drop")
  anchors <- tibble(month = setdiff(all_months[all_months > max(observed$month)], character(0)), rate = 4300, source = "ASSUMED flat at last observed level (author)")
  pts <- bind_rows(observed, anchors) %>% arrange(month)
  fx <- tibble(month = all_months) %>% left_join(pts, by = "month") %>%
    mutate(idx = row_number(), rate_mmk_per_usd = round(approx(idx[!is.na(rate)], rate[!is.na(rate)], xout = idx, rule = 2)$y),
           note = case_when(!is.na(rate) & grepl("ASSUMED", source) ~ "assumed", !is.na(rate) ~ "observed", TRUE ~ "interpolated between observed months"),
           source = if_else(is.na(source), "interpolation", source)) %>%
    select(month, rate_mmk_per_usd, source, note)
}
write_csv(fx, file.path(DIR_FX, "parallel_rate_monthly.csv"))
logit(sprintf("Exchange rate: %d months; observed %d, carried %d; source: %s", nrow(fx), sum(grepl("observed", fx$note)), sum(grepl("interpolated|carried", fx$note)),
              if (file.exists(compiled)) "monthly parallel-market buying and selling rates curated by the research team from secondary market sources for the early period and from rates published by Spring Development Bank thereafter; mid rate" else "state media + DVB quotes + assumption"))
# MHWS rounds span several months: convert each round at the mean rate over its fielding window, not the label month
mhws_windows <- tribble(~round, ~from, ~to, 1L, "2021-12", "2022-02", 2L, "2022-04", "2022-06", 3L, "2022-07", "2022-08", 4L, "2022-10", "2022-12",
                        5L, "2023-03", "2023-06", 6L, "2023-08", "2023-11", 7L, "2024-04", "2024-06", 8L, "2024-10", "2024-12", 9L, "2025-07", "2025-11")
mhws_fx <- mhws_windows %>% rowwise() %>% mutate(month = mhws_months[[as.character(round)]], fx_window_mean = round(mean(fx$rate_mmk_per_usd[fx$month >= from & fx$month <= to]))) %>% ungroup()
write_csv(mhws_fx, file.path(DIR_FX, "mhws_round_fx.csv"))

# ---- 9. JMMI minimum expenditure basket (MEB): food quantities and published costs ----------------------
# 'Item list and MFS composition': 11 itemised foods, quantity per household per month in kg (palm oil in litres), and the top-up text
# ("Top-up value for unspecified food items: 32.6%"). 'Cost of baskets': JMMI's own food basket cost, itemised and with the top-up,
# national and by state (township rows are not kept).
MEB_ITEMS <- c("rice", "chickpea_split", "onion", "tomato", "banana", "egg", "chicken_meat", "pork_meat", "fish_dried", "fish_paste", "palm_oil")
sheet_like <- function(f, pat) { sh <- excel_sheets(f); sh[grepl(pat, sh, ignore.case = TRUE)][1] }
meb_q <- map_dfr(jmmi_files, function(f) { rm_ <- jmmi_round_month(f)
  x <- as.data.frame(read_excel(f, sheet = sheet_like(f, "^Item list"), col_names = FALSE, .name_repair = "minimal"))[, 1:5]
  names(x) <- c("item", "label", "mmr_unit", "basket_unit", "quantity"); top <- grep("Top-up value for unspecified food", x$item, value = TRUE)[1]
  x %>% filter(item %in% MEB_ITEMS) %>% transmute(round = rm_$round, month = rm_$month, item, label, mmr_unit, basket_unit, quantity = as.numeric(quantity), topup_text = top) })
write_csv(meb_q, file.path(DIR_OUT, "meb_food_basket.csv"))
meb_pub <- map_dfr(jmmi_files, function(f) { rm_ <- jmmi_round_month(f)
  x <- as.data.frame(read_excel(f, sheet = sheet_like(f, "^Cost of"), col_names = FALSE, .name_repair = "minimal"))
  x <- x[x[[1]] %in% c("Admin1", "State/Region", "National"), c(1, 2, 3, 6, 7)]; names(x) <- c("level", "admin1_pcode", "admin1_label", "cost_itemised_mmk", "cost_with_topup_mmk")
  x %>% mutate(round = rm_$round, month = rm_$month, level = if_else(level == "State/Region", "Admin1", level),   # rounds 1 to 7 label state rows "State/Region"
               across(c(cost_itemised_mmk, cost_with_topup_mmk), ~ suppressWarnings(as.numeric(.x))), admin1_pcode = if_else(level == "National", NA_character_, admin1_pcode)) %>%
    filter(!is.na(cost_itemised_mmk)) %>% select(round, month, level, admin1_pcode, admin1_label, cost_itemised_mmk, cost_with_topup_mmk) })
write_csv(meb_pub, file.path(DIR_OUT, "meb_published_costs.csv"), na = "")
logit(sprintf("MEB: quantities for %d rounds (identical across rounds: %s); top-up text: %s; published costs %d rows (national %d)", n_distinct(meb_q$round),
              all(meb_q %>% group_by(item) %>% summarise(k = n_distinct(round(quantity, 6))) %>% pull(k) == 1), paste(unique(meb_q$topup_text), collapse = " / "), nrow(meb_pub), sum(meb_pub$level == "National")))

# ---- 10. Conflict exposure from ACLED (earlier project version; off by default) -------------------------
# Input: data/raw/ACLED/*.csv (event-level export, Jan 2021 onward, with coordinates). Events are assigned to MIMU townships by
# point-in-polygon (coastal/offshore points to the nearest township). Writes conflict_township_month.csv and conflict_state_month.csv.
# Not used by this study (02_harmonise_conflict_economy.R builds the conflict data); kept switched off with RUN_ACLED <- FALSE.
acled_files <- list.files(PATH_ACLED, pattern = "\\.csv$", full.names = TRUE)
if (RUN_ACLED && length(acled_files)) {
  suppressPackageStartupMessages(library(sf))
  ac <- read_csv(acled_files[1], show_col_types = FALSE, col_select = c(event_id_cnty, event_date, event_type, sub_event_type, disorder_type, civilian_targeting, admin1, admin3, latitude, longitude, geo_precision, fatalities)) %>%
    mutate(event_date = as.Date(event_date), month = format(event_date, "%Y-%m")) %>% filter(!is.na(latitude), !is.na(longitude))
  tsp <- st_read(file.path(PATH_MIMU_TSP, "mmr_polbnda_adm3_250k_mimu_1.shp"), quiet = TRUE) %>% st_make_valid() %>% select(TS_PCODE, TS, ST_PCODE)
  pts <- st_as_sf(ac, coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
  j <- st_join(pts, tsp, join = st_within, left = TRUE)
  miss <- is.na(j$TS_PCODE)
  if (any(miss)) { nn <- st_nearest_feature(pts[miss, ], tsp); j$TS_PCODE[miss] <- tsp$TS_PCODE[nn]; j$TS[miss] <- tsp$TS[nn] }
  ev <- st_drop_geometry(j) %>% mutate(admin1_cmp = cmp_key(substr(TS_PCODE, 1, 6)),
    violence = disorder_type %in% c("Political violence", "Political violence; Demonstrations"),
    battles = event_type == "Battles", explosions = event_type == "Explosions/Remote violence", vac = event_type == "Violence against civilians",
    protests = event_type %in% c("Protests", "Riots"), strategic = event_type == "Strategic developments", civ = !is.na(civilian_targeting),
    airstrike = sub_event_type == "Air/drone strike")
  agg <- function(g) g %>% summarise(events_all = n(), events_violence = sum(violence), battles = sum(battles), explosions = sum(explosions), airstrikes = sum(airstrike),
    violence_against_civilians = sum(vac), civilian_targeting_events = sum(civ), protests = sum(protests), strategic_developments = sum(strategic),
    fatalities = sum(fatalities, na.rm = TRUE), .groups = "drop")
  conflict_tsp <- ev %>% group_by(TS_PCODE, TS, admin1_cmp, month) %>% agg()
  conflict_state <- ev %>% group_by(admin1_cmp, month) %>% agg()
  write_csv(conflict_tsp, file.path(DIR_OUT, "conflict_township_month.csv")); write_csv(conflict_state, file.path(DIR_OUT, "conflict_state_month.csv"))
  logit(sprintf("ACLED: %d events %s to %s; %d matched by point-in-polygon, %d assigned to nearest township; %d townships; %d fatalities",
                nrow(ev), min(ev$month), max(ev$month), sum(!miss), sum(miss), n_distinct(ev$TS_PCODE), sum(ev$fatalities, na.rm = TRUE)))
} else logit("ACLED conflict exposure not built (RUN_ACLED is FALSE; not used by this study)")

logit(sprintf("01_harmonise_prices.R finished in %.1f minutes", as.numeric(difftime(Sys.time(), t_start, units = "mins"))))
writeLines(LOG, file.path(DIR_OUT, "build_log.txt"))
