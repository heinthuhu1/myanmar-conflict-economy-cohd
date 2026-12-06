# =============================================================================
# 02_harmonise_conflict_economy.R
# "How healthy diet affordability followed Myanmar's conflict economy": DATA PREPARATION (step 2 of 3)
#
# Purpose   Prepares every derived input that the analysis script (03_conflict_economy_analysis.R) needs and that is not itself an
#           estimate: WFP quotes from July 2020 (and all years), ACLED political violence placed in townships and states, the monthly
#           official and parallel exchange rates, household needs and the non-food line, household income by source, seven-day food
#           spending, state populations and the WFP market-to-township key. Nothing here is estimated or tested.
# Run       From the repository root, after 01_harmonise_prices.R:  Rscript code/02_harmonise_conflict_economy.R
# Inputs    (read only; paths in code/paths.R) data/derived/core/ (written by 01_harmonise_prices.R: price_long.csv, food_item_info.csv,
#           mhws_household_income.csv); data/raw/{WFP, ACLED, MHWS, MIMU_boundaries, FAOSTAT, World_Bank, MLCS_2017}; data/exchange_rate/.
#           Optional: data/reference_checks/cohd_state_month.csv (check 2 only; see code/paths.R).
# Outputs   data/derived/conflict_economy/: *.rds (read by script 03; exact binary values) with a .csv twin of each table
#           for inspection, and build_log.txt.
# Runtime   About 10 seconds (Apple-silicon Mac, R 4.6.0).
# Terms     "Frozen" refers to the core costing pipeline, whose definitions are reused here without change: its harmonisation step is
#           01_harmonise_prices.R in this repository, and its analysis step (02_cohd_analysis.R, cited by line number below) is a
#           companion script that is not part of this repository. Module labels S0-S7 and E0-E5 name the analysis modules from which
#           each block was merged; they are kept so that each block can be traced.
# Stops if  (1) the rebuilt WFP quotes from January 2021 differ from the price_long rows written by 01_harmonise_prices.R (count, price
#           or outlier flag by month and item); (2) only when the optional reference file is present: the 2021-2026 WFP state-month
#           five-group costs rebuilt from them differ from the reference series; (3) the WFP all-year and from-July-2020 quote files
#           disagree on the months they share; (4) income by source does not add up to the activity income in mhws_household_income.csv,
#           or activity income plus remittances does not reproduce its total income.
# =============================================================================
T0 <- Sys.time()
if (!file.exists(file.path("code", "paths.R"))) stop("Run this script from the repository root:  Rscript code/02_harmonise_conflict_economy.R")
source(file.path("code", "paths.R"))
if (!dir.exists(PATH_DERIVED_CORE)) stop("Run code/01_harmonise_prices.R first (", PATH_DERIVED_CORE, " not found).")
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(purrr); library(readr); library(tibble); library(lubridate); library(data.table); library(haven); library(sf) })
between <- dplyr::between; first <- dplyr::first; last <- dplyr::last
FDB <- PATH_DERIVED_CORE                                  # built data from 01_harmonise_prices.R
ODB <- PATH_DERIVED_CE; dir.create(ODB, recursive = TRUE, showWarnings = FALSE)
LOG <- character(0); say <- function(...) { m <- sprintf(...); cat(m, "\n"); LOG <<- c(LOG, m) }
save_out <- function(x, name) { saveRDS(x, file.path(ODB, paste0(name, ".rds"))); fwrite(as.data.table(x), file.path(ODB, paste0(name, ".csv"))); invisible(x) }
months_seq <- function(a, b) format(seq(as.Date(paste0(a, "-01")), as.Date(paste0(b, "-01")), by = "month"), "%Y-%m")
say("02_harmonise_conflict_economy.R started %s", format(T0))

# ---- 1. Frozen built inputs -----------------------------------------------------------------------------------------------------
# Read as written by 01_harmonise_prices.R. The main price set and state names follow
# 02_cohd_analysis.R lines 57-64 and 90 (JMMI rows supplied by WFP excluded; quotes failing the within source x item x month screen excluded).
price_raw <- read_csv(file.path(FDB, "price_long.csv"), show_col_types = FALSE, guess_max = 2e5)
fii_all <- read_csv(file.path(FDB, "food_item_info.csv"), show_col_types = FALSE); fii <- fii_all %>% filter(hdb_group != "Exclude")
is_supp <- function(d) d$source == "JMMI" & !is.na(d$jmmi_origin) & d$jmmi_origin == "wfp_supplement"
prices <- price_raw %>% filter(!outlier, !is_supp(.)) %>% inner_join(fii %>% select(item, hdb_group, kcal_per_kg_ap), by = "item")
state_names <- prices %>% filter(!is.na(admin1_cmp_name)) %>% distinct(admin1_cmp, admin1_cmp_name) %>% deframe()
hh_raw <- read_csv(file.path(FDB, "mhws_household_income.csv"), show_col_types = FALSE,
                   col_types = cols(hhid = col_character(), comp_src = col_character(), urban_rural = col_character(), .default = col_guess()))
MHWS_W <- read_csv(file.path(PATH_FX, "mhws_round_fx.csv"), show_col_types = FALSE) %>% select(round, from, to, month)

# ---- 2. Diet-costing functions, needed here only for check (2) ------------------------------------------------------------------
# Copied verbatim from the companion 02_cohd_analysis.R lines 49-52 (HDB standard) and 98-127 (aggregate_prices(),
# compute_cohd()). Script 03 carries its own copy of the same lines.
HDB <- tribble(~hdb_group, ~n_req, ~kcal,
  "Starchy staples", 2, 1160, "Vegetables", 3, 110, "Fruits", 2, 160,
  "Animal source foods", 2, 300, "Legumes nuts and seeds", 1, 300, "Oils and fats", 1, 300)
MIN_QUOTES_STATE <- 3
STAPLE_RULE <- "rice_only"; RICE_ITEMS <- c("rice", "rice_short")
aggregate_prices <- function(df, geo_col, min_n, staple_rule = STAPLE_RULE, collapse_rice = TRUE, count = "quotes") {
  a <- df %>% filter(!is.na(.data[[geo_col]])) %>%
    group_by(source, geo = .data[[geo_col]], month, item, hdb_group, kcal_per_kg_ap) %>%
    summarise(price_per_kg = median(price_per_kg), n_quotes = n(), n_vendors = n_distinct(vendor_id), .groups = "drop") %>%
    filter(if (count == "vendors") n_vendors >= min_n else n_quotes >= min_n) %>% select(-n_vendors) %>% mutate(cost_per_kcal = price_per_kg / kcal_per_kg_ap)
  if (collapse_rice) a <- a %>% mutate(.food = if_else(item %in% RICE_ITEMS, "rice", item)) %>% group_by(source, geo, month, .food) %>%
      slice_min(cost_per_kcal, n = 1, with_ties = FALSE) %>% ungroup() %>% select(-.food)
  if (staple_rule == "rice_only") a <- a %>% filter(!(hdb_group == "Starchy staples" & !item %in% RICE_ITEMS))
  a
}
compute_cohd <- function(agg) {
  sel <- agg %>% inner_join(HDB, by = "hdb_group") %>%
    group_by(source, geo, month, hdb_group) %>% arrange(cost_per_kcal, .by_group = TRUE) %>%
    mutate(n_avail = n(), n_use = pmin(n_req, n_avail), rank = row_number(), short = n_avail < n_req,
           kcal_item = kcal / n_use, cost_per_day = cost_per_kcal * kcal_item) %>%
    filter(rank <= n_use) %>% ungroup()
  groups <- sel %>% group_by(source, geo, month, hdb_group, short) %>% summarise(cost = sum(cost_per_day), n_avail = first(n_avail), .groups = "drop")
  baskets <- groups %>% group_by(source, geo, month) %>%
    summarise(n_groups_present = n(), partial_cost_mmk = sum(cost),
              cohd_mmk = if_else(n_groups_present == nrow(HDB), sum(cost), NA_real_),
              groups_short = paste(hdb_group[short], collapse = "|"),
              groups_missing = paste(setdiff(HDB$hdb_group, hdb_group), collapse = "|"), .groups = "drop")
  wide <- groups %>% select(source, geo, month, hdb_group, cost) %>% pivot_wider(names_from = hdb_group, values_from = cost, names_prefix = "cost_")
  navail <- groups %>% select(source, geo, month, hdb_group, n_avail) %>% pivot_wider(names_from = hdb_group, values_from = n_avail, names_prefix = "n_", values_fill = 0)
  list(baskets = baskets %>% left_join(wide, by = c("source", "geo", "month")) %>% left_join(navail, by = c("source", "geo", "month")), selected = sel)
}

# ---- 3. WFP quotes ----------------------------------------------------------------------------------------------------------------
# Same rules as the frozen pipeline (01_harmonise_prices.R section 5 and 7): retail quotes; commodity map; kilograms per unit (KG 1; L 0.92;
# 10 pcs 10 x 0.05 kg; 1.6 KG = 1 viss = 1.63293 kg); vendor (market) id = market_id|market; quotes outside 0.1-10 times the median of the
# same item and month excluded. Only the start date differs (July 2020, seven months before the takeover).
# (a) From July 2020, with the frozen state keys (admin1 -> admin1_cmp) and the HDB group of each food (module S0, kept in the raw
#     file's row order, which the vendor bootstrap's cell numbering depends on).
wfp_map <- c("Rice (low quality)" = "rice", "Pulses" = "pulses", "Oil (palm)" = "palm_oil", "Onions (local)" = "onion",
             "Tomatoes (local)" = "tomato", "Eggs (local)" = "egg", "Salt" = "salt")
st_key <- price_raw %>% filter(source == "WFP") %>% distinct(admin1, admin1_cmp, admin1_cmp_name)
wfp_raw <- read_csv(file.path(PATH_WFP, "wfp_food_prices_mmr.csv"), show_col_types = FALSE) %>% filter(!startsWith(as.character(date), "#"))   # drop the HXL hashtag row if present
w <- wfp_raw %>%
  mutate(date = as.Date(date), price = as.numeric(price), latitude = as.numeric(latitude), longitude = as.numeric(longitude)) %>%
  filter(date >= as.Date("2020-07-01"), pricetype == "Retail") %>%
  mutate(item = unname(wfp_map[commodity]),
         kg_per_unit = case_when(unit == "KG" ~ 1, unit == "L" ~ 0.92, unit == "10 pcs" ~ 10 * 0.05, unit == "1.6 KG" ~ 1.63293, TRUE ~ NA_real_)) %>%
  filter(!is.na(item), !is.na(kg_per_unit)) %>%
  transmute(source = "WFP", month = format(date, "%Y-%m"), admin1, market_id, market, latitude, longitude, vendor_id = paste(market_id, market, sep = "|"),
            item, price_per_kg = price / kg_per_unit) %>% filter(!is.na(price_per_kg), price_per_kg > 0) %>%
  left_join(st_key, by = "admin1") %>%
  group_by(item, month) %>% mutate(outlier = price_per_kg < median(price_per_kg) / 10 | price_per_kg > median(price_per_kg) * 10) %>% ungroup()
stopifnot(!anyNA(w$admin1_cmp))
# Check (1): from January 2021 the rebuilt quotes are the price_long WFP rows from 01_harmonise_prices.R (same counts by month, item and
# outlier flag)
chk1 <- price_raw %>% filter(source == "WFP") %>% count(month, item, outlier, name = "n_frozen") %>%
  full_join(w %>% filter(month >= "2021-01") %>% count(month, item, outlier, name = "n_new"), by = c("month", "item", "outlier"))
if (anyNA(chk1$n_frozen) || anyNA(chk1$n_new) || any(chk1$n_frozen != chk1$n_new)) stop("WFP quotes from January 2021 do not reproduce the frozen price_long rows.")
chk1p <- price_raw %>% filter(source == "WFP", !outlier) %>% group_by(month, item) %>% summarise(s_frozen = sum(price_per_kg), .groups = "drop") %>%
  inner_join(w %>% filter(month >= "2021-01", !outlier) %>% group_by(month, item) %>% summarise(s_new = sum(price_per_kg), .groups = "drop"), by = c("month", "item"))
if (max(abs(chk1p$s_new / chk1p$s_frozen - 1)) > 1e-9) stop("WFP prices from January 2021 differ from the frozen price_long values.")
say("Check 1 passed: WFP quotes from January 2021 match the frozen price_long rows (%d month x item x flag cells).", nrow(chk1))
WQ <- w %>% filter(!outlier) %>% inner_join(fii %>% select(item, hdb_group, kcal_per_kg_ap), by = "item")
# Check (2), optional: the 2021-2026 state-month five-group cost rebuilt from WQ equals the reference series of the companion costing
# pipeline (cohd_state_month.csv, written to 6 decimal places), with the same complete state-months. Skipped when the file is absent.
f_chk2 <- file.path(PATH_REFCHECK, "cohd_state_month.csv")
if (file.exists(f_chk2)) {
  st_new <- compute_cohd(aggregate_prices(WQ, "admin1_cmp", MIN_QUOTES_STATE))$baskets %>% filter(month >= "2021-01") %>%
    transmute(geo, month, p5_new = if_else(n_groups_present == 5, partial_cost_mmk, NA_real_))
  st_frz <- read_csv(f_chk2, show_col_types = FALSE) %>% filter(source == "WFP") %>%
    transmute(geo, month, p5_frz = if_else(n_groups_present == 5, partial_cost_mmk, NA_real_))
  chk2 <- full_join(st_new, st_frz, by = c("geo", "month"))
  if (nrow(chk2) != nrow(st_frz) || any(is.na(chk2$p5_new) != is.na(chk2$p5_frz)) || max(abs(chk2$p5_new - chk2$p5_frz), na.rm = TRUE) > 1e-5)
    stop("The 2021-2026 WFP state-month five-group costs do not reproduce the frozen series.")
  say("Check 2 passed: %d WFP state-months from January 2021 (%d complete) reproduce the frozen five-group cost (max abs diff %.1e kyat).",
      nrow(chk2), sum(!is.na(chk2$p5_new)), max(abs(chk2$p5_new - chk2$p5_frz), na.rm = TRUE))
} else say("Check 2 skipped: %s not found (optional reference series; see code/paths.R).", f_chk2)
save_out(WQ, "wfp_quotes_from2020")
say("WFP quotes from July 2020 after the screen: %d (%d markets, %d months)", nrow(WQ), n_distinct(WQ$vendor_id), n_distinct(WQ$month))
# (b) All years, the same rules, states mapped from the WFP admin1 names (module E0); used for the item price
#     indices behind the two-rate pass-through model, whose market effects are estimated on every year of data.
code_of <- setNames(names(state_names), state_names)
wfp_geo <- c("Bago (East)" = "MMR007_008", "Shan (East)" = "MMR016", "Shan (North)" = "MMR015", "Shan (South)" = "MMR014", code_of)
WFPI <- wfp_raw %>% mutate(date = as.Date(date), price = as.numeric(price), month = format(date, "%Y-%m")) %>%
  filter(pricetype == "Retail", commodity %in% names(wfp_map)) %>%
  mutate(item = unname(wfp_map[commodity]), kg = case_when(unit == "KG" ~ 1, unit == "L" ~ 0.92, unit == "10 pcs" ~ 0.5, unit == "1.6 KG" ~ 1.63293, TRUE ~ NA_real_),
         geo = unname(wfp_geo[admin1]), price_per_kg = price / kg, market = paste(market_id, market, sep = "|")) %>%
  filter(!is.na(kg), !is.na(price_per_kg), price_per_kg > 0) %>%
  group_by(item, month) %>% mutate(.m = median(price_per_kg)) %>% ungroup() %>% filter(price_per_kg >= .m / 10, price_per_kg <= .m * 10) %>%
  select(month, market, market_id, geo, admin1, item, price_per_kg, latitude, longitude)
# Check (3): on the months they share, the all-year file holds exactly the quotes of the July-2020 file
a3 <- WFPI %>% filter(month >= "2020-07") %>% count(month, item, name = "n_all") %>% full_join(w %>% filter(!outlier) %>% count(month, item, name = "n_2020"), by = c("month", "item"))
if (anyNA(a3) || any(a3$n_all != a3$n_2020)) stop("The all-year WFP file and the July-2020 WFP file disagree on shared months.")
save_out(WFPI, "wfp_item_quotes_all_years")
say("Check 3 passed. WFP retail quotes, all years, after the screen: %d (%s to %s)", nrow(WFPI), min(WFPI$month), max(WFPI$month))

# ---- 4. ACLED political violence --------------------------------------------------------------------------------------------------
# Political violence = Battles + Explosions/Remote violence + Violence against civilians (ACLED event types).
# (a) Township-month panel (module S0): event points joined to MIMU v9.4 township polygons, nearest polygon for the few
#     points that fall just outside (coast); state = township pcode prefix, Bago East and West pooled. Months January 2020 to September 2026.
sf_use_s2(FALSE)
acl_file <- list.files(PATH_ACLED, full.names = TRUE)[1]
a <- fread(acl_file, select = c("event_date", "event_type", "sub_event_type", "latitude", "longitude", "fatalities", "geo_precision"))
a <- a[event_type %in% c("Battles", "Explosions/Remote violence", "Violence against civilians")]
a[, month := substr(as.character(event_date), 1, 7)][, air := as.integer(sub_event_type == "Air/drone strike")]
g <- st_transform(st_read(file.path(PATH_MIMU_TSP, "mmr_polbnda_adm3_250k_mimu_1.shp"), quiet = TRUE)[, c("TS_PCODE", "ST_PCODE")], 4326)
p <- st_as_sf(as.data.frame(a), coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)
idx <- st_intersects(p, g); i1 <- vapply(idx, function(z) if (length(z)) z[1] else NA_integer_, 1L)
miss <- which(is.na(i1)); if (length(miss)) i1[miss] <- st_nearest_feature(p[miss, ], g)
a[, TS_PCODE := g$TS_PCODE[i1]][, state := substr(TS_PCODE, 1, 6)][state %in% c("MMR007", "MMR008"), state := "MMR007_008"]
tsp <- a[, .(events = .N, fatalities = sum(fatalities), air = sum(air)), by = .(TS_PCODE, state, month)]
TS <- CJ(TS_PCODE = g$TS_PCODE, month = months_seq("2020-01", "2026-09"))[, state := substr(TS_PCODE, 1, 6)][state %in% c("MMR007", "MMR008"), state := "MMR007_008"]
TS <- merge(TS, tsp[, -"state"], by = c("TS_PCODE", "month"), all.x = TRUE)
for (v in c("events", "fatalities", "air")) set(TS, which(is.na(TS[[v]])), v, 0)
save_out(TS, "acled_township_month")
save_out(data.table(file = basename(acl_file), events = nrow(a), placed_by_nearest_township = length(miss), first_event = min(as.character(a$event_date)), last_event = max(as.character(a$event_date))), "acled_summary")
say("ACLED political-violence events: %d (%d placed in the nearest township), %s to %s", nrow(a), length(miss), min(as.character(a$event_date)), max(as.character(a$event_date)))
# (b) State-month counts from ACLED's own admin1 field (module E0), used for the state violence terciles and the aid-benchmark exposure.
#     The two state assignments are kept separate because the estimates of each set of modules rest on their own.
acled_e <- read_csv(acl_file, show_col_types = FALSE, col_select = c(event_date, event_type, sub_event_type, disorder_type, admin1, admin3, fatalities, latitude, longitude)) %>%
  filter(event_type %in% c("Battles", "Explosions/Remote violence", "Violence against civilians")) %>%
  mutate(date = as.Date(event_date), month = format(date, "%Y-%m"),
         geo = case_when(admin1 %in% c("Bago-East", "Bago-West") ~ "MMR007_008", admin1 == "Shan-North" ~ "MMR015", admin1 == "Shan-South" ~ "MMR014",
                         admin1 == "Shan-East" ~ "MMR016", TRUE ~ unname(code_of[admin1]))) %>% filter(!is.na(geo))
save_out(acled_e %>% count(geo, month, name = "events"), "acled_state_month_admin1")
# (c) WFP market -> township (point in MIMU v9.4 township polygon, nearest polygon as fallback; module S3 key)
m <- unique(as.data.table(WQ)[, .(vendor_id, latitude, longitude)])[!is.na(latitude)]
pm <- st_as_sf(as.data.frame(m), coords = c("longitude", "latitude"), crs = 4326)
j1 <- vapply(st_intersects(pm, g), function(z) if (length(z)) z[1] else NA_integer_, 1L); mm <- which(is.na(j1)); if (length(mm)) j1[mm] <- st_nearest_feature(pm[mm, ], g)
save_out(data.table(vendor_id = m$vendor_id, TS_PCODE = g$TS_PCODE[j1]), "wfp_market_township")
say("WFP markets placed in townships: %d (%d by nearest polygon)", nrow(m), length(mm))
# (d) Spatial exposure, for the robustness check that violence may act through supply routes rather than in the township itself.
#     Two constructions, both monthly from January 2020:
#     - township neighbours: MIMU v9.4 townships that share a boundary or a corner with the township (queen contiguity), as an edge list;
#       script 02 sums neighbours' events by month.
#     - distance rings around each WFP market: political-violence events within 0-25, 25-50 and 50-100 km of the market's coordinates
#       (great-circle distance, Earth radius 6,371 km), counted by month. The 0-25 km ring overlaps the market's own township.
nb <- st_touches(g)
NB <- data.table(TS_PCODE = rep(g$TS_PCODE, lengths(nb)), NB_PCODE = g$TS_PCODE[unlist(nb)])[TS_PCODE != NB_PCODE]
NB <- unique(NB)
save_out(NB, "township_neighbours")
say("Township neighbours (queen contiguity): %d townships, %d neighbour pairs, median %d neighbours", uniqueN(NB$TS_PCODE), nrow(NB), as.integer(median(NB[, .N, by = TS_PCODE]$N)))
hav <- function(lat1, lon1, lat2, lon2) { r <- pi / 180; dlat <- (lat2 - lat1) * r; dlon <- (lon2 - lon1) * r
  h <- sin(dlat / 2)^2 + cos(lat1 * r) * cos(lat2 * r) * sin(dlon / 2)^2; 2 * 6371 * asin(pmin(1, sqrt(h))) }
ev_pts <- a[!is.na(latitude) & !is.na(longitude) & month >= "2020-01", .(month, latitude, longitude)]
RING <- rbindlist(lapply(seq_len(nrow(m)), function(i) {
  e <- ev_pts[, .(month, km = hav(m$latitude[i], m$longitude[i], latitude, longitude))][km <= 100]
  e[, .(r0_25 = sum(km <= 25), r25_50 = sum(km > 25 & km <= 50), r50_100 = sum(km > 50)), by = month][, vendor_id := m$vendor_id[i]]
}))
RING <- merge(CJ(vendor_id = m$vendor_id, month = months_seq("2020-01", "2026-09")), RING, by = c("vendor_id", "month"), all.x = TRUE)
for (v in c("r0_25", "r25_50", "r50_100")) set(RING, which(is.na(RING[[v]])), v, 0L)
save_out(RING, "acled_market_rings_month")
say("Distance rings around %d WFP markets: %d market-months; events per market-month within 0-25 km, mean %.2f", uniqueN(RING$vendor_id), nrow(RING), mean(RING$r0_25))

# ---- 5. State populations ---------------------------------------------------------------------------------------------------------
# No township population is on disk. State populations are built from the MHWS person weights (ppweight), which are calibrated to the
# population of each state and region: pop_mean_rounds = mean over rounds of the summed weights (modules S; rates per 100,000 people in
# the conflict, monitoring and Rakhine designs); pop_share_x_total = mean over rounds of the state's share times the mean national total
# (modules E; violence terciles and the aid benchmark).
pop_s <- hh_raw %>% filter(!is.na(admin1_cmp)) %>% group_by(round, state = admin1_cmp) %>% summarise(pop = sum(ppweight), .groups = "drop") %>% group_by(state) %>% summarise(pop_mean_rounds = mean(pop), .groups = "drop")
pop_e <- hh_raw %>% filter(!is.na(admin1_cmp)) %>% group_by(round, geo = admin1_cmp) %>% summarise(pop = sum(ppweight), .groups = "drop") %>%
  group_by(round) %>% mutate(tot = sum(pop), share = pop / tot) %>% ungroup() %>% group_by(geo) %>% summarise(share = mean(share), .groups = "drop") %>%
  mutate(pop = share * mean(hh_raw %>% group_by(round) %>% summarise(t = sum(ppweight)) %>% pull(t)))
save_out(pop_s %>% inner_join(pop_e %>% transmute(state = geo, share_mean_rounds = share, pop_share_x_total = pop), by = "state"), "state_population")

# ---- 6. Exchange rates --------------------------------------------------------------------------------------------------------------
# official = Central Bank reference rate as carried in the World Bank real-time price series (column exchange_rate_unofficial, monthly mean);
# parallel = parallel-market mid rate compiled by the research team (secondary market sources, then Spring Development Bank publications),
# from February 2021, with buying and selling legs; premium = parallel / official - 1; spliced = official to January 2021, parallel after.
# fx_index = the rate used for the WFP indices and dollar costs from July 2020: the frozen monthly parallel series (parallel_rate_monthly.csv,
# which carries the February 2021 value back to January 2021) and the official rate for July-December 2020 (flag "CBM 2020").
off <- read_csv(file.path(PATH_WB_FX, "real-time-currency-prices-for-myanmar.csv"), show_col_types = FALSE, guess_max = 1e5, col_select = c(DATES, exchange_rate_unofficial)) %>%
  filter(!is.na(exchange_rate_unofficial)) %>% mutate(month = substr(as.character(DATES), 1, 7)) %>% group_by(month) %>%
  summarise(official = mean(exchange_rate_unofficial), official_sd_markets = sd(exchange_rate_unofficial), .groups = "drop")
par_ <- read_csv(file.path(PATH_FX, "parallel_rate_monthly_compiled.csv"), show_col_types = FALSE) %>% transmute(month, parallel = as.numeric(rate_mmk_per_usd), par_buy = as.numeric(buy), par_sell = as.numeric(sell))
fx_frozen <- read_csv(file.path(PATH_FX, "parallel_rate_monthly.csv"), show_col_types = FALSE) %>% transmute(month, parallel_frozen = as.numeric(rate_mmk_per_usd))
FXM <- full_join(off, par_, by = "month") %>% arrange(month) %>%
  mutate(premium = parallel / official - 1, spliced = if_else(month <= "2021-01", official, parallel), spliced_src = if_else(month <= "2021-01", "official", "parallel")) %>%
  full_join(fx_frozen, by = "month") %>% arrange(month) %>%
  mutate(fx_index = if_else(month >= "2020-07", coalesce(parallel_frozen, official), NA_real_),
         fx_flag = case_when(month < "2020-07" ~ NA_character_, is.na(parallel_frozen) ~ "CBM 2020", TRUE ~ "parallel"))
save_out(FXM, "exchange_rates_monthly")
say("Exchange rates: official %s to %s; parallel %s to %s", min(off$month), max(off$month), min(par_$month), max(par_$month))

# ---- 7. Household needs and the non-food line ---------------------------------------------------------------------------------------
# Copied verbatim from the companion 02_cohd_analysis.R lines 699-743 (section 15; output writers removed) together with the
# lines they need (70-77: FAOSTAT CPI and the frozen parallel rate). Needs in HDB energy equivalents (members' energy requirements, MPLCS
# 2017 Table A2.4) / 2,330; MLCS 2017 adult equivalents for non-food needs; composition observed, carried within household, or imputed from
# the state x size x urban cell. The 2017 MLCS non-food poverty line (553 kyat per adult equivalent per day) is inflated by the FAOSTAT CPI
# to each round's fielding window.
mon <- function(m) as.Date(paste0(m, "-01"))
cpi_raw <- read_csv(file.path(PATH_FAOSTAT, "mmr_faostat_consumer_price_indices.csv"), show_col_types = FALSE) %>% slice(-1) %>%
  mutate(month = substr(as.character(StartDate), 1, 7), Value = as.numeric(Value))
fx <- read_csv(file.path(PATH_FX, "parallel_rate_monthly.csv"), show_col_types = FALSE) %>% transmute(month, fx = as.numeric(rate_mmk_per_usd))
HDB_KCAL <- 2330; MLCS_REF <- 2400
ae_age <- function(a) case_when(is.na(a) ~ NA_real_, a < 1 ~ 0.55, a <= 3 ~ 0.67, a <= 6 ~ 0.79, a <= 9 ~ 0.83, a <= 12 ~ 0.97, a <= 15 ~ 1.04, a <= 19 ~ 1.10, TRUE ~ 1.00)
kcal_age <- function(a, male) case_when(is.na(a) ~ NA_real_, a < 1 ~ 850, a <= 3 ~ 1260, a <= 6 ~ 1670, a <= 9 ~ 1800,
                                        a <= 12 ~ ifelse(is.na(male), 2300, ifelse(male, 2400, 2200)), a <= 15 ~ ifelse(is.na(male), 2500, ifelse(male, 2600, 2400)),
                                        a <= 19 ~ ifelse(is.na(male), 2750, ifelse(male, 3000, 2500)), TRUE ~ ifelse(is.na(male), 2400, ifelse(male, 2800, 2000)))
BAND <- tribble(~band, ~ages, ~male, "n_c0_4", 0:4, NA, "n_c5_14", 5:14, NA, "n_c5_11", 5:11, NA, "n_c12_14", 12:14, NA,
  "n_f15_64", 15:64, FALSE, "n_m15_64", 15:64, TRUE, "n_f65p", 65:79, FALSE, "n_m65p", 65:79, TRUE) %>%
  mutate(ae = map_dbl(ages, ~ mean(ae_age(.x))), kcal = map2_dbl(ages, male, ~ mean(kcal_age(.x, .y))))
R4B <- tibble(col = c("r4_lt1", "r4_1_3", "r4_4_6", "r4_7_9", as.vector(outer(c("r4_10_12", "r4_13_15", "r4_16_19", "r4_20p"), c("m", "f", "u"), paste, sep = "_")))) %>%
  mutate(age = c(0, 2, 5, 8, rep(c(11, 14, 18, 30), 3)), male = c(rep(NA, 4), rep(TRUE, 4), rep(FALSE, 4), rep(NA, 4)), ae = ae_age(age), kcal = kcal_age(age, male))
hh <- hh_raw
bandsum <- function(tab, val) Reduce(`+`, lapply(seq_len(nrow(tab)), function(i) coalesce(hh[[tab$band[i]]], 0) * tab[[val]][i]))
hh$comp_n <- rowSums(as.matrix(hh[, BAND$band]), na.rm = TRUE)
hh$ae_obs <- bandsum(BAND, "ae"); hh$kcal_obs <- bandsum(BAND, "kcal")
hh$comp_ok <- hh$comp_src %in% c("bands", "preloaded") & !is.na(hh$n_c0_4) & hh$comp_n == hh$hhsize & hh$hhsize > 0
i4 <- which(hh$round == 4)
r4ae <- Reduce(`+`, lapply(seq_len(nrow(R4B)), function(i) hh[[R4B$col[i]]][i4] * R4B$ae[i])); r4kc <- Reduce(`+`, lapply(seq_len(nrow(R4B)), function(i) hh[[R4B$col[i]]][i4] * R4B$kcal[i]))
r4ok <- hh$r4_members_listed[i4] == hh$hhsize[i4] & hh$hhsize[i4] > 0
hh$ae_obs[i4] <- r4ae; hh$kcal_obs[i4] <- r4kc; hh$comp_ok[i4] <- r4ok; hh$comp_src[i4] <- ifelse(r4ok, "roster", NA)
hh <- hh %>% mutate(ae_ratio_obs = if_else(comp_ok, ae_obs / hhsize, NA_real_), e_ratio_obs = if_else(comp_ok, kcal_obs / HDB_KCAL / hhsize, NA_real_))
obs <- hh %>% filter(comp_ok) %>% select(hhid, round_src = round, ae_ratio_src = ae_ratio_obs, e_ratio_src = e_ratio_obs)
carry <- hh %>% filter(!comp_ok) %>% select(round, hhid) %>% inner_join(obs, by = "hhid", relationship = "many-to-many") %>%
  mutate(dist = abs(round - round_src)) %>% group_by(round, hhid) %>% arrange(dist, desc(round_src), .by_group = TRUE) %>% slice(1) %>% ungroup() %>%
  select(round, hhid, ae_ratio_carry = ae_ratio_src, e_ratio_carry = e_ratio_src)
hh <- hh %>% left_join(carry, by = c("round", "hhid")) %>% mutate(size_cl = pmin(hhsize, 6))
cellm <- hh %>% filter(comp_ok) %>% group_by(admin1_cmp, size_cl, urban_rural) %>% summarise(ae_ratio_cell = weighted.mean(ae_ratio_obs, hhweight), e_ratio_cell = weighted.mean(e_ratio_obs, hhweight), n_cell = n(), .groups = "drop")
cellm2 <- hh %>% filter(comp_ok) %>% group_by(size_cl) %>% summarise(ae_ratio_sz = weighted.mean(ae_ratio_obs, hhweight), e_ratio_sz = weighted.mean(e_ratio_obs, hhweight), .groups = "drop")
hh <- hh %>% left_join(cellm, by = c("admin1_cmp", "size_cl", "urban_rural")) %>% left_join(cellm2, by = "size_cl") %>%
  mutate(ae_ratio = coalesce(ae_ratio_obs, ae_ratio_carry, if_else(n_cell >= 10, ae_ratio_cell, NA_real_), ae_ratio_sz),
         e_ratio  = coalesce(e_ratio_obs,  e_ratio_carry,  if_else(n_cell >= 10, e_ratio_cell, NA_real_),  e_ratio_sz),
         comp_method = case_when(comp_ok ~ paste0("observed (", comp_src, ")"), !is.na(ae_ratio_carry) ~ "carried via panel id", !is.na(n_cell) & n_cell >= 10 ~ "state x size x urban mean", TRUE ~ "size-class mean"),
         ae_mlcs = ae_ratio * hhsize, e_hdb = e_ratio * hhsize)
POV <- read_csv(file.path(PATH_MLCS, "MLCS_2017_poverty_lines_and_equivalence_scale.csv"), show_col_types = FALSE)
NF_LINE_2017 <- POV$value[POV$item == "Non-food poverty line"]; FOOD_LINE_2017 <- POV$value[POV$item == "Food poverty line"]; POV_LINE_2017 <- POV$value[POV$item == "Poverty line"]
cpi_g <- cpi_raw %>% filter(`Item Code` == 23012) %>% select(month, cpi = Value, flag = Flag) %>% arrange(month)
base17 <- mean(cpi_g$cpi[cpi_g$month %in% c("2017-01", "2017-02", "2017-03")]); cpi_g_jan22 <- cpi_g$cpi[cpi_g$month == "2022-01"]; fx_jan22 <- fx$fx[fx$month == "2022-01"]
win_mean <- function(df, col, from, to) mean(df[[col]][df$month >= from & df$month <= to])
INFL <- MHWS_W %>% rowwise() %>% mutate(cpi_general_ratio = win_mean(cpi_g, "cpi", from, to) / base17, imputed_share = mean(cpi_g$flag[cpi_g$month >= from & cpi_g$month <= to] != "A"),
  cpi_then_fx_ratio = (cpi_g_jan22 / base17) * win_mean(fx, "fx", from, to) / fx_jan22) %>% ungroup() %>%
  mutate(nonfood_line_cpi = NF_LINE_2017 * cpi_general_ratio, nonfood_line_cpifx = NF_LINE_2017 * cpi_then_fx_ratio)
save_out(hh, "mhws_households")
save_out(INFL, "nonfood_line_by_round")
save_out(tibble(item = c("Non-food poverty line", "Food poverty line", "Poverty line"), value = c(NF_LINE_2017, FOOD_LINE_2017, POV_LINE_2017)), "mlcs2017_poverty_lines")
say("MHWS households: %d household-rounds; composition method: %s", nrow(hh), paste(names(table(hh$comp_method)), table(hh$comp_method), sep = " ", collapse = "; "))

# ---- 8. Household income by source and seven-day food spending (raw MHWS files) ------------------------------------------------------
# Activity income in the past month by activity (module G, 13 activities): unit code g_04_k 1 = kyat (value in g_04_k_in_mmk), 2 = lakh
# (value in g_04_k_in_lakh, multiplied by 100,000); 9996-9999 and negatives are missing (module E2; same unit rule as
# 01_harmonise_prices.R). Grouped as casual wage work (activities 1-4), salaried work (5-8), own farm, livestock or fishing (9-11),
# non-farm enterprise (12) and rent (13). Remittances (domestic and international, past three months) come from
# mhws_household_income.csv (01_harmonise_prices.R), where lakh answers are already converted to kyat.
SENT <- c(9996, 9997, 9998, 9999)
num <- function(x) suppressWarnings(as.numeric(x))
SRC <- c(rep("casual wage work", 4), rep("salaried work", 4), rep("own farm, livestock or fishing", 3), "non-farm enterprise", "rent")
act_by_source <- function(r) {
  d <- read_dta(file.path(PATH_MHWS, sprintf("mhws_rd%d.dta", r))); names(d) <- tolower(names(d)); n <- nrow(d)
  out <- tibble(round = r, hhid = as.character(d$hhid))
  for (k in 1:13) {
    vm <- grep(sprintf("^g_04_0?%d_in_mmk$", k), names(d), value = TRUE); vl <- grep(sprintf("^g_04_0?%d_in_lakh$", k), names(d), value = TRUE); uc <- grep(sprintf("^g_04_0?%d$", k), names(d), value = TRUE)
    m <- if (length(vm)) num(d[[vm]]) else rep(NA, n); l <- if (length(vl)) num(d[[vl]]) else rep(NA, n); u <- if (length(uc)) num(d[[uc]]) else rep(NA, n)
    m[m %in% SENT | m < 0] <- NA; l[l %in% SENT | l < 0] <- NA
    out[[paste0("a", k)]] <- case_when(u == 1 & !is.na(m) ~ m, u == 2 & !is.na(l) ~ l * 1e5, is.na(u) & !is.na(m) ~ m, is.na(u) & !is.na(l) ~ l * 1e5, TRUE ~ NA_real_)
  }
  out }
ACT <- bind_rows(lapply(1:9, act_by_source))
for (s in unique(SRC)) ACT[[s]] <- rowSums(as.matrix(ACT[, paste0("a", which(SRC == s))]), na.rm = TRUE)
ACT$act_total <- rowSums(as.matrix(ACT[, paste0("a", 1:13)]), na.rm = TRUE)
# Check (4): sources add up to the activity income in mhws_household_income.csv for every household, and activity income plus a month of
# remittances is its total income (remittances in kyat, lakh answers x 100,000)
CK <- hh_raw %>% select(round, hhid, income_activity_mmk, remit_dom_3m, remit_int_3m, remit_mmk_month, income_total_mmk) %>%
  inner_join(ACT %>% select(round, hhid, act_total), by = c("round", "hhid"))
ck_tab <- CK %>% group_by(round) %>% summarise(households = n(), share_identical = mean(abs(act_total - income_activity_mmk) < 0.5),
  share_total_identical = mean(abs(income_activity_mmk + (remit_dom_3m + remit_int_3m) / 3 - income_total_mmk) < 0.5, na.rm = TRUE), .groups = "drop")
if (nrow(CK) != nrow(hh_raw) || any(ck_tab$share_identical != 1) || any(ck_tab$share_total_identical != 1)) stop("Income by source does not reproduce the frozen household income file.")
save_out(ck_tab, "income_source_check")
save_out(ACT %>% select(round, hhid, all_of(unique(SRC)), act_total), "mhws_income_by_source")
say("Check 4 passed: income by source adds up to the frozen activity income, and activity income + remittances / 3 = total income, in all %d household-rounds.", nrow(CK))
# Seven-day food spending, rounds 1 and 9 only (module E4): round 1 purchases + own production + gifts (m_02 + m_05 +
# m_07); round 9 the single total value of food consumed (m_07a); 9996-9999 and negatives missing.
numf <- function(x) { x <- suppressWarnings(as.numeric(x)); x[x %in% SENT | x < 0] <- NA; x }
rd <- function(r) { d <- read_dta(file.path(PATH_MHWS, sprintf("mhws_rd%d.dta", r))); names(d) <- tolower(names(d))
  if (r == 1) tibble(round = 1, hhid = as.character(d$hhid), purch = numf(d$m_02), own = coalesce(numf(d$m_05), 0), gift = coalesce(numf(d$m_07), 0)) %>% mutate(food7 = purch + own + gift)
  else tibble(round = 9, hhid = as.character(d$hhid), food7 = numf(d$m_07a)) }
save_out(bind_rows(rd(1), rd(9)) %>% select(round, hhid, food7), "mhws_food_spending_r1_r9")

say("02_harmonise_conflict_economy.R finished %s (%.1f min)", format(Sys.time()), as.numeric(difftime(Sys.time(), T0, units = "mins")))
writeLines(c(LOG, "", capture.output(sessionInfo())), file.path(ODB, "build_log.txt"))
