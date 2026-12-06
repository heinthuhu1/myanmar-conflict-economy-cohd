# =============================================================================
# 03_conflict_economy_analysis.R
# "How healthy diet affordability followed Myanmar's conflict economy": ALL ANALYSES, TABLES AND FIGURES (step 3 of 3)
#
# Purpose   Reproduces every number, table and figure in the manuscript (Tables 1 and 2, Figures 1 to 6) and the Supplementary
#           Materials (1, 2a, 2b, 3, 4, 5a, 5b, 6, 7a, 7b, 7c) in one run, plus the sensitivity analyses of section 14. The analyses were
#           first written as separate modules (S0-S7: setup, price record, affordability, conflict gradient, Rakhine, monitoring reach,
#           figures; E0-E5 and F: setup, exchange rates, wages and incomes, Rakhine foods, the 2015 zones, the minimum expenditure
#           basket, figures) and are
#           merged here without changing any definition, sample, seed, replicate count or decision. Module labels are kept in comments
#           so that each block can be traced.
# Run       From the repository root, after 01_harmonise_prices.R and 02_harmonise_conflict_economy.R:
#             Rscript code/03_conflict_economy_analysis.R
# Inputs    (read only; paths in code/paths.R) data/derived/conflict_economy/ (from script 02); data/derived/core/ (from script 01:
#           price_long, food_item_info, wages_long, meb_food_basket); data/exchange_rate/ (parallel rate, MHWS fielding windows);
#           data/raw/FAOSTAT/ (CPI); data/raw/World_Bank/ (official rate); data/raw/WFP/wfp_markets_mmr.csv (market count in R6 only);
#           data/lookup/methods_pivot_table_final.csv (text of Supplementary Material 1). Optional: data/reference_checks/ (reference
#           series of the companion costing pipeline, used only for reproduction checks 0a, 0c and 9a and for R7; see code/paths.R).
# Outputs   outputs/figures/Figure1.png (study framework) ... Figure6.png (300 dpi); outputs/tables/Table1.csv, Table2.csv, SM1.csv,
#           SM2a.csv ... SM7c.csv (published layout), spatial_exposure_models.csv and table_titles_and_notes.csv; outputs/numbers.csv;
#           outputs/run_log.txt; outputs/sensitivity/ (section 14).
# Runtime   About 2 minutes (Apple-silicon Mac, R 4.6.0); most of it in the vendor, household and wage bootstraps.
# Self-contained: nothing is sourced or evaluated from another script except code/paths.R. "Frozen" refers to the core costing
#           pipeline: its harmonisation step is 01_harmonise_prices.R in this repository; functions from its analysis step (the
#           companion 02_cohd_analysis.R, not part of this repository) are copied below with their line numbers, and section 0 shows,
#           when the optional reference series are present, that they reproduce its state-month costs and affordability shares.
# Random numbers: each block keeps the seed and the order of random draws of the module it comes from (modules S1-S5: seed
#           20261116 + k for module Sk; modules E: 20261116 at the top of each module). Where an unreported analysis sat between two
#           reported ones in the same random-number stream, its draws are reproduced without computing it ("burned", marked RNG BURN)
#           so that every reported interval is identical to the original module outputs.
# Sections  0 setup and checks | 1 price record and source comparison | 2 affordability by round and season | 3 exchange rates and
#           pass-through | 4 wages, income sources and remittances | 5 conflict gradient | 6 Rakhine event study and items | 7 the 2015
#           zones | 8 monitoring reach and the March 2025 coverage decomposition | 9 minimum expenditure basket | 10 Supplementary Material 1
#           | 11 Tables 1 and 2 | 12 figures | 13 numbers file and run log | 14 sensitivity analyses
# =============================================================================

# ==== 0. Setup and checks =========================================================================================================
T_START <- Sys.time()
if (!file.exists(file.path("code", "paths.R"))) stop("Run this script from the repository root:  Rscript code/03_conflict_economy_analysis.R")
source(file.path("code", "paths.R"))
if (!dir.exists(PATH_DERIVED_CORE) || !dir.exists(PATH_DERIVED_CE)) stop("Run code/01_harmonise_prices.R and code/02_harmonise_conflict_economy.R first.")
# Package order follows the frozen pipeline (02_cohd_analysis.R line 19), then the packages added by the analysis modules
suppressPackageStartupMessages({ library(dplyr); library(tidyr); library(purrr); library(stringr); library(readr); library(tibble); library(ggplot2); library(lubridate); library(data.table)
  library(fixest); library(sandwich); library(patchwork) })
between <- dplyr::between; first <- dplyr::first; last <- dplyr::last
invisible(suppressWarnings(Sys.setlocale("LC_CTYPE", "en_US.UTF-8")))   # table text is UTF-8 (en dashes, minus signs); collation stays C as in the original module runs
FDB <- PATH_DERIVED_CORE; ADB <- PATH_DERIVED_CE                 # built data from scripts 01 and 02 (paths in code/paths.R)
OUT <- PATH_OUT; FIGO <- file.path(OUT, "figures"); TABO <- file.path(OUT, "tables")
for (d in c(FIGO, TABO)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
# Replicates and seeds (final settings of the modules). CE_N_BOOT may be set lower for a quick test run; published numbers need 500.
N_BOOT <- as.integer(Sys.getenv("CE_N_BOOT", "500"))   # vendor, market and household bootstraps (modules S)
N_PERM <- 999L                                          # wild cluster bootstrap draws (Rademacher)
ST_SEED <- 20261116                                     # modules S: set.seed(ST_SEED + k) at the start of the block from module Sk
FE_SEED <- 20261116                                     # modules E: set.seed(FE_SEED) at the start of the block from each module
FE_NB <- 200L                                           # bootstraps in modules E (wages, income by source, remittances, zones)
LOG <- character(0); say <- function(...) { m <- sprintf(...); cat(m, "\n"); LOG <<- c(LOG, m) }
say("03_conflict_economy_analysis.R started %s; N_BOOT = %d; N_PERM = %d; module E bootstraps = %d", format(T_START), N_BOOT, N_PERM, FE_NB)
mon <- function(m) as.Date(paste0(m, "-01"))
months_seq <- function(a, b) format(seq(as.Date(paste0(a, "-01")), as.Date(paste0(b, "-01")), by = "month"), "%Y-%m")
qtr <- function(m) paste0(substr(m, 1, 4), "Q", (as.integer(substr(m, 6, 7)) - 1) %/% 3 + 1)
qlo <- function(x) unname(quantile(x, 0.025, na.rm = TRUE)); qhi <- function(x) unname(quantile(x, 0.975, na.rm = TRUE))
s6 <- function(x) signif(x, 6)   # the module S output files held 6 significant digits; tables are formatted from those values, as the published tables were

# ---- 0.1 Number formatting (identical to the table builder that produced the published tables) -----------------------------------------
MINUS <- "−"; EN <- "–"; EMD <- "—"
num <- function(x, d = 2) { if (length(x) == 0 || is.na(x)) return(EMD)
  s <- formatC(x, format = "f", digits = d, big.mark = ",")
  if (startsWith(s, "-")) { s <- substring(s, 2); if (as.numeric(gsub(",", "", s)) == 0) return(s); s <- paste0(MINUS, s) }
  s }
cnt <- function(x) formatC(round(x), format = "d", big.mark = ",")
ci <- function(e, lo, hi, d = 2, pct = FALSE) { k <- if (pct) 100 else 1; a <- num(e * k, d); l <- num(lo * k, d); h <- num(hi * k, d)
  sep <- if (lo * k < 0 && hi * k < 0 && startsWith(l, MINUS) && startsWith(h, MINUS)) " to " else EN; sprintf("%s (%s%s%s)", a, l, sep, h) }
rng <- function(lo, hi, d = 2) { l <- num(lo, d); h <- num(hi, d); sep <- if (startsWith(l, MINUS) && startsWith(h, MINUS)) " to " else EN; paste0(l, sep, h) }
pval <- function(p) if (length(p) == 0 || is.na(p)) EMD else if (p < 0.001) "<0.001" else sprintf("%.3f", p)
pct_from_log <- function(b) 100 * (exp(b) - 1)
MONTHS <- month.name
fielding_lab <- function(a, b) { ya <- substr(a, 1, 4); yb <- substr(b, 1, 4); ma <- MONTHS[as.integer(substr(a, 6, 7))]; mb <- MONTHS[as.integer(substr(b, 6, 7))]
  if (ya == yb) paste0(ma, EN, mb, " ", yb) else paste0(ma, " ", ya, EN, mb, " ", yb) }
panel_row <- function(label, ncol) c(label, rep("", ncol - 1))
TABLES <- list(); TNOTES <- list()
write_table <- function(id, header, rows, title, notes) {
  m <- do.call(rbind, lapply(rows, function(r) { stopifnot(length(r) == length(header)); r })); colnames(m) <- header
  fwrite(as.data.table(m), file.path(TABO, paste0(id, ".csv")), bom = FALSE)
  TABLES[[id]] <<- list(header = header, rows = rows); TNOTES[[id]] <<- data.table(id = id, title = title, note_no = seq_along(notes), note = notes); invisible(m) }
NUMS <- list()   # numbers file: one row per number quoted in the abstract, main text, table notes or figure notes
add_num <- function(key, value, unit, n, definition, location) NUMS[[length(NUMS) + 1]] <<- setnames(data.table(k_ = key, value = as.numeric(value), unit = unit, n = as.character(n), definition = definition, location = location), "k_", "key")

# ---- 0.2 Frozen core, copied from the companion 02_cohd_analysis.R ----------------------------------------------------------------
# Lines 45-53 (constants), 57-64 (main price set: JMMI rows supplied by WFP excluded, within source x item x month outlier screen), 65 and
# 70-90 (MHWS fielding windows, FAOSTAT CPI, parallel rate, alternative rates, deflate(), state names), 98-131 (aggregate_prices(),
# compute_cohd(), cohd_state). Verbatim except that paths are set in code/paths.R.
MIN_QUOTES_STATE <- 3
HDB <- tribble(~hdb_group, ~n_req, ~kcal,
  "Starchy staples", 2, 1160, "Vegetables", 3, 110, "Fruits", 2, 160,
  "Animal source foods", 2, 300, "Legumes nuts and seeds", 1, 300, "Oils and fats", 1, 300)
GROUPS <- HDB$hdb_group
MHWS_MONTHS <- c(`1` = "2022-01", `2` = "2022-05", `3` = "2022-08", `4` = "2022-11", `5` = "2023-05", `6` = "2023-10", `7` = "2024-05", `8` = "2024-11", `9` = "2025-09")
price_raw <- read_csv(file.path(FDB, "price_long.csv"), show_col_types = FALSE, guess_max = 2e5)
is_supp <- function(d) d$source == "JMMI" & !is.na(d$jmmi_origin) & d$jmmi_origin == "wfp_supplement"
prices <- price_raw %>% filter(!outlier, !is_supp(.))
fii_all <- read_csv(file.path(FDB, "food_item_info.csv"), show_col_types = FALSE)
fii    <- fii_all %>% filter(hdb_group != "Exclude")
wages  <- read_csv(file.path(FDB, "wages_long.csv"), show_col_types = FALSE, guess_max = 4e5) %>% filter(!(source == "JMMI" & !is.na(jmmi_origin) & jmmi_origin == "wfp_supplement"))
prices <- prices %>% inner_join(fii %>% select(item, hdb_group, kcal_per_kg_ap), by = "item")
MHWS_W <- read_csv(file.path(PATH_FX, "mhws_round_fx.csv"), show_col_types = FALSE) %>% select(round, from, to, month)
cpi_raw <- read_csv(file.path(PATH_FAOSTAT, "mmr_faostat_consumer_price_indices.csv"), show_col_types = FALSE) %>% slice(-1) %>%
  mutate(month = substr(as.character(StartDate), 1, 7), Value = as.numeric(Value))
cpi <- cpi_raw %>% filter(`Item Code` == "23012") %>% transmute(month, cpi = Value, cpi_flag = Flag) %>% arrange(month)
last_cpi <- max(cpi$month); need <- setdiff(format(seq(mon(last_cpi), mon(max(prices$month)), by = "month"), "%Y-%m"), cpi$month)
if (length(need)) { g <- (cpi$cpi[cpi$month == last_cpi] / cpi$cpi[cpi$month == format(mon(last_cpi) - months(12), "%Y-%m")])^(1/12)
  cpi <- bind_rows(cpi, tibble(month = need, cpi = cpi$cpi[cpi$month == last_cpi] * g^seq_along(need), cpi_flag = "X")) }
base_cpi <- cpi$cpi[cpi$month == "2022-01"][1]; cpi <- cpi %>% mutate(cpi_jan2022 = cpi / base_cpi * 100)
fx <- read_csv(file.path(PATH_FX, "parallel_rate_monthly.csv"), show_col_types = FALSE) %>% transmute(month, fx = as.numeric(rate_mmk_per_usd))
fx_alt <- fx %>% rename(fx_mid = fx) %>%
  left_join(read_csv(file.path(PATH_FX, "parallel_rate_monthly_compiled.csv"), show_col_types = FALSE) %>% transmute(month, fx_buy = as.numeric(buy), fx_sell = as.numeric(sell)), by = "month") %>%
  left_join(read_csv(file.path(PATH_WB_FX, "real-time-currency-prices-for-myanmar.csv"), show_col_types = FALSE, guess_max = 1e5) %>% filter(!is.na(exchange_rate_unofficial)) %>%
    mutate(month = substr(as.character(DATES), 1, 7)) %>% group_by(month) %>% summarise(fx_cbm = mean(exchange_rate_unofficial), .groups = "drop"), by = "month") %>% mutate(fx_jmmi = 4000)
mhws_fx <- read_csv(file.path(PATH_FX, "mhws_round_fx.csv"), show_col_types = FALSE) %>% transmute(month, fx_mhws = fx_window_mean)
mhws_cpi <- MHWS_W %>% rowwise() %>% mutate(cpi_mhws = mean(cpi$cpi_jan2022[cpi$month >= from & cpi$month <= to])) %>% ungroup() %>% select(month, cpi_mhws)
deflate <- function(df) df %>% left_join(cpi %>% select(month, cpi_jan2022, cpi_flag), by = "month") %>% left_join(fx, by = "month") %>% left_join(mhws_fx, by = "month") %>% left_join(mhws_cpi, by = "month") %>%
  mutate(fx = if_else(source == "MHWS" & !is.na(fx_mhws), fx_mhws, fx), cpi_jan2022 = if_else(source == "MHWS" & !is.na(cpi_mhws), cpi_mhws, cpi_jan2022),
         cohd_real_jan2022 = cohd_mmk / cpi_jan2022 * 100, partial_real_jan2022 = partial_cost_mmk / cpi_jan2022 * 100, cohd_usd = cohd_mmk / fx, partial_usd = partial_cost_mmk / fx) %>%
  select(-fx_mhws, -cpi_mhws)
state_names <- prices %>% filter(!is.na(admin1_cmp_name)) %>% distinct(admin1_cmp, admin1_cmp_name) %>% deframe()
gname <- state_names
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
agg_state <- aggregate_prices(prices, "admin1_cmp", MIN_QUOTES_STATE)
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
res_state <- compute_cohd(agg_state)
cohd_state <- res_state$baskets %>% mutate(geo_name = unname(state_names[geo])) %>% deflate() %>%
  mutate(val_mmk = if_else(source == "WFP", if_else(n_groups_present == 5, partial_cost_mmk, NA_real_), cohd_mmk), val_usd = val_mmk / fx)
# Check 0a (optional): state-month costs equal the reference series of the companion pipeline (cohd_state_month.csv, 6 decimal places),
# every source. Skipped when the file is absent from data/reference_checks/.
f_chk0a <- file.path(PATH_REFCHECK, "cohd_state_month.csv")
if (file.exists(f_chk0a)) {
  frz <- read_csv(f_chk0a, show_col_types = FALSE) %>% select(source, geo, month, p_f = partial_cost_mmk, c_f = cohd_mmk, u_f = cohd_usd)
  k0 <- full_join(cohd_state %>% select(source, geo, month, partial_cost_mmk, cohd_mmk, cohd_usd), frz, by = c("source", "geo", "month"))
  CHK0A <- k0 %>% summarise(state_months = n(), unmatched = sum(is.na(partial_cost_mmk) | is.na(p_f)), complete_mismatch = sum(is.na(cohd_mmk) != is.na(c_f)),
    max_abs_diff_partial = max(abs(partial_cost_mmk - p_f), na.rm = TRUE), max_abs_diff_cohd = max(abs(cohd_mmk - c_f), na.rm = TRUE), max_abs_diff_usd = max(abs(cohd_usd - u_f), na.rm = TRUE))
  if (CHK0A$unmatched > 0 || CHK0A$complete_mismatch > 0 || CHK0A$max_abs_diff_partial > 1e-5 || CHK0A$max_abs_diff_cohd > 1e-5 || CHK0A$max_abs_diff_usd > 1e-5) stop("Check 0a failed: state-month costs differ from the frozen series.")
  say("Check 0a passed: %d state-months (all sources) equal the frozen cohd_state_month.csv (max abs diff %.1e kyat, %.1e USD).", CHK0A$state_months, max(CHK0A$max_abs_diff_partial, CHK0A$max_abs_diff_cohd), CHK0A$max_abs_diff_usd)
} else say("Check 0a skipped: %s not found (optional reference series; see code/paths.R).", f_chk0a)

# ---- 0.3 Vendor-bootstrap engine, copied from 02_cohd_analysis.R lines 166, 171-237 (PAR_BASE, psa_multiplier(), psa_kcal(),
# psa_setup(), psa_fx(), ELIGIBILITY, psa_draw()); verbatim. Vendors are resampled within source x state x month with their rows, the
# minimum-quote rule is held at the observed data, and the least-cost selection is repeated.
PAR_BASE <- list(egg_kg = 0.05, pork_kcal = 3359, fish_dried_kcal = 2800, banana_kg = 1.4, chicken_kcal = 1462, pyi_kg = 2.13, oil_density = 0.92, fx_u = NA_real_)
psa_multiplier <- function(source, item, par) {
  m <- rep(1, length(item))
  m[item == "egg"] <- 0.05 / par$egg_kg
  m[item == "banana" & source %in% c("JMMI", "MHWS")] <- 1.4 / par$banana_kg
  m[item %in% c("rice", "rice_short") & source == "MHWS"] <- 2.13 / par$pyi_kg
  m[item == "palm_oil" & source %in% c("JMMI", "WFP")] <- 0.92 / par$oil_density
  m
}
psa_kcal <- function(item, kcal_base, par) { k <- kcal_base
  k[item == "pork_meat"] <- par$pork_kcal; k[item == "fish_dried"] <- par$fish_dried_kcal; k[item == "chicken_meat"] <- par$chicken_kcal; k }
psa_setup <- function(prices_in, fx_alt, mhws_windows, min_n = 3, hdb = HDB) {
  d <- as.data.table(prices_in)[!is.na(admin1_cmp), .(source, geo = admin1_cmp, month, item, hdb_group, kcal_per_kg_ap, vendor_id, price_per_kg)]
  d <- d[!(hdb_group == "Starchy staples" & !item %in% RICE_ITEMS)]
  d[, cell := .GRP, by = .(source, geo, month)]; d[, ci := .GRP, by = .(source, geo, month, item)]
  setorder(d, ci, price_per_kg)
  V <- unique(d[, .(cell, vendor_id)]); setorder(V, cell, vendor_id); V[, vid := .I]
  d[V, vid := i.vid, on = .(cell, vendor_id)]
  V <- V[, .(vid, cell)]; C <- V[, .(m = .N, first_vid = min(vid)), by = cell][order(cell)]
  stopifnot(all(V[, .(ok = all(diff(vid) == 1)), by = cell]$ok))
  ci_tab <- d[, .(first = .I[1], last = .I[.N]), by = .(ci, source, geo, month, item, hdb_group, kcal_per_kg_ap)]
  ci_tab[, food := fifelse(item %in% RICE_ITEMS, "rice", item)]
  pp <- d$price_per_kg; ci_tab[, N0 := last - first + 1L]
  ci_tab[, med0 := (pp[first + floor((N0 + 1) / 2) - 1L] + pp[first + floor(N0 / 2)]) / 2]
  list(d = d, V = V, C = C, ci_tab = ci_tab, min_n = min_n, hdb = as.data.table(hdb), fxa = as.data.table(fx_alt)[, .(month, fx_mid, fx_buy, fx_sell)],
       mhws_windows = as.data.table(mhws_windows))
}
psa_fx <- function(S, fx_u) {
  f <- copy(S$fxa); f[, fx := if (is.na(fx_u)) fx_mid else fifelse(is.na(fx_buy), fx_mid, fx_buy + fx_u * (fx_sell - fx_buy))]
  mh <- S$mhws_windows[, .(fx_mhws = mean(f$fx[f$month >= from & f$month <= to])), by = .(round, month)]
  if (is.na(fx_u)) mh[, fx_mhws := round(fx_mhws)]
  list(month = f[, .(month, fx)], mhws = mh[, .(month, fx_mhws)])
}
ELIGIBILITY <- "observed"
psa_draw <- function(S, par, boot = FALSE, eligibility = ELIGIBILITY) {
  d <- S$d
  if (boot) { C <- S$C; pos <- rep(C$first_vid, C$m) + floor(runif(sum(C$m)) * rep(C$m, C$m)); w <- tabulate(pos, nbins = nrow(S$V))[d$vid] } else w <- rep(1L, nrow(d))
  cs <- cumsum(w); ct <- S$ci_tab
  base <- c(0, cs)[ct$first]; N <- cs[ct$last] - base
  k1 <- floor((N + 1) / 2); k2 <- floor(N / 2) + 1
  i1 <- findInterval(base + k1 - 0.5, cs) + 1L; i2 <- findInterval(base + k2 - 0.5, cs) + 1L
  p <- d$price_per_kg; elig0 <- ct$N0 >= S$min_n
  ok <- if (eligibility == "observed") elig0 else N >= S$min_n
  med <- rep(NA_real_, length(N)); has <- N > 0; med[has] <- (p[i1[has]] + p[i2[has]]) / 2
  if (eligibility == "observed") med[!has] <- ct$med0[!has]
  a <- ct[ok, .(source, geo, month, item, hdb_group, food, kcal_per_kg_ap)]
  a[, `:=`(price_per_kg = med[ok] * psa_multiplier(source, item, par), n_quotes = N[ok])]
  a[, kcal_item := psa_kcal(item, kcal_per_kg_ap, par)][, cost_per_kcal := price_per_kg / kcal_item]
  setorder(a, source, geo, month, food, cost_per_kcal); a <- a[, .SD[1], by = .(source, geo, month, food)]
  a <- merge(a, S$hdb, by = "hdb_group"); setorder(a, source, geo, month, hdb_group, cost_per_kcal)
  a[, `:=`(n_avail = .N, rank = seq_len(.N)), by = .(source, geo, month, hdb_group)][, n_use := pmin(n_req, n_avail)]
  sel <- a[rank <= n_use][, cost_per_day := cost_per_kcal * kcal / n_use]
  g <- sel[, .(cost = sum(cost_per_day)), by = .(source, geo, month, hdb_group)]
  b <- g[, .(n_groups = .N, partial_cost_mmk = sum(cost)), by = .(source, geo, month)]
  b[, cohd_mmk := fifelse(n_groups == nrow(S$hdb), partial_cost_mmk, NA_real_)]
  gw <- dcast(g, source + geo + month ~ hdb_group, value.var = "cost"); gn <- setdiff(names(gw), c("source", "geo", "month")); setnames(gw, gn, paste0("cost_", gn))
  b <- merge(b, gw, by = c("source", "geo", "month"), all.x = TRUE)
  fxl <- psa_fx(S, par$fx_u); b <- merge(merge(b, fxl$month, by = "month", all.x = TRUE), fxl$mhws, by = "month", all.x = TRUE)
  b[source == "MHWS" & !is.na(fx_mhws), fx := fx_mhws][, fx_mhws := NULL]
  b[, `:=`(cohd_usd = cohd_mmk / fx, partial_usd = partial_cost_mmk / fx)]
  attr(b, "diag") <- c(eligible = sum(elig0), lost = sum(elig0 & N < S$min_n), none_drawn = sum(elig0 & N == 0))
  b[]
}
# Check 0b: the engine without resampling reproduces cohd_state (frozen validation, 02_cohd_analysis.R lines 248-254)
S_all <- psa_setup(prices, fx_alt, MHWS_W, min_n = MIN_QUOTES_STATE); b0 <- psa_draw(S_all, PAR_BASE)
val0 <- merge(as.data.table(cohd_state)[, .(source, geo, month, p1 = partial_cost_mmk, c1 = cohd_mmk)], b0[, .(source, geo, month, p2 = partial_cost_mmk, c2 = cohd_mmk)], by = c("source", "geo", "month"), all = TRUE)
if (any(is.na(val0$p1) | is.na(val0$p2)) || max(abs(val0$p1 - val0$p2)) > 1e-6 || any(is.na(val0$c1) != is.na(val0$c2))) stop("Check 0b failed: the copied bootstrap engine does not reproduce the state-month costs.")
say("Check 0b passed: the copied resampling engine reproduces all %d state-month costs (max abs diff %.1e kyat).", nrow(val0), max(abs(val0$p1 - val0$p2)))
rm(S_all, b0, val0)
# Two-way fixed-effects level for a fixed panel, copied from 02_cohd_analysis.R lines 278-284
fe_level <- function(geo, month, y) {
  d <- data.frame(geo = factor(geo), month = factor(month), ly = log(y)); d <- d[is.finite(d$ly), ]
  if (nlevels(droplevels(d$geo)) < 2) return(data.frame(month = levels(droplevels(d$month)), level = exp(tapply(d$ly, droplevels(d$month), mean))))
  d <- droplevels(d); X <- model.matrix(~ month + geo, d); cf <- lm.fit(X, d$ly)$coefficients; cf[is.na(cf)] <- 0
  mt <- c(0, cf[grep("^month", names(cf))]); gs <- c(0, cf[grep("^geo", names(cf))])
  data.frame(month = levels(d$month), level = exp(cf[1] + mt + mean(gs)))
}

# ---- 0.4 Derived inputs from script 02 ----------------------------------------------------------------------------------------------
rd_in <- function(x) readRDS(file.path(ADB, paste0(x, ".rds")))
WQ <- rd_in("wfp_quotes_from2020")                      # WFP quotes from July 2020 (frozen rules; outliers removed)
WFPI <- rd_in("wfp_item_quotes_all_years")              # WFP retail quotes, all years (same rules)
TS <- rd_in("acled_township_month")                     # ACLED political violence, township x month
ACLED_SM <- rd_in("acled_state_month_admin1")           # ACLED political violence, state x month by ACLED's admin1 field
MT <- rd_in("wfp_market_township")                      # WFP market -> MIMU township
POPS <- rd_in("state_population")                       # state populations from MHWS person weights (two constructions, see script 02)
FXM <- rd_in("exchange_rates_monthly")                  # official, parallel, premium, spliced, fx_index
hh <- rd_in("mhws_households")                          # MHWS households with needs in HDB energy equivalents and MLCS adult equivalents
INFL <- rd_in("nonfood_line_by_round")                  # 2017 non-food poverty line inflated to each round's fielding window
POVL <- rd_in("mlcs2017_poverty_lines"); FOOD_LINE_2017 <- POVL$value[POVL$item == "Food poverty line"]; POV_LINE_2017 <- POVL$value[POVL$item == "Poverty line"]
ACT <- rd_in("mhws_income_by_source")                   # activity income by source (lakh x 100,000)
FOOD7 <- rd_in("mhws_food_spending_r1_r9")              # seven-day food spending, rounds 1 and 9
ACS <- rd_in("acled_summary")
# Analysis sample of households, copied from 02_cohd_analysis.R line 762 (income complete; at least one member; state known)
HH_AFF <- hh %>% filter(!income_incomplete, !is.na(hhsize), hhsize >= 1, !is.na(admin1_cmp))
hh_raw <- hh
# Rate used for the WFP indices and dollar costs from July 2020 (module S0: frozen parallel series; official rate for Jul-Dec 2020)
FX <- as_tibble(FXM) %>% filter(month >= "2020-07", month <= "2026-09") %>% transmute(month, fx = fx_index, fx_cbm = official, fx_flag)
# ACLED panels with rolling windows (module S0): current month; t..t-2; t-3..t-5; t+1..t+3 (placebo); 12 months
roll_windows <- function(D, id) {
  D <- copy(D); setorderv(D, c(id, "month"))
  for (v in c("events", "fatalities", "air")) {
    D[, paste0(v, "_3") := frollsum(get(v), 3, align = "right", fill = NA), by = id]
    D[, paste0(v, "_12") := frollsum(get(v), 12, align = "right", fill = NA), by = id]
    D[, paste0(v, "_lag3_5") := shift(frollsum(get(v), 3, align = "right", fill = NA), 3), by = id]
    D[, paste0(v, "_lead1_3") := shift(frollsum(get(v), 3, align = "right", fill = NA), -3), by = id]
  }
  D[]
}
TSR <- roll_windows(TS, "TS_PCODE")
POP <- as.data.table(POPS)[, .(state, pop = pop_mean_rounds)]
SM_ev <- TS[, .(events = sum(events), fatalities = sum(fatalities), air = sum(air)), by = .(state, month)]
SMR <- merge(roll_windows(SM_ev, "state"), POP, by = "state", all.x = TRUE)
for (v in grep("^(events|fatalities)", names(SMR), value = TRUE)) SMR[, paste0(v, "_pc") := get(v) / pop * 1e5]
# State violence groups (module E0): events 1 Feb 2021-30 Sep 2025 per 100,000 people (ACLED admin1 field), terciles of the 17
# MHWS states; border states, interior; the five agro-ecological zones of Mahrt et al. (2019).
ev_win <- function(from, to, nm) ACLED_SM %>% filter(month >= from, month <= to) %>% group_by(geo) %>% summarise(!!nm := sum(events), .groups = "drop")
EXPO_E <- as_tibble(POPS) %>% transmute(geo = state, pop = pop_share_x_total) %>%
  left_join(ev_win("2021-02", "2025-09", "ev_mhws"), by = "geo") %>% left_join(ev_win("2025-05", "2026-08", "ev_jmmi"), by = "geo") %>%
  mutate(across(starts_with("ev_"), ~ coalesce(.x, 0L)), across(starts_with("ev_"), ~ .x / pop * 1e5, .names = "{.col}_per100k"),
         geo_name = unname(state_names[geo]),
         tercile = ntile(ev_mhws_per100k, 3), conflict_group = factor(c("low", "middle", "high")[tercile], levels = c("low", "middle", "high")),
         border = geo %in% c("MMR001", "MMR002", "MMR003", "MMR004", "MMR005", "MMR006", "MMR012", "MMR014", "MMR015", "MMR016"),
         geog = case_when(geo == "MMR012" ~ "Rakhine", border ~ "Other border states", TRUE ~ "Interior"),
         zone = case_when(geo %in% c("MMR004", "MMR001", "MMR002", "MMR003", "MMR014", "MMR015", "MMR016") ~ "Hills",
                          geo %in% c("MMR009", "MMR010", "MMR018", "MMR005") ~ "Dry", geo %in% c("MMR012", "MMR006") ~ "Coastal",
                          geo %in% c("MMR017", "MMR007_008", "MMR011") ~ "Delta", geo == "MMR013" ~ "Yangon")) %>% arrange(desc(ev_mhws_per100k))
# Headline affordability rule, copied from 02_cohd_analysis.R lines 744-759 (MHWS_MONTHS-keyed non-food line; population weights)
unaffordable_share <- function(cohd_state_df, hh_df = HH_AFF, cost_col = "cohd_mmk", scale = "hdb_energy", rules = c("fs52", "fs65", "nonfood_mlcs", "inc100"),
                               nonfood_inflator = "cpi", weight = "pop", level = "national") {
  nf <- tibble(month = unname(MHWS_MONTHS[as.character(INFL$round)]), nf_line = if (nonfood_inflator == "cpi") INFL$nonfood_line_cpi else INFL$nonfood_line_cpifx)
  cs <- cohd_state_df %>% filter(!is.na(.data[[cost_col]])) %>% select(geo, month, cost = all_of(cost_col))
  d <- hh_df %>% inner_join(cs, by = c("admin1_cmp" = "geo", "month")) %>% left_join(nf, by = "month") %>%
    mutate(need_units = if (scale == "hdb_energy") e_hdb else if (scale == "mlcs_ae") ae_mlcs * 2400 / 2330 else hhsize, nf_units = if (scale == "per_capita") hhsize else ae_mlcs,
           y_day = income_total_mmk / 30.4, diet_hh = cost * need_units, fs52 = diet_hh > 0.52 * y_day, fs65 = diet_hh > (FOOD_LINE_2017 / POV_LINE_2017) * y_day,
           nonfood_mlcs = diet_hh > y_day - nf_line * nf_units, inc100 = diet_hh > y_day, w = if (weight == "pop") hhweight * hhsize else hhweight)
  g <- c("round", "month", if (level == "state") "admin1_cmp")
  d %>% group_by(across(all_of(g))) %>% summarise(across(all_of(rules), ~ weighted.mean(.x, w)), households = n(), states = n_distinct(admin1_cmp), .groups = "drop") %>%
    pivot_longer(all_of(rules), names_to = "rule", values_to = "share") %>% rename(any_of(c(geo = "admin1_cmp")))
}
cm <- cohd_state %>% filter(source == "MHWS") %>% select(geo, month, cohd_mmk)
UNAFF_N <- unaffordable_share(cm, HH_AFF, rules = "nonfood_mlcs")
# Check 0c (optional): national shares by round (headline rule) equal the reference series of the companion pipeline
# (unaffordable_share_national_95ci.csv). Skipped when the file is absent.
f_chk0c <- file.path(PATH_REFCHECK, "unaffordable_share_national_95ci.csv")
if (file.exists(f_chk0c)) {
  fu <- read_csv(f_chk0c, show_col_types = FALSE) %>% filter(variant == "energy_pop", rule == "nonfood_mlcs")
  k0c <- UNAFF_N %>% inner_join(fu %>% select(round, f = estimate, fh = households, fs = states), by = "round")
  if (nrow(k0c) != 9 || max(abs(k0c$share - k0c$f)) > 1e-6 || any(k0c$households != k0c$fh) || any(k0c$states != k0c$fs)) stop("Check 0c failed: affordability shares differ from the frozen series.")
  say("Check 0c passed: the share unable to afford the diet in all nine rounds equals the frozen series (max abs diff %.1e).", max(abs(k0c$share - k0c$f)))
} else say("Check 0c skipped: %s not found (optional reference series; see code/paths.R).", f_chk0c)

# ==== 1. Price record and source comparison (Figure 3c-d, Table 1 inputs) ==========================================================
# Module S1. WFP five-group partial cost (no fruit) per market-month and state-month from July 2020; fixed sets of pre-takeover
# markets and states; market (state) and month-effect indices with a market-cluster (vendor) bootstrap; MHWS six-group cost round 9 /
# round 1 with the vendor bootstrap; reconciliation of the WFP and MHWS dollar series on the states priced by both.
PRE <- months_seq("2020-07", "2021-01")                     # pre-takeover window
mk_res <- compute_cohd(aggregate_prices(WQ, "vendor_id", 1))$baskets
MK <- as.data.table(mk_res)[, .(vendor_id = geo, month, n_groups = n_groups_present, p5 = fifelse(n_groups_present == 5, partial_cost_mmk, NA_real_))]
MK <- merge(MK, unique(as.data.table(WQ)[, .(vendor_id, market_id, admin1_cmp, latitude, longitude)]), by = "vendor_id")
MK <- merge(MK, as.data.table(FX)[, .(month, fx, fx_flag)], by = "month", all.x = TRUE)[, p5_usd := p5 / fx]
st_res <- compute_cohd(aggregate_prices(WQ, "admin1_cmp", MIN_QUOTES_STATE))$baskets
SMW <- as.data.table(st_res)[, .(geo, month, n_groups = n_groups_present, p5 = fifelse(n_groups_present == 5, partial_cost_mmk, NA_real_),
                                  c_stap = `cost_Starchy staples`, c_veg = cost_Vegetables, c_asf = `cost_Animal source foods`, c_leg = `cost_Legumes nuts and seeds`, c_oil = `cost_Oils and fats`)]
SMW <- merge(SMW, as.data.table(FX)[, .(month, fx)], by = "month", all.x = TRUE)[, p5_usd := p5 / fx]
# Check 1a (as in S1): from January 2021 the state-month five-group cost is identical to the frozen cohd_state
chk1 <- merge(SMW[month >= "2021-01"], as.data.table(cohd_state)[source == "WFP", .(geo, month, v = val_mmk)], by = c("geo", "month"))
VAL_S1 <- chk1[, .(state_months = .N, max_abs_rel_diff = max(abs(p5 / v - 1), na.rm = TRUE), completeness_mismatch = sum(is.na(p5) != is.na(v)))]
if (VAL_S1$completeness_mismatch != 0 || VAL_S1$max_abs_rel_diff > 1e-9) stop("Check 1a failed: WFP state-month costs from 2021 differ from the frozen series.")
say("Check 1a passed: %d WFP state-months from January 2021 identical to the frozen series (max rel diff %.1e).", VAL_S1$state_months, VAL_S1$max_abs_rel_diff)
# Coverage and attrition of pre-takeover markets
pre_mk <- MK[month %in% PRE & !is.na(p5), unique(vendor_id)]
post_any <- MK[month >= "2021-02" & !is.na(p5), unique(vendor_id)]
FIXM <- intersect(pre_mk, post_any)                         # fixed-market set: complete basket before Feb 2021 and at least once after
pre_st <- SMW[month %in% PRE & !is.na(p5), unique(geo)]; FIXS <- intersect(pre_st, SMW[month >= "2021-02" & !is.na(p5), unique(geo)])
COV <- MK[, .(markets_any = uniqueN(vendor_id), markets_complete = uniqueN(vendor_id[!is.na(p5)]),
              pre_markets_complete = uniqueN(vendor_id[!is.na(p5) & vendor_id %in% FIXM]), states_complete_mk = uniqueN(admin1_cmp[!is.na(p5)])), by = month][order(month)]
COV <- merge(COV, SMW[, .(states_complete_3q = sum(!is.na(p5)), fixed_states_complete = sum(!is.na(p5) & geo %in% FIXS)), by = month], by = "month", all.x = TRUE)
ATTR_Y <- COV[, .(months = .N, mean_pre_markets_complete = mean(pre_markets_complete), min_pre = min(pre_markets_complete), max_pre = max(pre_markets_complete)), by = .(year = substr(month, 1, 4))]
n_pre_states <- uniqueN(MK[vendor_id %in% pre_mk, admin1_cmp])
add_num("wfp_pre_markets_complete_min", COV[month %in% PRE, min(markets_complete)], "markets", "7 months", "WFP markets with all five groups priced, fewest in a month, July 2020-January 2021", "2.2; Table 1")
add_num("wfp_pre_markets_complete_max", COV[month %in% PRE, max(markets_complete)], "markets", "7 months", "WFP markets with all five groups priced, most in a month, July 2020-January 2021", "2.2; Table 1")
add_num("wfp_pre_states", n_pre_states, "states", length(pre_mk), "states containing the WFP markets with a complete basket before the takeover (all border states or Rakhine)", "2.2; Table 1")
add_num("wfp_pre_markets_still_priced_2024", ATTR_Y[year == "2024", mean_pre_markets_complete], "markets (monthly mean)", "12 months", "pre-takeover fixed markets still priced with a complete basket, monthly mean 2024", "2.2; Table 2")
add_num("wfp_pre_markets_still_priced_2025", ATTR_Y[year == "2025", mean_pre_markets_complete], "markets (monthly mean)", "12 months", "pre-takeover fixed markets still priced with a complete basket, monthly mean 2025", "2.2")
add_num("wfp_fixed_markets", length(FIXM), "markets", length(FIXM), "fixed-market set: complete basket in July 2020-January 2021 and at least once afterwards", "2.4; Table 1; Table 2; Figure 2")
add_num("wfp_fixed_states", length(FIXS), "states", length(FIXS), "fixed-state set: complete state-month basket (3-quote rule) before and after February 2021", "2.4; Table 1; Figure 2")
add_num("wfp_quotes_from2020", nrow(WQ), "quotes", nrow(WQ), "screened WFP quotes of six foods, July 2020-July 2026", "Table 1")
add_num("wfp_fixed_markets_priced_jan2022", COV[month == "2022-01", pre_markets_complete], "markets", "", "fixed markets with a complete basket in January 2022", "Table 2")
add_num("wfp_fixed_markets_priced_sep2025", COV[month == "2025-09", pre_markets_complete], "markets", "", "fixed markets with a complete basket in September 2025", "Table 2")

# Fixed-market index (market and month effects), market-cluster bootstrap; fixed-state index with the vendor bootstrap
fe_index <- function(d, yvar) { m <- feols(as.formula(paste0("log(", yvar, ") ~ 1 | vid + month")), d, warn = FALSE, notes = FALSE); f <- fixef(m)$month; data.table(month = names(f), l = as.numeric(f)) }
index_norm <- function(ix, base) { b <- mean(ix$l[ix$month %in% base]); ix[, idx := exp(l - b)][] }
FMD <- MK[vendor_id %in% FIXM & !is.na(p5)][, vid := vendor_id]
fm_boot <- function(D) { ids <- unique(D$vendor_id); Sp <- split(D, by = "vendor_id")
  rbindlist(lapply(seq_len(N_BOOT), function(b) { s <- sample(ids, length(ids), TRUE)
    d <- rbindlist(lapply(seq_along(s), function(i) Sp[[s[i]]][, vid := i])); if (uniqueN(d[month %in% PRE, vid]) < 2) return(NULL)
    rbind(index_norm(fe_index(d, "p5"), PRE)[, cur := "MMK"], index_norm(fe_index(d, "p5_usd"), PRE)[, cur := "USD"])[, b := b] })) }
fm_series <- function(D, BB, lab) { x <- rbind(index_norm(fe_index(D, "p5"), PRE)[, cur := "MMK"], index_norm(fe_index(D, "p5_usd"), PRE)[, cur := "USD"])
  x <- merge(x, BB[, .(lo = qlo(idx), hi = qhi(idx), reps = .N), by = .(month, cur)], by = c("month", "cur"), all.x = TRUE)
  merge(x, D[, .(pre_markets_complete = uniqueN(vendor_id)), by = month], by = "month")[order(cur, month)][, series := lab] }
set.seed(ST_SEED + 1)                                       # module S1 stream
BFM <- fm_boot(FMD); FMI <- fm_series(FMD, BFM, "fixed-market (pre-takeover markets), market + month effects")
FMDx <- FMD[admin1_cmp != "MMR012"]; BFMx <- fm_boot(FMDx); FMIx <- fm_series(FMDx, BFMx, "fixed-market excluding Rakhine")
FSD <- SMW[geo %in% FIXS & !is.na(p5)]
fs_point <- function(D, v) { x <- as.data.table(fe_level(D$geo, D$month, D[[v]])); b <- mean(log(x$level[x$month %in% PRE])); x[, idx := exp(log(level) - b)][] }
S_w <- psa_setup(as.data.frame(WQ), fx_alt, MHWS_W, min_n = MIN_QUOTES_STATE)
b0w <- psa_draw(S_w, PAR_BASE); stopifnot(max(abs(merge(b0w[n_groups == 5, .(geo, month, a = partial_cost_mmk)], SMW[!is.na(p5), .(geo, month, p5)], by = c("geo", "month"))[, a - p5])) < 1e-6)
BFS <- rbindlist(lapply(seq_len(N_BOOT), function(b) { x <- psa_draw(S_w, PAR_BASE, boot = TRUE)[n_groups == 5 & geo %in% FIXS, .(geo, month, p5 = partial_cost_mmk)]
  x <- merge(x, as.data.table(FX)[, .(month, fx)], by = "month")[, p5_usd := p5 / fx]
  rbind(fs_point(x, "p5")[, cur := "MMK"], fs_point(x, "p5_usd")[, cur := "USD"])[, b := b] }))
FSI <- rbind(fs_point(FSD, "p5")[, cur := "MMK"], fs_point(FSD, "p5_usd")[, cur := "USD"])
FSI <- merge(FSI, BFS[, .(lo = qlo(idx), hi = qhi(idx), reps = .N), by = .(month, cur)], by = c("month", "cur"), all.x = TRUE)
FSI <- merge(FSI, COV[, .(month, fixed_states_complete)], by = "month")[order(cur, month)][, series := "fixed-state, state + month effects"]
AMD <- MK[!is.na(p5)][, vid := vendor_id]                   # all market-months with a complete basket (pass-through index, section 3)
AMI <- rbind(index_norm(fe_index(AMD, "p5"), PRE)[, cur := "MMK"], index_norm(fe_index(AMD, "p5_usd"), PRE)[, cur := "USD"])[, series := "all markets, market + month effects"]
IDX <- rbindlist(list(FMI[, .(series, cur, month, index = idx, lo, hi, units = pre_markets_complete)], FMIx[, .(series, cur, month, index = idx, lo, hi, units = pre_markets_complete)],
                      FSI[, .(series, cur, month, index = idx, lo, hi, units = fixed_states_complete)]), fill = TRUE)
IDX <- merge(IDX, as.data.table(FX)[, .(month, fx, fx_flag)], by = "month", all.x = TRUE)[order(series, cur, month)]
IDX[, fx_index := fx / mean(as.data.table(FX)[month %in% PRE, fx])]
# period means of the monthly index (bootstrap over the same replicates)
PER <- function(m) fcase(m %in% PRE, "0 Jul 2020-Jan 2021", m <= "2021-12", "1 Feb-Dec 2021", m <= "2022-12", "2022", m <= "2023-12", "2023", m <= "2024-12", "2024", m <= "2025-12", "2025", default = "2026 (Jan-Jul)")
per_sum <- function(Pt, Bt, lab) { a <- Pt[, .(est = mean(idx)), by = .(cur, per = PER(month))]; bb <- Bt[, .(v = mean(idx)), by = .(cur, b, per = PER(month))][, .(lo = qlo(v), hi = qhi(v)), by = .(cur, per)]
  merge(a, bb, by = c("cur", "per"))[, series := lab] }
PERS <- rbind(per_sum(FMI, BFM, "fixed-market"), per_sum(FMIx, BFMx, "fixed-market excl. Rakhine"))
for (yy in c("2022", "2023", "2024", "2025", "2026 (Jan-Jul)")) with(PERS[series == "fixed-market" & cur == "USD" & per == yy],
  { yy <- sub(" \\(Jan-Jul\\)", "_janjul", yy); add_num(paste0("wfp_fixed_market_usd_", yy), est, "ratio to Jul 2020-Jan 2021", length(FIXM), sprintf("WFP five-group cost in US dollars (parallel rate), fixed markets, mean monthly index in %s", yy), "3.2; Discussion; Table 2")
    add_num(paste0("wfp_fixed_market_usd_", yy, "_lo"), lo, "ratio", N_BOOT, "lower 95% limit, market-cluster bootstrap", "3.2; Table 2")
    add_num(paste0("wfp_fixed_market_usd_", yy, "_hi"), hi, "ratio", N_BOOT, "upper 95% limit, market-cluster bootstrap", "3.2; Table 2") })
add_num("wfp_fixed_market_usd_2024_excl_rakhine", PERS[series == "fixed-market excl. Rakhine" & cur == "USD" & per == "2024", est], "ratio to Jul 2020-Jan 2021", uniqueN(FMDx$vendor_id),
  "WFP five-group cost in US dollars, fixed markets outside Rakhine, mean monthly index in 2024", "3.2")
add_num("wfp_fixed_markets_excl_rakhine", uniqueN(FMDx$vendor_id), "markets", "", "fixed markets outside Rakhine", "Figure 2")
# Kyat cost Sep 2025 / Jan 2022 on the fixed-market index (bootstrap ratio of the two monthly index values)
ratio_from <- function(Pt, Bt, m0, m1, cc = "MMK") { e <- Pt[cur == cc & month == m1, idx] / Pt[cur == cc & month == m0, idx]
  bb <- Bt[cur == cc & month %in% c(m0, m1)]; bb <- dcast(bb, b ~ month, value.var = "idx"); r <- bb[[m1]] / bb[[m0]]; c(e, qlo(r), qhi(r)) }
r_fm <- ratio_from(FMI[, .(cur, month, idx)], BFM, "2022-01", "2025-09")
add_num("wfp_fixed_market_kyat_sep25_jan22", r_fm[1], "ratio", length(FIXM), "WFP five-group cost in kyat, fixed-market index, September 2025 / January 2022", "3.2; Table 2")
add_num("wfp_fixed_market_kyat_sep25_jan22_lo", r_fm[2], "ratio", N_BOOT, "lower 95% limit, market-cluster bootstrap", "3.2; Table 2")
add_num("wfp_fixed_market_kyat_sep25_jan22_hi", r_fm[3], "ratio", N_BOOT, "upper 95% limit, market-cluster bootstrap", "3.2; Table 2")
add_num("parallel_rate_sep25_jan22_monthly", FX$fx[FX$month == "2025-09"] / FX$fx[FX$month == "2022-01"], "ratio", 2, "monthly parallel rate, September 2025 / January 2022", "3.2")
# RNG BURN: S1 next bootstrapped an all-market index ratio (Sep 2025 / Jan 2022, 179 markets; not reported). Its N_BOOT market draws are
# reproduced so that the MHWS vendor draws below use the same random numbers as the original module S1 run.
AMx <- AMD[month >= "2022-01" & month <= "2025-09"]; am_n <- uniqueN(AMx$vendor_id)
for (b in seq_len(N_BOOT)) invisible(sample.int(am_n, am_n, TRUE))
# MHWS six-group cost, round 9 (Sep 2025) / round 1 (Jan 2022), mean over the states priced in both rounds, vendor bootstrap (frozen engine)
S_m <- psa_setup(as.data.frame(prices %>% filter(source == "MHWS")), fx_alt, MHWS_W, min_n = MIN_QUOTES_STATE)
DM <- rbindlist(lapply(seq_len(N_BOOT), function(b) psa_draw(S_m, PAR_BASE, boot = TRUE)[, .(geo, month, cohd_mmk, partial_cost_mmk, cost_Fruits, cohd_usd)][, b := b]))
MHC <- as.data.table(cohd_state)[source == "MHWS", .(geo, month, cohd_mmk, cohd_usd, fx, cost_Fruits, partial_cost_mmk)]
ss <- intersect(MHC[month == "2022-01" & !is.na(cohd_mmk), geo], MHC[month == "2025-09" & !is.na(cohd_mmk), geo])
mr <- function(D, v = "cohd_mmk") D[geo %in% ss & month == "2025-09", mean(get(v))] / D[geo %in% ss & month == "2022-01", mean(get(v))]
mh_b <- DM[, .(r = mr(.SD)), by = b]$r; mh_usd_b <- DM[, .(r = mr(.SD, "cohd_usd")), by = b]$r
fxw <- read_csv(file.path(PATH_FX, "mhws_round_fx.csv"), show_col_types = FALSE)
add_num("mhws_kyat_r9_r1", mr(MHC), "ratio", length(ss), "MHWS six-group HDB cost in kyat, round 9 (Sep 2025) / round 1 (Jan 2022), mean over the states priced in both", "Abstract; 3.2; Table 2; Figure 2d")
add_num("mhws_kyat_r9_r1_lo", qlo(mh_b[is.finite(mh_b)]), "ratio", N_BOOT, "lower 95% limit, vendor bootstrap", "3.2; Table 2")
add_num("mhws_kyat_r9_r1_hi", qhi(mh_b[is.finite(mh_b)]), "ratio", N_BOOT, "upper 95% limit, vendor bootstrap", "3.2; Table 2")
add_num("mhws_states_r1_r9", length(ss), "states", length(ss), "MHWS states with a complete basket in rounds 1 and 9", "3.2; Table 1; Table 2")
add_num("mhws_usd_r9_r1", mr(MHC, "cohd_usd"), "ratio", length(ss), "MHWS six-group HDB cost in US dollars (fielding-window parallel rate), round 9 / round 1", "Abstract; 3.2; Table 2")
add_num("mhws_usd_r9_r1_lo", qlo(mh_usd_b), "ratio", N_BOOT, "lower 95% limit, vendor bootstrap", "3.2; Table 2")
add_num("mhws_usd_r9_r1_hi", qhi(mh_usd_b), "ratio", N_BOOT, "upper 95% limit, vendor bootstrap", "3.2; Table 2")
add_num("parallel_rate_fielding_r9_r1", fxw$fx_window_mean[9] / fxw$fx_window_mean[1], "ratio", 2, "parallel rate averaged over the fielding windows, round 9 / round 1", "Abstract; 3.2; Table 2")
add_num("mhws_kyat_r9_r1_about", mr(MHC), "ratio", length(ss), "the diet cost about 2.4 times as many kyat in 2025 as in early 2022 (same quantity as mhws_kyat_r9_r1)", "Discussion")

# Reconciliation of the WFP and MHWS dollar series on the states priced by both (point estimates are what the text quotes).
# Unit = state x MHWS round; WFP = mean of monthly state five-group cost over the round's fielding window (USD at each month's rate);
# geometric mean over the states priced by both sources in both rounds.
WW <- rbindlist(lapply(seq_len(nrow(MHWS_W)), function(r) SMW[!is.na(p5) & month >= MHWS_W$from[r] & month <= MHWS_W$to[r],
  .(wfp_months = .N, w_usd = mean(p5_usd)), by = geo][, round := MHWS_W$round[r]]))
MHB <- as.data.table(cohd_state)[source == "MHWS" & !is.na(cohd_mmk), .(geo, month, m_usd = cohd_usd)][, round := match(month, MHWS_MONTHS)]
RC <- merge(WW, MHB, by = c("geo", "round"))
gm <- function(x) exp(mean(log(x)))
rc_pair_pt <- function(r0, r1, col) { g0 <- intersect(RC[round == r0, geo], RC[round == r1, geo]); a <- RC[geo %in% g0 & round %in% c(r0, r1)]
  c(gm(a[round == r1][[col]]) / gm(a[round == r0][[col]]), length(g0)) }
for (rr in list(c(7, 9), c(7, 8))) for (cc in list(c("w_usd", "wfp"), c("m_usd", "mhws"))) { r <- rc_pair_pt(rr[1], rr[2], cc[1])
  add_num(sprintf("reconcile_%s_usd_r%d_r%d", cc[2], rr[2], rr[1]), r[1], "ratio", r[2], sprintf("%s dollar cost, round %d / round %d, states priced by both sources in both rounds (geometric mean; WFP averaged over the MHWS fielding window)", toupper(cc[2]), rr[2], rr[1]), "3.2") }
# Same foods in both sources, change round 7 -> 8 in dollars (state item medians, 3-quote rule, rice varieties not collapsed)
ai <- as.data.table(aggregate_prices(rbind(as.data.frame(WQ)[, c("source", "admin1_cmp", "month", "item", "hdb_group", "kcal_per_kg_ap", "vendor_id", "price_per_kg")],
  as.data.frame(prices %>% filter(source == "MHWS") %>% select(source, admin1_cmp, month, item, hdb_group, kcal_per_kg_ap, vendor_id, price_per_kg))), "admin1_cmp", MIN_QUOTES_STATE, staple_rule = "strict", collapse_rice = FALSE))
PAIRS <- data.table(m_item = c("rice", "onion", "egg", "pulses", "cooking_oil"), w_item = c("rice", "onion", "egg", "pulses", "palm_oil"))
iw <- rbindlist(lapply(seq_len(nrow(MHWS_W)), function(r) ai[source == "WFP" & month >= MHWS_W$from[r] & month <= MHWS_W$to[r]][as.data.table(FX), on = "month", nomatch = 0][, .(pw = mean(price_per_kg / fx)), by = .(geo, item)][, round := r]))
im <- ai[source == "MHWS"][, round := match(month, MHWS_MONTHS)][as.data.table(fxw)[, .(round, fxw = fx_window_mean)], on = "round", nomatch = 0][, .(geo, item, round, pm = price_per_kg / fxw)]
ITM <- rbindlist(lapply(seq_len(nrow(PAIRS)), function(i) merge(im[item == PAIRS$m_item[i], .(geo, round, pm)], iw[item == PAIRS$w_item[i], .(geo, round, pw)], by = c("geo", "round"))[, item := PAIRS$m_item[i]]))
a78 <- ITM[round %in% c(7, 8)]; a78 <- a78[a78[, .N, by = .(geo, item)][N == 2], on = .(geo, item)]
ITC <- a78[, .(states = uniqueN(geo), mhws_usd_change_pct = 100 * (gm(pm[round == 8]) / gm(pm[round == 7]) - 1), wfp_usd_change_pct = 100 * (gm(pw[round == 8]) / gm(pw[round == 7]) - 1)), by = item]
for (i in seq_len(nrow(ITC))) with(ITC[i], { add_num(paste0("same_food_r7_r8_wfp_", item), wfp_usd_change_pct, "% change", states, sprintf("WFP dollar price of %s, round 7 -> 8, same states (supports 'prices of the same foods were broadly similar')", item), "3.2")
  add_num(paste0("same_food_r7_r8_mhws_", item), mhws_usd_change_pct, "% change", states, sprintf("MHWS dollar price of %s, round 7 -> 8, same states", item), "3.2") })

# ==== 2. Affordability by round and season, like-season changes, trend, price-versus-income split (Figure 2, Extended Data Table 1, Supplementary Materials 3a, 3b, 3c) =====
# Module S2. Unit: MHWS households in the frozen affordability sample (HH_AFF); a person is unable to afford the diet when the HDB
# cost for all household members (HDB energy equivalents) exceeds household income net of the 2017 non-food line (MLCS adult equivalents);
# population weights. Joint bootstrap: cost draw b (MHWS vendors resampled within state-round, section 1) x household resample within
# state-round. Two-factor Shapley split of a change into a diet-cost part and an income part, with the parallel exchange rate as deflator.
DM <- DM[b <= N_BOOT]; NB <- min(N_BOOT, max(DM$b))
C0 <- as.data.table(cohd_state)[source == "MHWS" & !is.na(cohd_mmk), .(geo, round = match(month, MHWS_MONTHS), cost = cohd_mmk)]
CB <- DM[!is.na(cohd_mmk) & b <= NB, .(geo, round = match(month, MHWS_MONTHS), b, cost = cohd_mmk)]
CBL <- split(CB, by = "b")
HS <- as.data.table(HH_AFF)[, .(round, hhid, geo = admin1_cmp, urban = urban_rural, size_cl, e = e_hdb, a = ae_mlcs, e_ratio, ae_ratio,
  y = income_total_mmk / 30.4, y_norem = (income_total_mmk - remit_mmk_month) / 30.4, rem = remit_mmk_month, w = hhweight * hhsize, wh = hhweight)]
HS <- merge(HS, data.table(round = INFL$round, nf = INFL$nonfood_line_cpi), by = "round")
DEF <- data.table(round = 1:9, cpi = INFL$cpi_general_ratio, fx = fxw$fx_window_mean)     # deflators by round (fielding-window means)
HS <- HS[order(round, geo)]; HS[, row := .I]
GRP <- HS[, .(first = min(row), m = .N), by = .(round, geo)]
hh_mult_all <- function() tabulate(rep(GRP$first, GRP$m) + floor(runif(sum(GRP$m)) * rep(GRP$m, GRP$m)), nbins = nrow(HS))
crit_ok <- function(rule, cst, e, y, nf, a, k) switch(rule, nonfood = cst * e > k * (y - nf * a), fs52 = cst * e > 0.52 * k * y, inc100 = cst * e > k * y)
share <- function(idx, cmap, k = 1, rule = "nonfood", mult = NULL, yv = "y", wcol = "w") {
  d <- HS[idx]; cst <- cmap[d$geo]; ok <- !is.na(cst); wt <- d[[wcol]] * (if (is.null(mult)) 1 else mult[idx]) * ok
  ind <- crit_ok(rule, cst, d$e, d[[yv]], d$nf, d$a, k); ind[!ok] <- FALSE; sum(wt * ind) / sum(wt) }
cmap_of <- function(C, r, states) { x <- C[round == r & geo %in% states]; setNames(x$cost, x$geo) }
shapley <- function(r0, r1, defl, states, C, mult = NULL, rule = "nonfood", sel = NULL, yv = "y", wcol = "w") {
  k <- DEF[[defl]][r1] / DEF[[defl]][r0]
  i0 <- HS[round == r0 & geo %in% states, row]; i1 <- HS[round == r1 & geo %in% states, row]
  if (!is.null(sel)) { i0 <- intersect(i0, sel); i1 <- intersect(i1, sel) }
  c0 <- cmap_of(C, r0, states); c1 <- cmap_of(C, r1, states)
  s00 <- share(i0, c0, 1, rule, mult, yv, wcol); s11 <- share(i1, c1, 1, rule, mult, yv, wcol)
  s10 <- share(i0, c1, k, rule, mult, yv, wcol)            # round-0 households, round-1 diet cost; their incomes and non-food line scaled by k
  s01 <- share(i1, c0 * k, 1, rule, mult, yv, wcol)        # round-1 households, round-0 diet cost scaled by k
  c(share0 = s00, share1 = s11, change = s11 - s00, cost = 0.5 * ((s10 - s00) + (s11 - s01)), income = 0.5 * ((s01 - s00) + (s11 - s10)), k = k)
}
common <- function(r0, r1) intersect(C0[round == r0, geo], C0[round == r1, geo])
wr <- sapply(2:9, function(r) { s <- common(1, r); share(HS[round == r & geo %in% s, row], cmap_of(C0, r, s)) }); WORST <- (2:9)[which.max(wr)]   # highest round
SEASON <- c(`1` = "post-harvest dry (Dec-Feb)", `2` = "hot, pre-monsoon (Mar-Jun)", `3` = "monsoon, lean (Jul-Nov)", `4` = "main harvest (Oct-Dec)", `5` = "hot, pre-monsoon (Mar-Jun)",
            `6` = "monsoon, lean (Jul-Nov)", `7` = "hot, pre-monsoon (Mar-Jun)", `8` = "main harvest (Oct-Dec)", `9` = "monsoon, lean (Jul-Nov)")
# Reported specifications: round 1 -> 9 and the seven pairs of rounds fielded in the same season, all states priced in both rounds, all
# households, headline rule, parallel-rate deflator (the change itself does not depend on the deflator).
SPECS <- c(list(list(r0 = 1, r1 = 9)), lapply(list(c(2, 7), c(2, 5), c(5, 7), c(4, 8), c(3, 9), c(6, 9), c(3, 6)), function(p) list(r0 = p[1], r1 = p[2])))
for (i in seq_along(SPECS)) SPECS[[i]]$states <- common(SPECS[[i]]$r0, SPECS[[i]]$r1)
# RNG BURN: S2 also resampled panel households (same household and state in both rounds) as units within state in eleven unreported
# panel specifications (rounds 1-9, 1-6 and nine season pairs, CPI deflator). Their draws are reproduced in the same order.
PANEL_PAIRS <- list(c(1, 9), c(1, WORST), c(2, 7), c(2, 5), c(5, 7), c(4, 8), c(3, 9), c(6, 9), c(3, 6), c(1, 8), c(1, 4))
PANEL_N <- lapply(PANEL_PAIRS, function(rr) { p <- merge(HS[round == rr[1], .(hhid, geo)], HS[round == rr[2], .(hhid, geo)], by = c("hhid", "geo"))
  sel <- HS[(round %in% rr) & paste(hhid, geo) %in% paste(p$hhid, p$geo), row]; unique(HS[sel, .(hhid, geo)])[, .N, by = geo]$N })
burn_panel <- function() for (ns in PANEL_N) for (n in ns) invisible(sample.int(n, n, TRUE))
point <- rbindlist(lapply(seq_along(SPECS), function(i) { sp <- SPECS[[i]]; as.data.table(as.list(shapley(sp$r0, sp$r1, "fx", sp$states, C0)))[, spec := i] }))
FIX9 <- Reduce(intersect, lapply(1:9, function(r) C0[round == r, geo]))     # states priced in all nine rounds
round_q <- function(C, mult) rbindlist(lapply(1:9, function(r) { s <- C[round == r, geo]; cm_ <- cmap_of(C, r, s); i <- HS[round == r & geo %in% s, row]; i9 <- HS[round == r & geo %in% FIX9, row]
  d <- HS[i]; ratio <- d$y / (cm_[d$geo] * d$e); w <- d$w * (if (is.null(mult)) 1 else mult[i]); o <- order(ratio); med <- ratio[o][which(cumsum(w[o]) >= sum(w) / 2)[1]]
  data.table(round = r, share_all = share(i, cm_, 1, "nonfood", mult), share_fixed = share(i9, cmap_of(C, r, FIX9), 1, "nonfood", mult), income_to_diet_median = med) }))
RQ0 <- round_q(C0, NULL)
set.seed(ST_SEED + 2)                                       # module S2 stream
boot <- vector("list", NB); RQB <- vector("list", NB)
for (b in seq_len(NB)) {
  mu <- hh_mult_all(); Cb <- CBL[[as.character(b)]]
  RQB[[b]] <- round_q(Cb, mu)[, b := b]
  boot[[b]] <- rbindlist(lapply(seq_along(SPECS), function(i) { sp <- SPECS[[i]]; as.data.table(as.list(shapley(sp$r0, sp$r1, "fx", sp$states, Cb, mu)))[, spec := i] }))[, b := b]
  burn_panel()
}
BT <- rbindlist(boot)
lab <- rbindlist(lapply(seq_along(SPECS), function(i) { sp <- SPECS[[i]]; data.table(spec = i, r0 = sp$r0, r1 = sp$r1, states = length(sp$states),
  hh0 = length(HS[round == sp$r0 & geo %in% sp$states, row]), hh1 = length(HS[round == sp$r1 & geo %in% sp$states, row])) }))
DEC <- lab[point, on = "spec"][BT[, .(change_lo = qlo(change), change_hi = qhi(change), cost_lo = qlo(cost), cost_hi = qhi(cost), income_lo = qlo(income), income_hi = qhi(income)), by = spec], on = "spec"]
# RNG BURN: S2 then bootstrapped sample- and needs-composition components for rounds 1 -> 9 and 1 -> 6 (not reported): one household
# resample per replicate each.
for (k in seq_len(2 * NB)) invisible(runif(sum(GRP$m)))
RNG_AFTER_S2 <- .Random.seed                                 # the remittance estimates (section 4) continue this stream
# Season model: national round quantities ~ season effects + linear trend (years); total SE = residual (4 df) and bootstrap variance
RQB <- rbindlist(RQB)
RQ <- merge(RQ0, RQB[, .(share_all_lo = qlo(share_all), share_all_hi = qhi(share_all), share_fixed_lo = qlo(share_fixed), share_fixed_hi = qhi(share_fixed),
  ratio_lo = qlo(income_to_diet_median), ratio_hi = qhi(income_to_diet_median)), by = round], by = "round")
RQ[, `:=`(month = MHWS_MONTHS[round], from = MHWS_W$from[round], to = MHWS_W$to[round], season = SEASON[as.character(round)], fixed_states = length(FIX9))]
tyear <- as.numeric(as.Date(paste0(MHWS_MONTHS, "-15")) - as.Date("2022-01-15")) / 365.25
seas_fit <- function(y) { sc <- factor(SEASON); X <- model.matrix(~ sc + tyear); f <- lm.fit(X, y); c(trend = unname(f$coefficients["tyear"]), resid_sd = sqrt(sum(f$residuals^2) / (9 - ncol(X)))) }
lin_fit <- function(y) unname(coef(lm(y ~ tyear))[2])
TR <- rbindlist(lapply(c("share_all", "share_fixed", "income_to_diet_median"), function(v) {
  e <- seas_fit(RQ0[[v]]); bb <- RQB[, .(tr = seas_fit(get(v))[["trend"]], tr_lin = lin_fit(get(v))), by = b]
  X <- model.matrix(~ factor(SEASON) + tyear); se_m <- e[["resid_sd"]] * sqrt(solve(crossprod(X))["tyear", "tyear"]); se_tot <- sqrt(se_m^2 + var(bb$tr))
  data.table(measure = v, trend_per_year_season_adjusted = e[["trend"]], total_lo = e[["trend"]] - qt(0.975, 4) * se_tot, total_hi = e[["trend"]] + qt(0.975, 4) * se_tot,
             trend_per_year_no_season = lin_fit(RQ0[[v]]), nos_lo = qlo(bb$tr_lin), nos_hi = qhi(bb$tr_lin)) }))
# States and households per round on all priced states (the frozen national series; equal to check 0c)
NRS <- UNAFF_N %>% select(round, households, states)

# ---- 2.1 Numbers ---------------------------------------------------------------------------------------------------------------------
add_num("share_unaff_min_round", 100 * min(RQ$share_all), "%", "9 rounds", "lowest round share of people unable to afford the diet, all priced states (round 1)", "Abstract")
add_num("share_unaff_max_round", 100 * max(RQ$share_all), "%", "9 rounds", "highest round share unable to afford the diet, all priced states", "Abstract; 3.1")
for (r in 1:9) with(RQ[round == r], {
  add_num(sprintf("share_unaff_r%d", r), 100 * share_all, "%", sprintf("%d states; %s households", NRS$states[r], NRS$households[r]), sprintf("share unable to afford the diet, round %d, all priced states", r), if (r %in% c(1, 6, 9)) "3.1; Table 2; SM2a" else "SM2a")
  add_num(sprintf("share_unaff_r%d_lo", r), 100 * share_all_lo, "%", NB, "lower 95% limit, joint vendor x household bootstrap", "3.1; Table 2")
  add_num(sprintf("share_unaff_r%d_hi", r), 100 * share_all_hi, "%", NB, "upper 95% limit, joint vendor x household bootstrap", "3.1; Table 2")
  add_num(sprintf("households_r%d_aff", r), NRS$households[r], "households", "", sprintf("households in the affordability sample, round %d, all priced states", r), "Table 2; SM2a")
  add_num(sprintf("states_r%d_aff", r), NRS$states[r], "states", "", sprintf("states with a complete basket, round %d", r), "Table 2; SM2a") })
add_num("share_unaff_later_rounds_min", 100 * min(RQ$share_all[RQ$round > 1]), "%", "rounds 2-9", "lowest share in rounds 2-9", "3.1")
add_num("worst_round", WORST, "round", "", "round with the highest share unable to afford (states common with round 1)", "Table 2")
add_num("fixed_states_all_rounds", length(FIX9), "states", "", "states priced in all nine rounds (fixed set in Figure 1, SM2a, SM4, SM5)", "Figure 1 note; Figure 3 note; SM notes")
with(TR[measure == "share_all"], { add_num("trend_season_adjusted", 100 * trend_per_year_season_adjusted, "points a year", "9 rounds", "season-adjusted linear trend in the share unable to afford, all priced states", "Abstract; 2.6; 3.1; Table 2")
  add_num("trend_season_adjusted_lo", 100 * total_lo, "points a year", "9 rounds", "lower 95% limit, t(4), residual and bootstrap variance", "Abstract; 3.1; Table 2")
  add_num("trend_season_adjusted_hi", 100 * total_hi, "points a year", "9 rounds", "upper 95% limit", "Abstract; 3.1; Table 2") })
pair_key <- function(r0, r1) sprintf("r%d_r%d", r0, r1)
for (i in seq_len(nrow(DEC))) with(DEC[i], {
  kk <- pair_key(r0, r1); nn <- sprintf("%d states; %d households", states, hh0 + hh1)
  add_num(paste0("change_", kk), 100 * change, "points", nn, sprintf("change in the share unable to afford, round %d -> %d, states priced in both rounds", r0, r1), "3.1; Table 2; SM2b")
  add_num(paste0("change_", kk, "_lo"), 100 * change_lo, "points", NB, "lower 95% limit", "3.1; Table 2; SM2b"); add_num(paste0("change_", kk, "_hi"), 100 * change_hi, "points", NB, "upper 95% limit", "3.1; Table 2; SM2b")
  add_num(paste0("costpart_fx_", kk), 100 * cost, "points", nn, sprintf("diet-cost part of the change, round %d -> %d, parallel-rate deflator (Shapley)", r0, r1), "3.1")
  add_num(paste0("costpart_fx_", kk, "_lo"), 100 * cost_lo, "points", NB, "lower 95% limit", "3.1"); add_num(paste0("costpart_fx_", kk, "_hi"), 100 * cost_hi, "points", NB, "upper 95% limit", "3.1")
  add_num(paste0("incomepart_fx_", kk), 100 * income, "points", nn, sprintf("income part of the change, round %d -> %d, parallel-rate deflator (Shapley)", r0, r1), "3.1")
  add_num(paste0("incomepart_fx_", kk, "_lo"), 100 * income_lo, "points", NB, "lower 95% limit", "3.1"); add_num(paste0("incomepart_fx_", kk, "_hi"), 100 * income_hi, "points", NB, "upper 95% limit", "3.1")
  add_num(paste0("states_", kk), states, "states", "", sprintf("states priced in rounds %d and %d", r0, r1), "3.1; Table 2; SM2b")
  add_num(paste0("households_", kk), hh0 + hh1, "households", "", sprintf("households pooled over rounds %d and %d", r0, r1), "Table 1; Table 2") })
add_num("households_r1_14states", DEC[r0 == 1 & r1 == 9, hh0], "households", "", "households in round 1 on the 14 states priced in rounds 1 and 9", "Table 1")
add_num("households_r9_14states", DEC[r0 == 1 & r1 == 9, hh1], "households", "", "households in round 9 on the 14 states priced in rounds 1 and 9", "Table 1")

# ---- 2.2 Supplementary Materials 2a and 2b -------------------------------------------------------------------------------------------
SEAS_PUB <- c("post-harvest dry (Dec-Feb)" = "Post-harvest dry", "hot, pre-monsoon (Mar-Jun)" = "Hot, pre-monsoon", "monsoon, lean (Jul-Nov)" = "Monsoon", "main harvest (Oct-Dec)" = "Main harvest")
FIELD <- setNames(mapply(fielding_lab, MHWS_W$from, MHWS_W$to), MHWS_W$round); SEAS <- setNames(SEAS_PUB[SEASON], 1:9)
abbr <- function(...) { p <- list(...); p <- p[order(tolower(sapply(p, `[`, 1)))]; paste0("Abbreviations: ", paste(sapply(p, function(z) paste0(z[1], ", ", z[2])), collapse = "; "), ".") }
AB <- list(CI = c("CI", "confidence interval"), HDB = c("HDB", "Healthy Diet Basket"), MHWS = c("MHWS", "Myanmar Household Welfare Survey"), WFP = c("WFP", "World Food Programme"),
           JMMI = c("JMMI", "Joint Market Monitoring Initiative"), BH = c("BH", "Benjamini–Hochberg"), ACLED = c("ACLED", "Armed Conflict Location & Event Data"), SE = c("SE", "standard error"))
abA <- function(...) do.call(abbr, unname(AB[c(...)]))
SRC_WFP <- "WFP market monitoring, July 2020 to July 2026"; SRC_MHWS <- "MHWS rounds 1 to 9, December 2021 to November 2025"; SRC_JMMI <- "JMMI, May 2025 to August 2026"
rows2a <- lapply(1:9, function(k) { r <- RQ[round == k]; c(as.character(k), FIELD[[k]], SEAS[[k]], as.character(NRS$states[k]), cnt(NRS$households[k]),
  ci(s6(r$share_all), s6(r$share_all_lo), s6(r$share_all_hi), 1, TRUE), ci(s6(r$share_fixed), s6(r$share_fixed_lo), s6(r$share_fixed_hi), 1, TRUE),
  ci(s6(r$income_to_diet_median), s6(r$ratio_lo), s6(r$ratio_hi), 2)) })
write_table("SM2a", c("Round", "Fielding months", "Season", "States", "Households", "Unable to afford, all priced states (%)", "Unable to afford, ten fixed states (%)", "Median income relative to diet cost"), rows2a,
  "Supplementary Material 2a. Share of people unable to afford the healthy diet, by survey round",
  c(abA("CI", "HDB", "MHWS"), sprintf("Source: authors' calculations from %s, with diet costs from MHWS vendor prices.", SRC_MHWS),
    paste0("Note: A person is counted as unable to afford the diet when household income, net of the 2017 national non-food poverty line, is below the cost of the HDB for all household members. Shares are weighted by population. ",
           sprintf("States and households refer to all states with a complete six-group basket in the round. The fixed set is the %d states priced in every round. ", length(FIX9)),
           "Median income relative to diet cost is the population-weighted median of household income net of non-food needs divided by household diet cost, on all priced states. Values in brackets are 95% CIs from ",
           sprintf("%d bootstrap replicates that resample vendors and households jointly.", NB))))
LIKE <- list(c(2, 5), c(5, 7), c(2, 7), c(4, 8), c(3, 6), c(6, 9), c(3, 9))
rows2b <- list(panel_row("A. Rounds fielded in the same season", 7))
for (p in LIKE) { r <- DEC[r0 == p[1] & r1 == p[2]]
  rows2b[[length(rows2b) + 1]] <- c(sprintf("Round %d to %d (%s to %s)", p[1], p[2], FIELD[[p[1]]], FIELD[[p[2]]]), SEAS[[p[1]]], as.character(r$states), sprintf("%s and %s", cnt(r$hh0), cnt(r$hh1)),
    num(100 * s6(r$share0), 1), num(100 * s6(r$share1), 1), ci(s6(r$change), s6(r$change_lo), s6(r$change_hi), 1, TRUE)) }
rows2b[[length(rows2b) + 1]] <- panel_row("B. Linear trend over the nine rounds (change per year)", 7)
lab2b <- list(share_all = c("Unable to afford, all priced states (points)", TRUE, 1), share_fixed = c(sprintf("Unable to afford, %d fixed states (points)", length(FIX9)), TRUE, 1),
              income_to_diet_median = c("Median income relative to diet cost (ratio)", FALSE, 3))
for (m in names(lab2b)) { t <- TR[measure == m]; pc <- as.logical(lab2b[[m]][2]); dd <- as.integer(lab2b[[m]][3])
  rows2b[[length(rows2b) + 1]] <- c(paste0(lab2b[[m]][1], ", season-adjusted"), "All", "", "", "", "", ci(s6(t$trend_per_year_season_adjusted), s6(t$total_lo), s6(t$total_hi), dd, pc))
  rows2b[[length(rows2b) + 1]] <- c(paste0(lab2b[[m]][1], ", ignoring season"), "All", "", "", "", "", ci(s6(t$trend_per_year_no_season), s6(t$nos_lo), s6(t$nos_hi), dd, pc)) }
write_table("SM2b", c("Rounds compared", "Season", "States", "Households, first and second round", "Unable to afford, first round (%)", "Unable to afford, second round (%)", "Change (points)"), rows2b,
  "Supplementary Material 2b. Change in the share unable to afford the diet between rounds fielded in the same season, and the season-adjusted trend",
  c(abA("CI", "MHWS"), sprintf("Source: authors' calculations from %s.", SRC_MHWS),
    paste0("Note: Panel A compares rounds fielded in the same season on the states priced in both rounds, so the shares in the first and second round can differ from Supplementary Material 2a. Changes are in percentage points with 95% ",
           sprintf("CIs from %d joint bootstrap replicates of vendors and households. Panel B regresses the nine round shares on season effects and a linear time trend (season-adjusted) or on the trend alone (ignoring season). ", NB),
           "The interval for the season-adjusted trend combines residual and bootstrap variance, and the interval for the trend ignoring season reflects bootstrap variance only. n = 9 rounds.")))

# ==== 3. Exchange rates and pass-through (Figure 3a-b, Supplementary Material 6) ===================================================
# Rates (module E1): official = Central Bank reference rate (World Bank real-time series); parallel = compiled mid rate.
# Pass-through, panel A (module S1, the estimate the text reports): item index = month effects from log price on market and month
# effects over all WFP markets, July 2020-July 2026 (five-group index = all-market index of section 1); dlog p_t on the current and six lagged
# dlog parallel rate (official rate standing in for July 2020-January 2021); cumulative sums with Newey-West (6 lags) SEs.
# Panel B (module E1, the two-rate model the text reports): both rates together, current and two lags, calendar-month effects,
# Newey-West (4 lags), December 2020-July 2026; item indices estimated on all years of WFP data.
FXR <- as.data.table(FXM)[month >= "2019-01" & month <= "2026-08"]
add_num("premium_feb2021", 100 * FXR[month == "2021-02", premium], "%", 1, "parallel premium over the official rate, February 2021 (first month observed)", "2.5")
add_num("premium_mar2021", 100 * FXR[month == "2021-03", premium], "%", 1, "parallel premium, March 2021", "2.5")
add_num("official_mean_from_aug2022", FXR[month >= "2022-08", mean(official)], "kyat per USD", FXR[month >= "2022-08", .N], "official reference rate, mean August 2022-August 2026 (held near 2,100)", "3.2")
add_num("premium_first_month_above_100", as.integer(gsub("-", "", FXR[premium > 1, month][1])), "yyyymm", "", "first month in which the parallel premium exceeded 100%", "3.2")
add_num("premium_peak", 100 * max(FXR$premium, na.rm = TRUE), "%", "", "highest parallel premium", "3.2")
add_num("premium_peak_month", as.integer(gsub("-", "", FXR[which.max(premium), month])), "yyyymm", "", "month of the highest parallel premium", "3.2")
add_num("fx_months_table1", FXR[!is.na(official), .N], "months", "", "months of exchange-rate data, January 2019-August 2026", "Table 1")
# Panel A
IT <- as.data.table(WQ)[, .(vendor_id, month, item, price_per_kg)][item != "salt"]
IXI <- rbindlist(lapply(sort(unique(IT$item)), function(k) { m <- feols(log(price_per_kg) ~ 1 | vendor_id + month, IT[item == k], warn = FALSE, notes = FALSE); f <- fixef(m)$month; data.table(item = k, month = names(f), l = as.numeric(f)) }))
IXI <- rbind(IXI, AMI[cur == "MMK", .(item = "five_group", month, l = log(idx))])
IXI <- merge(IXI, as.data.table(FX)[, .(month, lfx = log(fx))], by = "month")[order(item, month)]
pt_fit <- function(d, K = 6) {
  d <- copy(d)[order(month)]; d[, t := seq_len(.N)]; d[, dl := l - shift(l)]; d[, dfx := lfx - shift(lfx)]
  for (j in 1:K) d[, paste0("dfx", j) := shift(dfx, j)]
  f <- as.formula(paste("dl ~ dfx +", paste0("dfx", 1:K, collapse = " + ")))
  m <- lm(f, d); V <- sandwich::NeweyWest(m, lag = 6, prewhite = FALSE)
  cf <- coef(m); g <- grep("dfx", names(cf)); s <- sum(cf[g]); se <- sqrt(sum(V[g, g]))
  cum <- cumsum(cf[g]); sec <- sapply(seq_along(g), function(k) sqrt(sum(V[g[1:k], g[1:k]])))
  data.table(months = nobs(m), impact = cf["dfx"], impact_se = sqrt(V["dfx", "dfx"]), cum3 = cum[4], cum3_se = sec[4], cum6 = s, cum6_se = se, p_cum6_eq1 = 2 * pnorm(-abs((s - 1) / se)))
}
PT <- IXI[, pt_fit(.SD), by = item]
# Panel B
idx_of <- function(d, y = "lp", fe = "market") { m <- feols(as.formula(paste(y, "~ 1 |", fe, "+ month")), d, notes = FALSE); f <- fixef(m)$month; tibble(month = names(f), l = as.numeric(f)) }
w5 <- WFPI %>% filter(month >= "2020-07") %>% inner_join(fii %>% select(item, hdb_group, kcal_per_kg_ap), by = "item") %>% mutate(source = "WFP", vendor_id = market)
mk5 <- compute_cohd(aggregate_prices(w5, "market", 1))$baskets %>% filter(n_groups_present == 5) %>% transmute(market = geo, month, lp = log(partial_cost_mmk))
IDXE <- bind_rows(lapply(c("rice", "palm_oil", "onion"), function(k) idx_of(WFPI %>% filter(item == k) %>% mutate(lp = log(price_per_kg))) %>% mutate(item = k)), idx_of(mk5) %>% mutate(item = "five_group"))
fxs <- as_tibble(FXM) %>% transmute(month, le = log(spliced), lo = log(official), lp_ = log(parallel))
lc <- function(cf, V, nm) c(sum(cf[nm]), sqrt(sum(V[nm, nm])))
OVP <- bind_rows(lapply(c("five_group", "palm_oil", "rice", "onion"), function(k) {
  d <- IDXE %>% filter(item == k, month >= "2020-12", month <= "2026-07") %>% arrange(month) %>% left_join(fxs, by = "month") %>%
    mutate(dy = l - lag(l), dp = lp_ - lag(lp_), do = lo - lag(lo), dp1 = lag(dp), dp2 = lag(dp, 2), do1 = lag(do), do2 = lag(do, 2), moy = factor(substr(month, 6, 7))) %>% filter(!is.na(dp2), !is.na(dy))
  m <- lm(dy ~ dp + dp1 + dp2 + do + do1 + do2 + moy, d); V <- NeweyWest(m, lag = 4, prewhite = FALSE); cf <- coef(m)
  rp <- lc(cf, V, c("dp", "dp1", "dp2")); ro <- lc(cf, V, c("do", "do1", "do2"))
  tibble(item = k, rate = c("parallel", "official"), cumulative_0_2 = c(rp[1], ro[1]), se = c(rp[2], ro[2]), n_months = nrow(d)) }))
with(PT[item == "five_group"], { add_num("passthrough_6m_five_group", cum6, "elasticity", sprintf("%d monthly changes", months), "cumulative pass-through, parallel rate to the WFP five-group cost index, months 0-6", "3.2; Table 2; SM3")
  add_num("passthrough_6m_five_group_lo", cum6 - 1.96 * cum6_se, "elasticity", months, "lower 95% limit, Newey-West (6 lags)", "3.2; Table 2"); add_num("passthrough_6m_five_group_hi", cum6 + 1.96 * cum6_se, "elasticity", months, "upper 95% limit", "3.2; Table 2")
  add_num("passthrough_months", months, "monthly changes", "", "monthly changes in the pass-through regression", "3.2; Table 2") })
for (k in c("palm_oil", "onion", "rice")) add_num(paste0("passthrough_impact_", k), PT[item == k, impact], "elasticity", PT[item == k, months], sprintf("within-month pass-through (month 0), %s", k), "3.2")
for (rt in c("parallel", "official")) with(OVP %>% filter(item == "five_group", rate == rt), {
  add_num(paste0("passthrough_2rates_", rt), cumulative_0_2, "elasticity", sprintf("%d months", n_months), sprintf("cumulative pass-through over months 0-2 from the %s rate, both rates in one model, five-group cost", rt), "3.2; SM3")
  add_num(paste0("passthrough_2rates_", rt, "_lo"), cumulative_0_2 - 1.96 * se, "elasticity", n_months, "lower 95% limit, Newey-West (4 lags)", "3.2")
  add_num(paste0("passthrough_2rates_", rt, "_hi"), cumulative_0_2 + 1.96 * se, "elasticity", n_months, "upper 95% limit", "3.2") })
FOODL <- c(five_group = "Five-group cost", rice = "Rice", pulses = "Pulses", palm_oil = "Palm oil", onion = "Onion", tomato = "Tomato", egg = "Egg")
rows3 <- list(panel_row(paste0("A. Parallel rate alone, July 2020", EN, "July 2026"), 7))
for (k in c("five_group", "rice", "pulses", "palm_oil", "onion", "tomato", "egg")) { r <- PT[item == k][, lapply(.SD, function(x) if (is.numeric(x)) s6(x) else x)]
  rows3[[length(rows3) + 1]] <- c(FOODL[[k]], as.character(r$months), ci(r$impact, r$impact - 1.96 * r$impact_se, r$impact + 1.96 * r$impact_se), "",
    ci(r$cum3, r$cum3 - 1.96 * r$cum3_se, r$cum3 + 1.96 * r$cum3_se), ci(r$cum6, r$cum6 - 1.96 * r$cum6_se, r$cum6 + 1.96 * r$cum6_se), pval(r$p_cum6_eq1)) }
rows3[[length(rows3) + 1]] <- panel_row(paste0("B. Parallel and official rates in one model, December 2020", EN, "July 2026"), 7)
for (k in c("five_group", "rice", "palm_oil", "onion")) for (rt in c("parallel", "official")) { r <- OVP %>% filter(item == k, rate == rt)
  rows3[[length(rows3) + 1]] <- c(paste0(FOODL[[k]], ", ", rt, " rate"), as.character(r$n_months), "", ci(r$cumulative_0_2, r$cumulative_0_2 - 1.96 * r$se, r$cumulative_0_2 + 1.96 * r$se), "", "", "") }
write_table("SM3", c("Food", "Monthly changes", "Month 0", paste0("Months 0", EN, "2"), paste0("Months 0", EN, "3"), paste0("Months 0", EN, "6"), "p, pass-through equal to one at six months"), rows3,
  "Supplementary Material 3. Pass-through from the exchange rate to food prices, by food and horizon",
  c(abA("CI", "WFP"), sprintf("Source: authors' calculations from %s, the Central Bank reference rate as carried in the World Bank real-time series and the parallel rate compiled by the research team.", SRC_WFP),
    paste0("Note: Each food's price index is the set of month effects from a regression of log retail price on market and month effects over all WFP markets, so a market contributes only through its own price changes. ",
           "The five-group cost index is built the same way from market-months with all five food groups priced (no fruit). Entries are cumulative pass-through, the sum of the coefficients on the current and lagged monthly changes in the log ",
           "exchange rate up to the stated month, with 95% CIs from Newey–West standard errors. Panel A (main specification) uses the current and six lagged changes in the parallel rate, with the official rate standing in ",
           "for July 2020 to January 2021, and six lags in the Newey–West errors. Its p-value tests whether six-month pass-through equals one. Panel B (alternative specification) enters the current and two lagged changes of ",
           "both rates together with calendar-month effects and four lags in the Newey–West errors. The official rate barely moved after August 2022, so its coefficients are weakly identified. n is the number of monthly changes. ",
           "Estimates are associations, because the exchange rate and food prices respond to the same shocks.")))

# ==== 4. Wages, income sources and remittances (Figure 4, Supplementary Materials 8, 9a, 9b) ======================================
# ---- 4.1 Remittances on all households and the mechanical counterfactual (module S2, continuing its random-number stream) -----------------
# Remittance amounts from mhws_household_income.csv (01_harmonise_prices.R) (domestic and international, past three months, lakh answers x 100,000).
# hh_share = household-weighted share receiving any remittance; income_share = remittances / total income (household-weighted totals);
# counterfactual = population share unable to afford with income net of remittances minus the share with total income (behaviour held fixed).
assign(".Random.seed", RNG_AFTER_S2, envir = globalenv())
REMS <- rbindlist(lapply(1:9, function(r) { i <- HS[round == r, row]
  f <- function(m) c(hh_share = sum(HS$wh[i] * m[i] * (HS$rem[i] > 0)) / sum(HS$wh[i] * m[i]), pop_share = sum(HS$w[i] * m[i] * (HS$rem[i] > 0)) / sum(HS$w[i] * m[i]),
                     income_share = sum(HS$wh[i] * m[i] * HS$rem[i]) / sum(HS$wh[i] * m[i] * HS$y[i] * 30.4))
  e <- f(rep(1, nrow(HS))); bb <- t(replicate(NB, f(hh_mult_all())))
  data.table(round = r, households = length(i), measure = names(e), estimate = e, ci_lo = apply(bb, 2, qlo), ci_hi = apply(bb, 2, qhi)) }))
rem_cf <- function(r, C, m = NULL) { s <- C0[round == r, geo]; i <- HS[round == r & geo %in% s, row]; cm_ <- cmap_of(C, r, s)
  c(with = share(i, cm_, 1, "nonfood", m), without = share(i, cm_, 1, "nonfood", m, "y_norem")) }
REMCF <- rbindlist(lapply(c(1, WORST, 9), function(r) { e <- rem_cf(r, C0); bb <- t(sapply(seq_len(NB), function(b) { x <- rem_cf(r, CBL[[as.character(b)]], hh_mult_all()); x["without"] - x["with"] }))
  data.table(round = r, share_with = e[1], share_without = e[2], remittances_lower_share_by = e[2] - e[1], ci_lo = qlo(bb), ci_hi = qhi(bb)) }))
for (r in c(1, 9)) with(REMS[round == r & measure == "hh_share"], {
  add_num(sprintf("remit_share_hh_r%d", r), 100 * estimate, "%", sprintf("%d households", households), sprintf("households receiving any remittance, round %d, all households interviewed (household-weighted)", r), "Abstract; 3.3; Table 2; SM5a")
  add_num(sprintf("remit_share_hh_r%d_lo", r), 100 * ci_lo, "%", NB, "lower 95% limit, household bootstrap", "3.3; Table 2"); add_num(sprintf("remit_share_hh_r%d_hi", r), 100 * ci_hi, "%", NB, "upper 95% limit", "3.3; Table 2")
  add_num(sprintf("remit_households_r%d", r), households, "households", "", sprintf("households interviewed, round %d (remittance sample)", r), "Table 2") })
for (r in c(1, 9)) add_num(sprintf("remit_income_share_r%d", r), 100 * REMS[round == r & measure == "income_share", estimate], "%", REMS[round == r & measure == "income_share", households], sprintf("remittances as a share of total household income, round %d", r), "3.3")
add_num("remit_households_min", min(REMS$households), "households", "9 rounds", "fewest households per round in the remittance sample", "Table 1")
add_num("remit_households_max", max(REMS$households), "households", "9 rounds", "most households per round in the remittance sample", "Table 1")
with(REMCF[round == 9], { add_num("remit_cf_r9_all_states", 100 * remittances_lower_share_by, "points", sprintf("%d states; %d households", NRS$states[9], NRS$households[9]), "rise in the share unable to afford if remittance income were removed, round 9, all priced states", "Table 2; SM5a")
  add_num("remit_cf_r9_all_states_lo", 100 * ci_lo, "points", NB, "lower 95% limit, joint bootstrap", "Table 2"); add_num("remit_cf_r9_all_states_hi", 100 * ci_hi, "points", NB, "upper 95% limit", "Table 2") })

# ---- 4.2 Module E2: wages, income by source, remittances on the fixed states -----------------------------------------------------
# Wages: MHWS community-reported daily wages only (never joined with JMMI); 10% trimmed mean per state x round x type with at least 3 reports
# between 500 and 100,000 kyat; person-days of the HDB = wage / state HDB cost; median across the states with all four wage types in every
# round. Income by source: mean per person per day in person-days of the HDB, population-weighted. Bootstraps resample households within
# state and round, or wage reports within state x round x type (HDB cost held fixed), 200 replicates, seed 20261116.
grp <- EXPO_E %>% select(geo, conflict_group, geog, zone)
nfl <- tibble(round = INFL$round, nf_line = INFL$nonfood_line_cpi)
costM <- cohd_state %>% filter(source == "MHWS", !is.na(cohd_mmk)) %>% select(geo, month, cost = cohd_mmk)
SRC_E <- c("casual wage work", "salaried work", "own farm, livestock or fishing", "non-farm enterprise", "rent")
HE <- HH_AFF %>% select(round, month, hhid, geo = admin1_cmp, hhweight, hhsize, urban_rural, e_hdb, ae_mlcs, income_total_mmk, income_activity_mmk, remit_dom_3m, remit_int_3m, remit_mmk_month) %>%
  inner_join(costM, by = c("geo", "month")) %>% left_join(nfl, by = "round") %>% left_join(ACT %>% select(round, hhid, all_of(SRC_E)), by = c("round", "hhid")) %>% left_join(grp, by = "geo") %>%
  mutate(w = hhweight * hhsize, y_day = income_total_mmk / 30.4, unaff = cost * e_hdb > y_day - nf_line * ae_mlcs,
         unaff_norem = cost * e_hdb > (y_day - remit_mmk_month / 30.4) - nf_line * ae_mlcs,
         rem = remit_mmk_month > 0, rem_dom = remit_dom_3m > 0, rem_int = remit_int_3m > 0,
         `remittances, domestic` = remit_dom_3m / 3, `remittances, international` = remit_int_3m / 3)
stopifnot(all(abs(HE$income_activity_mmk - rowSums(as.matrix(HE[, SRC_E]))) < 0.5))
FIX <- HE %>% distinct(round, geo) %>% count(geo) %>% filter(n == 9) %>% pull(geo)          # states with an MHWS cost in all nine rounds
HF <- HE %>% filter(geo %in% FIX)
SOURCES <- c(SRC_E, "remittances, domestic", "remittances, international")
inc_tab <- function(d) bind_rows(lapply(SOURCES, function(s) { x <- d[[s]]; tibble(source = s, mean_pc_day_hdb_days = sum(d$w * x / 30.4 / d$hhsize / d$cost) / sum(d$w)) }),
  tibble(source = "total", mean_pc_day_hdb_days = sum(d$w * d$income_total_mmk / 30.4 / d$hhsize / d$cost) / sum(d$w)))
INC <- HF %>% group_by(round) %>% group_modify(~ inc_tab(.x) %>% mutate(households = nrow(.x), states = n_distinct(.x$geo))) %>% ungroup()
set.seed(FE_SEED)                                           # module E2 stream
boot_idx <- function(d) d %>% group_by(round, geo) %>% slice_sample(prop = 1, replace = TRUE) %>% ungroup()
chg2 <- function(d, a, b) { x <- inc_tab(d %>% filter(round == a)); y <- inc_tab(d %>% filter(round == b)); tibble(source = x$source, ra = x$mean_pc_day_hdb_days, rb = y$mean_pc_day_hdb_days) }
CH <- list()
# Pairs: rounds 2 -> 7 (April-June 2022 and 2024) and 4 -> 8 (October-December 2022 and 2024), fielded in the same season, and 1 -> 9 for
# reference; states with a cost in both rounds. The changes by violence tercile (low, middle, high) are computed only because they share
# this random-number stream; they are not reported.
for (pr in list(c(1, 9), c(4, 8), c(2, 7))) for (g in c("all", "low", "middle", "high")) {
  st <- HE %>% filter(round %in% pr) %>% distinct(round, geo) %>% count(geo) %>% filter(n == 2) %>% pull(geo)
  d <- HE %>% filter(round %in% pr, geo %in% st, g == "all" | conflict_group == g); e <- chg2(d, pr[1], pr[2])
  B <- replicate(FE_NB, { x <- chg2(boot_idx(d), pr[1], pr[2]); x$rb - x$ra })
  CH[[paste(pr[1], pr[2], g)]] <- e %>% mutate(r0 = pr[1], r1 = pr[2], group = g, households_a = sum(d$round == pr[1]), households_b = sum(d$round == pr[2]), states = n_distinct(d$geo),
    change_hdb_days = rb - ra, ci_lo = apply(B, 1, quantile, .025), ci_hi = apply(B, 1, quantile, .975))
}
CH <- bind_rows(CH) %>% filter(group == "all")
WT <- c(wage_constr_m_daily_community = "construction_male", wage_constr_f_daily_community = "construction_female", wage_ag_m_daily_community = "agriculture_male", wage_ag_f_daily_community = "agriculture_female")
wg <- wages %>% filter(source == "MHWS", wage_type %in% names(WT), !is.na(admin1_cmp), wage_mmk > 500, wage_mmk < 1e5) %>% mutate(wage_type = unname(WT[wage_type]), geo = admin1_cmp) %>% select(round, month, geo, wage_type, wage_mmk)
cell <- function(x) mean(x, trim = 0.10)
ws <- wg %>% group_by(round, month, geo, wage_type) %>% filter(n() >= 3) %>% summarise(n = n(), wage = cell(wage_mmk), .groups = "drop")
WFIX <- ws %>% count(geo, wage_type) %>% filter(n == 9) %>% count(geo) %>% filter(n == 4) %>% pull(geo)
WFIX <- intersect(WFIX, FIX)
wreal <- function(ws) ws %>% filter(geo %in% WFIX) %>% inner_join(costM, by = c("geo", "month")) %>% mutate(hdb_person_days = wage / cost)
nat <- function(d) d %>% group_by(round, wage_type) %>% summarise(states = n(), reports = sum(n), hdb_person_days = median(hdb_person_days), .groups = "drop")
W0 <- nat(wreal(ws)) %>% arrange(round, wage_type)
WB <- replicate(FE_NB, { b <- wg %>% group_by(round, month, geo, wage_type) %>% filter(n() >= 3) %>% slice_sample(prop = 1, replace = TRUE) %>% summarise(n = n(), wage = cell(wage_mmk), .groups = "drop")
  nat(wreal(b)) %>% arrange(round, wage_type) %>% pull(hdb_person_days) })
WR <- W0 %>% mutate(ci_lo = apply(WB, 1, quantile, .025), ci_hi = apply(WB, 1, quantile, .975))
gg <- ws %>% filter(geo %in% WFIX) %>% mutate(sector = sub("_.*", "", wage_type), sex = sub(".*_", "", wage_type)) %>% select(round, geo, sector, sex, wage) %>%
  pivot_wider(names_from = sex, values_from = wage) %>% mutate(ratio = female / male) %>% left_join(grp, by = "geo")
GG <- gg %>% group_by(round, sector) %>% summarise(states = n(), ratio_median = median(ratio), .groups = "drop")
mgg <- feols(log(ratio) ~ i(round, ref = 1) | geo + sector, gg, cluster = ~geo, notes = FALSE)
GGC <- tibble(round = as.numeric(sub("round::", "", names(coef(mgg)))), change_log_ratio_vs_r1 = coef(mgg), se = se(mgg))
WG <- wreal(ws) %>% left_join(grp, by = "geo") %>% group_by(round, wage_type, conflict_group) %>% summarise(states = n(), hdb_person_days = median(hdb_person_days), .groups = "drop")
rtab <- function(d) tibble(households = nrow(d), states = n_distinct(d$geo), share_rem_any = weighted.mean(d$rem, d$w), share_rem_dom = weighted.mean(d$rem_dom, d$w), share_rem_int = weighted.mean(d$rem_int, d$w),
  rem_share_income = sum(d$w * d$remit_mmk_month) / sum(d$w * d$income_total_mmk), remittance_offset_pp = 100 * (weighted.mean(d$unaff_norem, d$w) - weighted.mean(d$unaff, d$w)))
REME <- HF %>% group_by(round, month) %>% group_modify(~ rtab(.x)) %>% ungroup()
rb <- function(r) { d <- HF %>% filter(round == r); B <- replicate(FE_NB, { x <- rtab(boot_idx(d)); c(x$share_rem_any, x$remittance_offset_pp, x$rem_share_income) })
  tibble(round = r, share_rem_any_lo = quantile(B[1, ], .025), share_rem_any_hi = quantile(B[1, ], .975), offset_lo = quantile(B[2, ], .025), offset_hi = quantile(B[2, ], .975),
         rem_share_lo = quantile(B[3, ], .025), rem_share_hi = quantile(B[3, ], .975)) }
REME <- REME %>% left_join(bind_rows(rb(1), rb(9)), by = "round")
# Within-household association (household fixed effects, panel households in the fixed states)
HF2 <- HF %>% mutate(sz = pmin(hhsize, 7), unaff = as.numeric(unaff), remf = as.numeric(rem))
m3 <- feols(unaff ~ remf | hhid + geo^round, HF2, weights = ~w, cluster = ~hhid, notes = FALSE)
m4 <- feols(log1p((income_total_mmk - remit_mmk_month) / e_hdb) ~ remf | hhid + geo^round, HF2, weights = ~w, cluster = ~hhid, notes = FALSE)
npan <- HF2 %>% count(hhid) %>% filter(n >= 2) %>% nrow()

# ---- 4.3 Numbers ---------------------------------------------------------------------------------------------------------------------
wv <- function(r, t, v = "hdb_person_days") WR[[v]][WR$round == r & WR$wage_type == t]
for (r in 1:9) add_num(sprintf("wage_constr_men_r%d", r), wv(r, "construction_male"), "person-days of the HDB", sprintf("%d states; %d reports", wv(r, "construction_male", "states"), wv(r, "construction_male", "reports")),
  sprintf("men's construction wage in person-days of the diet, round %d (median across fixed states of 10%% trimmed state means)", r), if (r %in% c(1, 9)) "Abstract; 3.3; Table 2; SM4" else "Abstract; 3.3; SM4")
for (r in c(1, 9)) { add_num(sprintf("wage_constr_men_r%d_lo", r), wv(r, "construction_male", "ci_lo"), "person-days", FE_NB, "lower 95% limit, wage-report bootstrap", "3.3; Table 2")
  add_num(sprintf("wage_constr_men_r%d_hi", r), wv(r, "construction_male", "ci_hi"), "person-days", FE_NB, "upper 95% limit", "3.3; Table 2")
  add_num(sprintf("wage_constr_men_reports_r%d", r), wv(r, "construction_male", "reports"), "reports", "", sprintf("men's construction wage reports, round %d", r), "Table 2")
  add_num(sprintf("wage_constr_women_r%d", r), wv(r, "construction_female"), "person-days of the HDB", wv(r, "construction_female", "reports"), sprintf("women's construction wage in person-days of the diet, round %d", r), "3.3; SM4") }
add_num("wage_states", length(WFIX), "states", "", "states with all four wage types in every round", "3.3; Table 1; Table 2; Figure 3 note")
add_num("wage_reports_min", min(WR$reports), "reports", "36 cells", "fewest wage reports per wage type and round (fixed states)", "Table 1")
add_num("wage_reports_max", max(WR$reports), "reports", "36 cells", "most wage reports per wage type and round (fixed states)", "Table 1")
add_num("wage_lean_fall_2022_2023_pct", 100 * (wv(6, "construction_male") / wv(3, "construction_male") - 1), "%", "", "change in men's construction wage purchasing power, lean season 2022 (round 3) to 2023 (round 6)", "Discussion")
add_num("wage_hot_fall_2022_2024_pct", 100 * (wv(7, "construction_male") / wv(2, "construction_male") - 1), "%", "", "change in men's construction wage purchasing power, hot season 2022 (round 2) to 2024 (round 7)", "Discussion")
gc <- GG %>% filter(sector == "construction")
add_num("wage_ratio_women_men_min", min(gc$ratio_median), "ratio", "9 rounds", "women's to men's construction wage, median across states, lowest round", "3.3")
add_num("wage_ratio_women_men_max", max(gc$ratio_median), "ratio", "9 rounds", "women's to men's construction wage, median across states, highest round", "3.3")
add_num("wage_gap_change_r6", GGC$change_log_ratio_vs_r1[GGC$round == 6], "log points", sprintf("SE %.3f", GGC$se[GGC$round == 6]), "change in the log ratio of women's to men's wages, round 6 against round 1 (narrowing of about 2%)", "3.3; SM4")
add_num("wage_gap_change_r8", GGC$change_log_ratio_vs_r1[GGC$round == 8], "log points", sprintf("SE %.3f", GGC$se[GGC$round == 8]), "change in the log ratio of women's to men's wages, round 8 against round 1", "3.3; SM4")
for (g in c("low", "middle", "high")) for (r in c(1, 3, 6, 9)) { x <- WG %>% filter(round == r, wage_type == "construction_male", conflict_group == g)
  add_num(sprintf("wage_constr_men_r%d_%s_violence", r, g), x$hdb_person_days, "person-days", sprintf("%d states", x$states), sprintf("men's construction wage purchasing power, round %d, %s-violence states", r, g), "3.3") }
add_num("wage_high_violence_states", (WG %>% filter(conflict_group == "high", round == 1, wage_type == "construction_male"))$states, "states", "", "high-violence states with wages in every round", "3.3")
for (s in c(SOURCES, "total")) for (pp in list(c(2, 7), c(4, 8), c(1, 9))) { x <- CH %>% filter(source == s, r0 == pp[1], r1 == pp[2])
  add_num(sprintf("income_change_%s_r%d_r%d", gsub("[^a-z]+", "_", s), pp[1], pp[2]), x$change_hdb_days, "person-days per person per day", sprintf("%d states; %d and %d households", x$states, x$households_a, x$households_b),
    sprintf("change in mean income from %s, round %d -> %d (sign supports 3.3: casual wage fell, enterprise fell, international remittances rose)", s, pp[1], pp[2]), "3.3; SM5b") }
with(REME %>% filter(round == 1), { add_num("remit_cf_r1_fixed_states", remittance_offset_pp, "points", sprintf("%d states; %d households", states, households), "rise in the share unable to afford if remittances were removed, round 1, ten states priced in every round", "3.3; SM5a")
  add_num("remit_cf_r1_fixed_states_lo", offset_lo, "points", FE_NB, "lower 95% limit", "3.3"); add_num("remit_cf_r1_fixed_states_hi", offset_hi, "points", FE_NB, "upper 95% limit", "3.3") })
with(REME %>% filter(round == 9), { add_num("remit_cf_r9_fixed_states", remittance_offset_pp, "points", sprintf("%d states; %d households", states, households), "rise in the share unable to afford if remittances were removed, round 9, ten states priced in every round", "3.3; SM5a")
  add_num("remit_cf_r9_fixed_states_lo", offset_lo, "points", FE_NB, "lower 95% limit", "3.3"); add_num("remit_cf_r9_fixed_states_hi", offset_hi, "points", FE_NB, "upper 95% limit", "3.3") })
add_num("remit_hhfe_unaff", 100 * coef(m3)[["remf"]], "points", sprintf("%d household-rounds", nobs(m3)), "household fixed effects: share unable to afford when receiving remittances (fixed states, state x round effects)", "3.3")
add_num("remit_hhfe_unaff_lo", 100 * (coef(m3)[["remf"]] - 1.96 * se(m3)[["remf"]]), "points", "", "lower 95% limit, clustered by household", "3.3")
add_num("remit_hhfe_unaff_hi", 100 * (coef(m3)[["remf"]] + 1.96 * se(m3)[["remf"]]), "points", "", "upper 95% limit", "3.3")
add_num("remit_hhfe_other_income_pct", pct_from_log(coef(m4)[["remf"]]), "%", sprintf("%d household-rounds", nobs(m4)), "household fixed effects: income from other sources per HDB equivalent when receiving remittances (about a third less)", "3.3")
add_num("panel_households_2plus", npan, "households", "", "households observed in at least two rounds (fixed states)", "2.6")

# ---- 4.4 Supplementary Materials 4, 5a and 5b ----------------------------------------------------------------------------------------
rows4 <- list()
for (sec in c("construction", "agriculture")) { rows4[[length(rows4) + 1]] <- panel_row(c(construction = "A. Construction", agriculture = "B. Agriculture")[[sec]], 8)
  for (k in 1:9) { m <- WR %>% filter(round == k, wage_type == paste0(sec, "_male")); f <- WR %>% filter(round == k, wage_type == paste0(sec, "_female")); gr <- GG %>% filter(round == k, sector == sec)
    rows4[[length(rows4) + 1]] <- c(as.character(k), FIELD[[k]], SEAS[[k]], ci(m$hdb_person_days, m$ci_lo, m$ci_hi), cnt(m$reports), ci(f$hdb_person_days, f$ci_lo, f$ci_hi), cnt(f$reports), num(gr$ratio_median, 2)) } }
rows4[[length(rows4) + 1]] <- panel_row("C. Change in the log ratio of women's to men's wages since round 1, both sectors", 8)
for (k in 2:9) { r <- GGC %>% filter(round == k); rows4[[length(rows4) + 1]] <- c(as.character(k), FIELD[[k]], SEAS[[k]], "", "", "", "", ci(r$change_log_ratio_vs_r1, r$change_log_ratio_vs_r1 - 1.96 * r$se, r$change_log_ratio_vs_r1 + 1.96 * r$se, 3)) }
write_table("SM4", c("Round", "Fielding months", "Season", "Men, person-days", "Men, reports", "Women, person-days", "Women, reports", "Women's wage relative to men's"), rows4,
  "Supplementary Material 4. Purchasing power of daily wages in person-days of the healthy diet, by sector, sex and survey round",
  c(abA("CI", "HDB", "MHWS"), sprintf("Source: authors' calculations from %s, with diet costs from MHWS vendor prices.", SRC_MHWS),
    paste0("Note: Wages are the daily wages for men and women that MHWS respondents report for their community. In each state and round the wage is a 10% trimmed mean of at least three reports, and the person-days are the number of ",
           sprintf("days of the HDB for one person that one day's wage buys. Each cell is the median across the %d states with wages in every round, with a 95%% CI from a bootstrap of wage reports within state and round ", WR$states[1]),
           "that holds the diet cost fixed. Reports are the number of wage reports behind the estimate. The ratio of women's to men's wages is the median across states. Panel C gives the change in the log ratio relative to round 1, ",
           sprintf("with a 95%% CI from its standard error, so %s is a narrowing of the gap by about 2%%. Only rounds in the same season should be compared.", num(GGC$change_log_ratio_vs_r1[GGC$round == 6], 3)))))
rows5a <- list(panel_row("A. All households interviewed", 7))
for (k in 1:9) { hs <- REMS[round == k & measure == "hh_share"]; inc <- REMS[round == k & measure == "income_share"]; cc <- ""
  if (k %in% REMCF$round) { r <- REMCF[round == k]; cc <- sprintf("%s, %d states, %s households", ci(s6(r$remittances_lower_share_by), s6(r$ci_lo), s6(r$ci_hi), 1, TRUE), NRS$states[k], cnt(NRS$households[k])) }
  rows5a[[length(rows5a) + 1]] <- c(sprintf("%d (%s)", k, FIELD[[k]]), cnt(hs$households), ci(s6(hs$estimate), s6(hs$ci_lo), s6(hs$ci_hi), 1, TRUE), EMD, EMD, ci(s6(inc$estimate), s6(inc$ci_lo), s6(inc$ci_hi), 1, TRUE), cc) }
rows5a[[length(rows5a) + 1]] <- panel_row(sprintf("B. Households in the %d states priced in every round", REME$states[1]), 7)
for (k in 1:9) { r <- REME %>% filter(round == k)
  if (!is.na(r$share_rem_any_lo)) { anyc <- ci(r$share_rem_any, r$share_rem_any_lo, r$share_rem_any_hi, 1, TRUE); incc <- ci(r$rem_share_income, r$rem_share_lo, r$rem_share_hi, 1, TRUE)
    off <- ci(r$remittance_offset_pp / 100, r$offset_lo / 100, r$offset_hi / 100, 1, TRUE)
  } else { anyc <- num(100 * r$share_rem_any, 1); incc <- num(100 * r$rem_share_income, 1); off <- num(r$remittance_offset_pp, 1) }
  rows5a[[length(rows5a) + 1]] <- c(sprintf("%d (%s)", k, FIELD[[k]]), cnt(r$households), anyc, num(100 * r$share_rem_dom, 1), num(100 * r$share_rem_int, 1), incc, off) }
write_table("SM5a", c("Round", "Households", "Receiving any remittance (%)", "Receiving domestic remittances (%)", "Receiving international remittances (%)", "Remittances as share of income (%)", "Rise in share unable to afford if remittances removed (points)"), rows5a,
  "Supplementary Material 5a. Remittances and the share unable to afford the diet, by survey round",
  c(abA("CI", "MHWS"), sprintf("Source: authors' calculations from %s, with diet costs from MHWS vendor prices.", SRC_MHWS),
    paste0("Note: Shares of households receiving remittances are weighted by household. Remittances as a share of income are a weighted ratio of totals. The rise in the share unable to afford the diet is the difference between the ",
           "population share computed with income net of remittances and the share computed with total income, holding behaviour fixed. ",
           sprintf("In panel A it was computed for rounds 1, %d and 9 on all states with a complete basket, whose numbers of states and households are given in the cell, while the other columns use all households interviewed. ", WORST),
           "Panel B restricts every column to the fixed states. Values in brackets are 95% CIs from household bootstraps (panel A) or are given only for rounds 1 and 9 (panel B). A dash means not computed for that sample.")))
SRC_LAB <- c("casual wage work" = "Casual wage work", "salaried work" = "Salaried work", "own farm, livestock or fishing" = "Own farm, livestock or fishing", "non-farm enterprise" = "Non-farm enterprise",
             "rent" = "Rent", "remittances, domestic" = "Domestic remittances", "remittances, international" = "International remittances", "total" = "Total")
P5B <- list(c(2, 7), c(4, 8), c(1, 9))
rows5b <- lapply(names(SRC_LAB), function(s) { l1 <- INC %>% filter(round == 1, source == s); l9 <- INC %>% filter(round == 9, source == s)
  c(SRC_LAB[[s]], num(l1$mean_pc_day_hdb_days, 3), num(l9$mean_pc_day_hdb_days, 3), sapply(P5B, function(p) { r <- CH %>% filter(r0 == p[1], r1 == p[2], source == s); ci(r$change_hdb_days, r$ci_lo, r$ci_hi, 3) })) })
h1 <- INC$households[INC$round == 1][1]; h9 <- INC$households[INC$round == 9][1]; nfs <- INC$states[1]
rows5b[[length(rows5b) + 1]] <- c("States (households)", sprintf("%d (%s)", nfs, cnt(h1)), sprintf("%d (%s)", nfs, cnt(h9)), sapply(P5B, function(p) { r <- CH %>% filter(r0 == p[1], r1 == p[2]) %>% slice(1); sprintf("%d (%s and %s)", r$states, cnt(r$households_a), cnt(r$households_b)) }))
SEASON_SHORT <- c("Post-harvest dry" = "post-harvest", "Hot, pre-monsoon" = "hot pre-monsoon", "Monsoon" = "monsoon", "Main harvest" = "main harvest")
seasons5b <- paste(sapply(P5B, function(p) if (SEAS[[p[1]]] == SEAS[[p[2]]]) sprintf("rounds %d and %d %s", p[1], p[2], SEASON_SHORT[[SEAS[[p[1]]]]]) else
  sprintf("rounds %d and %d different seasons (%s and %s)", p[1], p[2], SEASON_SHORT[[SEAS[[p[1]]]]], SEASON_SHORT[[SEAS[[p[2]]]]])), collapse = ", ")
write_table("SM5b", c("Income source", "Round 1", "Round 9", sprintf("Change, round %d to %d", sapply(P5B, `[`, 1), sapply(P5B, `[`, 2))), rows5b,
  "Supplementary Material 5b. Household income by source in person-days of the healthy diet, and changes between rounds",
  c(abA("CI", "HDB", "MHWS"), sprintf("Source: authors' calculations from %s, with diet costs from MHWS vendor prices.", SRC_MHWS),
    paste0("Note: Each entry is mean household income from the source per person per day, expressed in person-days of the HDB, so 1.000 buys the diet for one person for one day. Activity income refers to the past month. Levels in ",
           sprintf("rounds 1 and 9 are for the %d states priced in every round. Changes are on the states priced in both rounds of each pair, with 95%% CIs from a household bootstrap. Seasons: %s. ", nfs, seasons5b),
           "The change between rounds 1 and 9 sets a post-harvest round against a lean-season round and is shown for reference only.")))

# ==== 5. Conflict gradient (Figure 5a, Supplementary Materials 4a, 4b) ==================================================================
# Module S3, all 51 specifications. Log diet cost on log(1 + political-violence events) with place and time effects:
#   WFP market-month (township events; SE clustered by township); WFP, JMMI and MHWS state designs (events per 100,000 people; SE clustered
#   by state, p from a restricted Rademacher wild cluster bootstrap with 999 draws because there are 13-16 clusters); JMMI township-month.
# Exposure windows: current month; t..t-2; t-3..t-5; t+1..t+3 (placebo); fatalities; MHWS: fielding window, 3 months before, 3 months after.
# Smallest detectable difference: 2.8 x SE expressed as the % cost difference between an unexposed place and one at the 90th percentile of
# exposure among exposed places. Holm and BH adjustments separately over the 34 non-placebo and the 17 placebo specifications.
set.seed(ST_SEED + 3)                                       # module S3 stream
EXV <- c("events_3", "events", "events_lag3_5", "events_lead1_3", "fatalities_3")
wcb_p <- function(d, y, x, fe, cl, B = N_PERM) {
  d <- d[is.finite(d[[y]]) & is.finite(d[[x]])]
  dm <- fixest::demean(as.matrix(d[, c(y, x), with = FALSE]), d[, fe, with = FALSE])
  yt <- dm[, 1]; xt <- dm[, 2]; g <- as.integer(factor(d[[cl]])); G <- max(g)
  tstat <- function(yy) { b <- sum(xt * yy) / sum(xt^2); u <- yy - b * xt; s <- rowsum(xt * u, g); v <- sum(s^2) / sum(xt^2)^2 * G / (G - 1); b / sqrt(v) }
  t0 <- tstat(yt); tb <- replicate(B, { v <- sample(c(-1, 1), G, TRUE); tstat(yt * v[g]) })   # restricted: under H0 the FE-only residual is yt
  c(t = t0, p = mean(abs(tb) >= abs(t0)), G = G)
}
RES <- list()
fit <- function(source, design, d, y, x, fe, cl, sample, period, wild = FALSE) {
  d <- as.data.table(d)[is.finite(get(y)) & !is.na(get(x))]; d[, xx := log1p(get(x))]
  if (nrow(d) < 30 || sd(d$xx) == 0) return(NULL)
  f <- as.formula(paste(y, "~ xx |", paste(fe, collapse = " + ")))
  m <- tryCatch(feols(f, d, cluster = as.formula(paste0("~", cl)), warn = FALSE, notes = FALSE), error = function(e) NULL); if (is.null(m) || !"xx" %in% names(coef(m))) return(NULL)
  b <- coef(m)[["xx"]]; se <- se(m)[["xx"]]; p <- pvalue(m)[["xx"]]; G <- fitstat(m, "g")[[1]]
  pw <- if (wild) { d2 <- copy(d); for (k in fe[grepl("\\^", fe)]) { parts <- strsplit(k, "\\^")[[1]]; d2[, (k) := do.call(paste, .SD), .SDcols = parts] }
    wcb_p(d2, y, "xx", fe, cl)["p"] } else NA_real_
  x90 <- quantile(d[[x]][d[[x]] > 0], 0.9, na.rm = TRUE); sh <- mean(d[[x]] > 0)
  RES[[length(RES) + 1]] <<- data.table(source, design, exposure = x, fe = paste(fe, collapse = " + "), sample, period, n = nobs(m), clusters = G,
    estimate = b, se = se, ci_lo = b - 1.96 * se, ci_hi = b + 1.96 * se, p_cluster = p, p_wild = pw, mde = 2.8 * se,
    exposed_share = sh, x_p90_exposed = x90, effect_at_p90_pct = 100 * (exp(b * log1p(x90)) - 1), mde_at_p90_pct = 100 * (exp(2.8 * se * log1p(x90)) - 1),
    placebo = grepl("lead", x))
}
# WFP market-month
W <- merge(MK[!is.na(p5)], MT, by = "vendor_id")[, ly := log(p5)]
W <- merge(W, TSR[, c("TS_PCODE", "month", EXV), with = FALSE], by = c("TS_PCODE", "month"), all.x = TRUE)
for (v in EXV) set(W, which(is.na(W[[v]]) & W$month >= "2020-07"), v, NA)
W[, period := fifelse(month <= "2021-01", "pre-takeover", fifelse(month <= "2023-09", "Feb 2021-Sep 2023", "Oct 2023-Jul 2026"))]
for (x in EXV) fit("WFP", "market-month", W, "ly", x, c("vendor_id", "month"), "TS_PCODE", "all", "Jul 2020-Jul 2026")
for (x in c("events_3", "events_lead1_3")) {
  fit("WFP", "market-month", W, "ly", x, c("vendor_id", "admin1_cmp^month"), "TS_PCODE", "all", "Jul 2020-Jul 2026")
  fit("WFP", "market-month", W[admin1_cmp != "MMR012"], "ly", x, c("vendor_id", "month"), "TS_PCODE", "excl. Rakhine", "Jul 2020-Jul 2026")
  fit("WFP", "market-month", W[admin1_cmp != "MMR012"], "ly", x, c("vendor_id", "admin1_cmp^month"), "TS_PCODE", "excl. Rakhine", "Jul 2020-Jul 2026")
  for (pp in c("Feb 2021-Sep 2023", "Oct 2023-Jul 2026")) { fit("WFP", "market-month", W[period == pp], "ly", x, c("vendor_id", "month"), "TS_PCODE", "all", pp)
    fit("WFP", "market-month", W[period == pp & admin1_cmp != "MMR012"], "ly", x, c("vendor_id", "month"), "TS_PCODE", "excl. Rakhine", pp) }
}
# State-level panels (per 100,000 people)
SX <- SMR[, c("state", "month", paste0(EXV, "_pc")), with = FALSE]
WS <- merge(SMW[!is.na(p5), .(geo, month, ly = log(p5))], SX, by.x = c("geo", "month"), by.y = c("state", "month"))[month >= "2020-07"]
for (x in paste0(c("events_3", "events_lag3_5", "events_lead1_3", "fatalities_3"), "_pc")) { fit("WFP", "state-month", WS, "ly", x, c("geo", "month"), "geo", "all", "Jul 2020-Jul 2026", TRUE)
  fit("WFP", "state-month", WS[geo != "MMR012"], "ly", x, c("geo", "month"), "geo", "excl. Rakhine", "Jul 2020-Jul 2026", TRUE) }
JS <- merge(as.data.table(cohd_state)[source == "JMMI" & !is.na(cohd_mmk), .(geo, month, ly = log(cohd_mmk))], SX, by.x = c("geo", "month"), by.y = c("state", "month"))
for (x in paste0(c("events_3", "events_lag3_5", "events_lead1_3"), "_pc")) { fit("JMMI", "state-month", JS, "ly", x, c("geo", "month"), "geo", "all", "May 2025-Aug 2026", TRUE)
  fit("JMMI", "state-month", JS[geo != "MMR012"], "ly", x, c("geo", "month"), "geo", "excl. Rakhine", "May 2025-Aug 2026", TRUE) }
mw <- rbindlist(lapply(seq_len(nrow(MHWS_W)), function(r) { f <- MHWS_W$from[r]; t <- MHWS_W$to[r]; m0 <- months_seq(f, t)
  pre <- format(seq(as.Date(paste0(f, "-01")), by = "-1 month", length.out = 4)[-1], "%Y-%m"); post <- format(seq(as.Date(paste0(t, "-01")), by = "1 month", length.out = 4)[-1], "%Y-%m")
  SMR[, .(win = sum(events[month %in% m0]) / length(m0) / pop[1] * 1e5, win_fat = sum(fatalities[month %in% m0]) / length(m0) / pop[1] * 1e5,
          lag = sum(events[month %in% pre]) / 3 / pop[1] * 1e5, lead = sum(events[month %in% post]) / 3 / pop[1] * 1e5), by = state][, month := MHWS_W$month[r]] }))
MS <- merge(as.data.table(cohd_state)[source == "MHWS" & !is.na(cohd_mmk), .(geo, month, ly = log(cohd_mmk), lu = log(cohd_usd))], mw, by.x = c("geo", "month"), by.y = c("state", "month"))
for (x in c("win", "win_fat", "lag", "lead")) { fit("MHWS", "state-round", MS, "ly", x, c("geo", "month"), "geo", "all", "rounds 1-9", TRUE)
  fit("MHWS", "state-round", MS[geo != "MMR012"], "ly", x, c("geo", "month"), "geo", "excl. Rakhine", "rounds 1-9", TRUE) }
# JMMI township-month (frozen rules; WFP-supplied rows excluded from `prices`)
stopifnot(!any(prices$source == "JMMI" & !is.na(prices$jmmi_origin) & prices$jmmi_origin == "wfp_supplement"))
jt <- as.data.table(compute_cohd(aggregate_prices(prices %>% filter(source == "JMMI"), "admin3_pcode", MIN_QUOTES_STATE))$baskets)[!is.na(cohd_mmk), .(TS_PCODE = geo, month, ly = log(cohd_mmk))]
jt[, state := substr(TS_PCODE, 1, 6)][state %in% c("MMR007", "MMR008"), state := "MMR007_008"]
JT <- merge(jt, TSR[, c("TS_PCODE", "month", EXV), with = FALSE], by = c("TS_PCODE", "month"))
for (x in c("events_3", "events", "events_lag3_5", "events_lead1_3", "fatalities_3")) fit("JMMI", "township-month", JT, "ly", x, c("TS_PCODE", "month"), "TS_PCODE", "all", "May 2025-Aug 2026")
for (x in c("events_3", "events_lead1_3")) { fit("JMMI", "township-month", JT, "ly", x, c("TS_PCODE", "state^month"), "TS_PCODE", "all", "May 2025-Aug 2026")
  fit("JMMI", "township-month", JT[state != "MMR012"], "ly", x, c("TS_PCODE", "month"), "TS_PCODE", "excl. Rakhine", "May 2025-Aug 2026") }
jt2 <- as.data.table(compute_cohd(aggregate_prices(prices %>% filter(source == "JMMI"), "admin3_pcode", 2))$baskets)[!is.na(cohd_mmk), .(TS_PCODE = geo, month, ly = log(cohd_mmk))]
fit("JMMI", "township-month (2-quote rule)", merge(jt2, TSR[, .(TS_PCODE, month, events_3)], by = c("TS_PCODE", "month")), "ly", "events_3", c("TS_PCODE", "month"), "TS_PCODE", "all", "May 2025-Aug 2026")
G3 <- rbindlist(RES)
G3[, p_use := fifelse(is.na(p_wild), p_cluster, p_wild)]
G3[placebo == FALSE, `:=`(p_holm = p.adjust(p_use, "holm"), p_bh = p.adjust(p_use, "BH"))]
G3[placebo == TRUE, `:=`(p_holm = p.adjust(p_use, "holm"), p_bh = p.adjust(p_use, "BH"))]
# Numbers
g3 <- function(src, des, ex, fx_, smp, per = "Jul 2020-Jul 2026") G3[source == src & design == des & exposure == ex & fe == fx_ & sample == smp & period == per]
mainx <- g3("WFP", "market-month", "events_3", "vendor_id + month", "excl. Rakhine")
add_num("gradient_wfp_excl_rakhine", mainx$estimate, "elasticity", sprintf("%d market-months; %d townships", mainx$n, mainx$clusters), "WFP five-group cost on log(1 + township events, t..t-2), market and month effects, without Rakhine", "Abstract; 3.4; Table 2; SM6")
add_num("gradient_wfp_excl_rakhine_lo", mainx$ci_lo, "elasticity", "", "lower 95% limit, clustered by township", "3.4; Table 2"); add_num("gradient_wfp_excl_rakhine_hi", mainx$ci_hi, "elasticity", "", "upper 95% limit", "3.4; Table 2")
add_num("gradient_wfp_excl_rakhine_n", mainx$n, "market-months", "", "market-months in the main design without Rakhine", "3.4; Table 2"); add_num("gradient_wfp_excl_rakhine_townships", mainx$clusters, "townships", "", "township clusters, main design without Rakhine", "3.4; Table 2")
add_num("gradient_wfp_excl_rakhine_mde", mainx$mde_at_p90_pct, "%", "", "smallest detectable cost difference (80% power) at the 90th percentile of exposure, main design without Rakhine", "3.4; Table 2")
alld <- g3("WFP", "market-month", "events_3", "vendor_id + month", "all")
add_num("gradient_wfp_with_rakhine", alld$estimate, "elasticity", alld$n, "same design with Rakhine", "3.4"); add_num("gradient_wfp_with_rakhine_lo", alld$ci_lo, "elasticity", "", "lower 95% limit", "3.4"); add_num("gradient_wfp_with_rakhine_hi", alld$ci_hi, "elasticity", "", "upper 95% limit", "3.4")
add_num("gradient_wfp_market_months_with_rakhine", alld$n, "market-months", "", "market-months in the WFP conflict models with Rakhine", "Table 1")
add_num("gradient_wfp_lead_placebo", g3("WFP", "market-month", "events_lead1_3", "vendor_id + month", "all")$estimate, "elasticity", "", "violence in the following three months (placebo), with Rakhine", "3.4")
sxm <- g3("WFP", "market-month", "events_3", "vendor_id + admin1_cmp^month", "all")
add_num("gradient_wfp_state_by_month", sxm$estimate, "elasticity", sxm$n, "with Rakhine, market and state-by-month effects", "3.4"); add_num("gradient_wfp_state_by_month_lo", sxm$ci_lo, "elasticity", "", "lower 95% limit", "3.4"); add_num("gradient_wfp_state_by_month_hi", sxm$ci_hi, "elasticity", "", "upper 95% limit", "3.4")
add_num("gradient_mde_jmmi_township", g3("JMMI", "township-month", "events_3", "TS_PCODE + month", "all", "May 2025-Aug 2026")$mde_at_p90_pct, "%", "", "smallest detectable difference, JMMI township design (lower end of the quoted 18-28%)", "3.4")
add_num("gradient_mde_wfp_state_excl_rakhine", g3("WFP", "state-month", "events_3_pc", "geo + month", "excl. Rakhine")$mde_at_p90_pct, "%", "", "smallest detectable difference, WFP state design without Rakhine (upper end of the quoted 18-28%)", "3.4")
add_num("gradient_n_nonplacebo", sum(!G3$placebo), "specifications", "", "non-placebo specifications for the multiplicity adjustment", "2.6; SM6 note")
add_num("gradient_n_placebo", sum(G3$placebo), "specifications", "", "placebo specifications", "SM6 note")
add_num("gradient_excl_rakhine_min_holm", min(G3[placebo == FALSE & sample == "excl. Rakhine", p_holm]), "p", "", "smallest Holm-adjusted p among specifications without Rakhine (none notable)", "3.4")
add_num("gradient_state_clusters_min", min(G3[design %in% c("state-month", "state-round"), clusters]), "states", "", "fewest clusters in the state designs", "2.6; SM6 note")
add_num("gradient_state_clusters_max", max(G3[design %in% c("state-month", "state-round"), clusters]), "states", "", "most clusters in the state designs", "2.6; SM6 note")
add_num("jmmi_township_months", nrow(jt), "township-months", uniqueN(jt$TS_PCODE), "JMMI township-months with a complete six-group basket", "Table 1")
add_num("jmmi_townships", uniqueN(jt$TS_PCODE), "townships", "", "JMMI townships with a complete basket", "Table 1")
jx <- g3("JMMI", "township-month", "events_3", "TS_PCODE + month", "all", "May 2025-Aug 2026")
add_num("jmmi_township_months_model", jx$n, "township-months", "", "JMMI township-months in the conflict model", "Table 1"); add_num("jmmi_townships_model", jx$clusters, "townships", "", "JMMI townships in the conflict model", "Table 1")
jsx <- g3("JMMI", "state-month", "events_3_pc", "geo + month", "all", "May 2025-Aug 2026")
add_num("jmmi_state_months", jsx$n, "state-months", "", "JMMI state-months with a complete basket in the state design", "Table 1"); add_num("jmmi_states", jsx$clusters, "states", "", "JMMI states", "Table 1")
add_num("acled_events", ACS$events, "events", "", "ACLED political-violence events (battles, explosions/remote violence, violence against civilians), January 2021-September 2026", "2.5; Table 1")
# Supplementary Material 6
EXPOL <- c(events_3 = "Events, current and two previous months", events = "Events, current month", events_lag3_5 = "Events, three to five months before", events_lead1_3 = "Events, following three months (placebo)",
           fatalities_3 = "Fatalities, current and two previous months", win = "Events, fielding window", win_fat = "Fatalities, fielding window", lag = "Events, three months before fielding", lead = "Events, three months after fielding (placebo)")
FEL <- c("vendor_id + month" = "Market, month", "vendor_id + admin1_cmp^month" = "Market, state-by-month", "geo + month" = "State, month", "TS_PCODE + month" = "Township, month", "TS_PCODE + state^month" = "Township, state-by-month")
expo_lab <- function(x) if (endsWith(x, "_pc")) paste0(EXPOL[[sub("_pc$", "", x)]], ", per 100,000 people") else EXPOL[[x]]
period_lab <- function(p) { p <- gsub("Jul ", "July ", p, fixed = TRUE); p <- gsub("Feb ", "February ", p, fixed = TRUE); p <- gsub("Sep ", "September ", p, fixed = TRUE)
  p <- gsub("Oct ", "October ", p, fixed = TRUE); p <- gsub("Aug ", "August ", p, fixed = TRUE); p <- gsub("-", EN, p, fixed = TRUE); sub(paste0("rounds 1", EN, "9"), paste0("Rounds 1", EN, "9"), p, fixed = TRUE) }
P6 <- list(c("WFP", "market-month", "A. WFP five-group cost, market-months, township violence"), c("WFP", "state-month", "B. WFP five-group cost, state-months, violence per 100,000 people"),
           c("JMMI", "township-month", "C. JMMI six-group cost, township-months, township violence"), c("JMMI", "township-month (2-quote rule)", "C. JMMI six-group cost, township-months, township violence"),
           c("JMMI", "state-month", "D. JMMI six-group cost, state-months, violence per 100,000 people"), c("MHWS", "state-round", "E. MHWS six-group cost, state-rounds, violence per 100,000 people a month"))
rows6 <- list(); seen <- character(0)
for (pp in P6) { if (!pp[3] %in% seen) { rows6[[length(rows6) + 1]] <- panel_row(pp[3], 9); seen <- c(seen, pp[3]) }
  sub6 <- G3[source == pp[1] & design == pp[2]]; sub6 <- sub6[order(as.integer(placebo))]          # stable: non-placebo rows first
  for (i in seq_len(nrow(sub6))) { r <- sub6[i]; e <- expo_lab(r$exposure); if (grepl("2-quote", pp[2])) e <- paste0(e, " (two-quote minimum)")
    fe <- if (pp[1] == "MHWS") "State, round" else FEL[[r$fe]]
    rows6[[length(rows6) + 1]] <- c(e, fe, if (r$sample == "excl. Rakhine") "Excluded" else "Included", period_lab(r$period), sprintf("%s (%d)", cnt(r$n), as.integer(r$clusters)),
      ci(s6(r$estimate), s6(r$ci_lo), s6(r$ci_hi), 3), pval(s6(r$p_use)), sprintf("%s (%s)", pval(s6(r$p_holm)), pval(s6(r$p_bh))), num(s6(r$mde_at_p90_pct), 1)) } }
# ---- 5.1 Spatial exposure (robustness) ---------------------------------------------------------------------------------------------
# Violence may raise prices through the routes that supply a market rather than in the market's own township. Two alternative exposures,
# each over the current and two previous months, with the same market (or township) and month effects and township-clustered SEs:
#   (i) own-township events together with events in neighbouring townships (queen contiguity, summed), and neighbours' events alone;
#   (ii) events within 0-25, 25-50 and 50-100 km of the WFP market, entered together.
# Deterministic (no random draws), outside the multiplicity family of the 34 main specifications, and run after G3 so nothing above changes.
NBE <- rd_in("township_neighbours"); RING <- rd_in("acled_market_rings_month")
nbm <- merge(NBE, TS[, .(NB_PCODE = TS_PCODE, month, events)], by = "NB_PCODE", allow.cartesian = TRUE)[, .(nbr = sum(events)), by = .(TS_PCODE, month)]
nbm <- merge(CJ(TS_PCODE = unique(TS$TS_PCODE), month = unique(TS$month)), nbm, by = c("TS_PCODE", "month"), all.x = TRUE)[is.na(nbr), nbr := 0]
setorder(nbm, TS_PCODE, month); nbm[, nbr_3 := frollsum(nbr, 3, align = "right", fill = NA), by = TS_PCODE]
setorder(RING, vendor_id, month); for (v in c("r0_25", "r25_50", "r50_100")) RING[, paste0(v, "_3") := frollsum(get(v), 3, align = "right", fill = NA), by = vendor_id]
SPRES <- list()
fit_sp <- function(source, d, y, xs, fe, cl, sample, model) {
  d <- as.data.table(d)[is.finite(get(y))]; for (x in xs) d <- d[!is.na(get(x))]
  for (x in xs) set(d, j = paste0("l_", x), value = log1p(d[[x]]))
  f <- as.formula(paste(y, "~", paste(paste0("l_", xs), collapse = " + "), "|", paste(fe, collapse = " + ")))
  mm <- feols(f, d, cluster = as.formula(paste0("~", cl)), warn = FALSE, notes = FALSE)
  for (x in xs) { b <- coef(mm)[[paste0("l_", x)]]; s <- se(mm)[[paste0("l_", x)]]; x90 <- quantile(d[[x]][d[[x]] > 0], 0.9, na.rm = TRUE)
    SPRES[[length(SPRES) + 1]] <<- data.table(source, model, exposure = x, fe = paste(fe, collapse = " + "), sample, n = nobs(mm), clusters = fitstat(mm, "g")[[1]],
      estimate = b, se = s, ci_lo = b - 1.96 * s, ci_hi = b + 1.96 * s, p = pvalue(mm)[[paste0("l_", x)]], mde_at_p90_pct = 100 * (exp(2.8 * s * log1p(x90)) - 1)) }
}
WSP <- merge(merge(W, nbm[, .(TS_PCODE, month, nbr_3)], by = c("TS_PCODE", "month"), all.x = TRUE), RING[, .(vendor_id, month, r0_25_3, r25_50_3, r50_100_3)], by = c("vendor_id", "month"), all.x = TRUE)
for (smp in c("excl. Rakhine", "all")) { dd <- if (smp == "all") WSP else WSP[admin1_cmp != "MMR012"]
  fit_sp("WFP", dd, "ly", "nbr_3", c("vendor_id", "month"), "TS_PCODE", smp, "neighbours alone")
  fit_sp("WFP", dd, "ly", c("events_3", "nbr_3"), c("vendor_id", "month"), "TS_PCODE", smp, "own and neighbours")
  fit_sp("WFP", dd, "ly", c("r0_25_3", "r25_50_3", "r50_100_3"), c("vendor_id", "month"), "TS_PCODE", smp, "distance rings") }
JSP <- merge(JT, nbm[, .(TS_PCODE, month, nbr_3)], by = c("TS_PCODE", "month"), all.x = TRUE)
for (smp in c("all", "excl. Rakhine")) { dd <- if (smp == "all") JSP else JSP[state != "MMR012"]
  fit_sp("JMMI", dd, "ly", "nbr_3", c("TS_PCODE", "month"), "TS_PCODE", smp, "neighbours alone")
  fit_sp("JMMI", dd, "ly", c("events_3", "nbr_3"), c("TS_PCODE", "month"), "TS_PCODE", smp, "own and neighbours") }
SP <- rbindlist(SPRES)
fwrite(SP, file.path(TABO, "spatial_exposure_models.csv"))
spn <- function(src, mod, ex, smp) SP[source == src & model == mod & exposure == ex & sample == smp]
for (k in list(c("WFP", "own and neighbours", "nbr_3", "excl. Rakhine", "spatial_wfp_neighbours_with_own_excl_rakhine"), c("WFP", "own and neighbours", "events_3", "excl. Rakhine", "spatial_wfp_own_with_neighbours_excl_rakhine"),
               c("WFP", "distance rings", "r0_25_3", "excl. Rakhine", "spatial_wfp_ring0_25_excl_rakhine"), c("WFP", "distance rings", "r25_50_3", "excl. Rakhine", "spatial_wfp_ring25_50_excl_rakhine"),
               c("WFP", "distance rings", "r50_100_3", "excl. Rakhine", "spatial_wfp_ring50_100_excl_rakhine"), c("WFP", "own and neighbours", "nbr_3", "all", "spatial_wfp_neighbours_with_own_all"),
               c("JMMI", "own and neighbours", "nbr_3", "all", "spatial_jmmi_neighbours_with_own_all"))) {
  r <- spn(k[1], k[2], k[3], k[4])
  add_num(k[5], r$estimate, "elasticity", sprintf("%d obs; %d clusters", r$n, r$clusters), sprintf("%s, %s, %s, %s; 95%% CI %.3f to %.3f; p %.3f; smallest detectable difference %.1f%%", k[1], k[2], k[3], k[4], r$ci_lo, r$ci_hi, r$p, r$mde_at_p90_pct), "SM6 panel F (robustness)") }
SPL <- c(nbr_3 = "Events in neighbouring townships, current and two previous months", events_3 = "Events in own township, current and two previous months",
         r0_25_3 = "Events within 25 km of the market", r25_50_3 = "Events 25 to 50 km from the market", r50_100_3 = "Events 50 to 100 km from the market")
MODL <- c("neighbours alone" = "alone", "own and neighbours" = "with own-township events", "distance rings" = "with the other distance bands")
rows6[[length(rows6) + 1]] <- panel_row("F. Spatial exposure (robustness): violence in neighbouring townships and around markets", 9)
for (src in c("WFP", "JMMI")) for (i in which(SP$source == src)) { r <- SP[i]
  rows6[[length(rows6) + 1]] <- c(sprintf("%s: %s (%s)", src, SPL[[r$exposure]], MODL[[r$model]]), FEL[[r$fe]], if (r$sample == "excl. Rakhine") "Excluded" else "Included",
    if (src == "WFP") period_lab("Jul 2020-Jul 2026") else period_lab("May 2025-Aug 2026"), sprintf("%s (%d)", cnt(r$n), as.integer(r$clusters)),
    ci(s6(r$estimate), s6(r$ci_lo), s6(r$ci_hi), 3), pval(s6(r$p)), EMD, num(s6(r$mde_at_p90_pct), 1)) }
write_table("SM6", c("Exposure", "Fixed effects", "Rakhine", "Period", "Observations (clusters)", "Elasticity", "p", "Adjusted p, Holm (BH)", "Smallest detectable difference (%)"), rows6,
  "Supplementary Material 6. Diet cost and local political violence, every specification",
  c(abA("ACLED", "BH", "CI", "JMMI", "MHWS", "WFP"),
    sprintf("Source: authors' calculations from %s, %s, %s and ACLED political-violence events (battles, explosions and remote violence, and violence against civilians).", SRC_WFP, SRC_JMMI, SRC_MHWS),
    paste0("Note: Each row regresses log diet cost on the log of one plus the stated exposure, with the stated fixed effects. Elasticities are given with 95% CIs from standard errors clustered by township (market and township designs) or ",
           sprintf("by state (state designs). For state designs, which have %d to %d clusters, p is from a wild cluster bootstrap (%d draws) and otherwise from the clustered standard error. Holm and BH adjustments were applied separately to ",
                   min(G3[design %in% c("state-month", "state-round"), clusters]), max(G3[design %in% c("state-month", "state-round"), clusters]), N_PERM),
           sprintf("the %d non-placebo and the %d placebo specifications. The smallest detectable difference is the cost difference, in per cent, between an unexposed place and one at the 90th percentile of exposure among exposed ", sum(!G3$placebo), sum(G3$placebo)),
           "places that the design could detect with 80% power at the 5% level. In the MHWS design the exposure is measured over each round's fielding window. The two-quote row relaxes the three-quote minimum for a price median. ",
           "Panel F is a robustness check outside the adjusted family: neighbouring townships are those sharing a boundary with the township (MIMU township boundaries), their events are summed, and distance bands count events by ",
           "great-circle distance from the market's coordinates; exposures within a row's model are entered together.")))

# ==== 6. Rakhine event study and items (Figure 5b-c, Supplementary Materials 5a, 5b, 5c) ===========================================
# Module S4. WFP market-month log five-group cost on market and month effects plus Rakhine x quarter, reference July-September
# 2023. One treated state, so inference is by permutation: every other state with markets before and after the event is treated in turn;
# p = share of states (Rakhine included) whose absolute estimate is at least Rakhine's, so p cannot fall below 1 / (placebos + 1).
# Robustness: placebo dates (November 2021 and 2022, data to October 2023), markets present in both 2023Q3 and 2024Q1, synthetic control on
# state-quarter costs (donors with every quarter 2021Q3-2024Q4; quadprog weights fit to 2023Q3), the other border states pooled against the
# interior (permutation over 499 random sets of the same size). By food: difference-in-differences of log price per kg in three windows
# against July 2020-October 2023, permutation over states. Module E3: the same contrast in MHWS vendor prices (state-round medians,
# rounds 7-9 against 1-6, Rakhine and the other border states each against the interior states, SE clustered by state).
set.seed(ST_SEED + 4)                                       # module S4 stream
D <- MK[!is.na(p5), .(vendor_id, admin1_cmp, month, ly = log(p5))][, q := qtr(month)]
INTERIOR <- c("MMR007_008", "MMR009", "MMR010", "MMR011", "MMR013", "MMR017", "MMR018")
BORDER <- c("MMR001", "MMR002", "MMR003", "MMR004", "MMR005", "MMR006", "MMR014", "MMR015", "MMR016")
REFQ <- "2023Q3"
es_fit <- function(d, tr, refq = REFQ) {
  d <- copy(d)[, tq := fifelse(admin1_cmp == tr, q, "none")]
  if (!any(d$tq == refq)) return(NULL)
  m <- tryCatch(feols(ly ~ i(tq, ref = c(refq, "none")) | vendor_id + month, d, warn = FALSE, notes = FALSE, vcov = "iid"), error = function(e) NULL); if (is.null(m)) return(NULL)
  cf <- coef(m); data.table(q = sub("tq::", "", names(cf)), b = cf)
}
summ <- function(es, post_from = "2023Q4") { if (is.null(es)) return(c(q4_23 = NA, q1_24 = NA, last = NA, post_mean = NA, pre_mean = NA, pre_maxabs = NA))
  c(q4_23 = es[q == "2023Q4", b][1], q1_24 = es[q == "2024Q1", b][1], last = es[q == "2026Q3", b][1], post_mean = mean(es[q >= post_from, b]),
    pre_mean = mean(es[q < "2023Q3", b]), pre_maxabs = max(abs(es[q < "2023Q3", b]))) }
perm_test <- function(d, tr, ctrl_pool, post_from = "2023Q4") {
  act <- summ(es_fit(d[admin1_cmp %in% c(tr, ctrl_pool)], tr), post_from)
  pl <- rbindlist(lapply(setdiff(ctrl_pool, tr), function(s) { x <- summ(es_fit(d[admin1_cmp %in% setdiff(ctrl_pool, tr)], s), post_from); as.data.table(as.list(x))[, state := s] }))
  pl <- pl[!is.na(post_mean)]
  pv <- sapply(names(act), function(k) if (is.na(act[[k]])) NA else (1 + sum(abs(pl[[k]]) >= abs(act[[k]]), na.rm = TRUE)) / (1 + sum(!is.na(pl[[k]]))))
  list(actual = act, placebo = pl, p = pv, n_placebo = nrow(pl)) }
OK_ST <- D[, .(pre = any(q <= REFQ & q >= "2023Q1"), post = any(q >= "2024Q1")), by = admin1_cmp][pre & post, admin1_cmp]
ALLC <- setdiff(OK_ST, "MMR012")
pt_main <- perm_test(D, "MMR012", ALLC)
bal <- D[q == REFQ, unique(vendor_id)]; bal <- intersect(bal, D[q == "2024Q1", unique(vendor_id)])
pt_bal <- perm_test(D[vendor_id %in% bal], "MMR012", intersect(ALLC, D[vendor_id %in% bal, unique(admin1_cmp)]))
ES_R <- es_fit(D, "MMR012")
ES_R <- merge(ES_R, D[admin1_cmp == "MMR012", .(rakhine_markets = uniqueN(vendor_id)), by = q], by = "q", all.x = TRUE)
PL_BAND <- rbindlist(lapply(ALLC, function(s) es_fit(D[admin1_cmp != "MMR012"], s)[, state := s]))
ES_R <- merge(ES_R, PL_BAND[, .(placebo_lo = quantile(b, 0.025), placebo_hi = quantile(b, 0.975), placebos = .N), by = q], by = "q", all.x = TRUE)
RAW <- D[, .(lp = mean(ly), markets = uniqueN(vendor_id)), by = .(q, rk = admin1_cmp == "MMR012")]
RAW <- dcast(RAW, q ~ rk, value.var = c("lp", "markets"))
PDATE <- rbindlist(lapply(list(c("2021Q3", "2021Q4", "2022Q1"), c("2022Q3", "2022Q4", "2023Q1")), function(fd) {
  dd <- D[month <= "2023-10"]; f <- function(s, dset) { e <- es_fit(dset, s, fd[1]); if (is.null(e)) NA else mean(e[q %in% fd[2:3], b]) }
  a <- f("MMR012", dd[admin1_cmp %in% c("MMR012", ALLC)]); pl <- sapply(ALLC, f, dset = dd[admin1_cmp != "MMR012"]); pl <- pl[!is.na(pl)]
  data.table(after = fd[1], q1 = fd[2], q2 = fd[3], estimate = a, p = (1 + sum(abs(pl) >= abs(a))) / (1 + length(pl)), n = length(pl)) }))
# Items (log price per kg), Rakhine against all other states
ITD <- as.data.table(WQ)[month >= "2020-07" & item != "salt", .(vendor_id, admin1_cmp, month, item, ly = log(price_per_kg))]
ITD[, win := fcase(month <= "2023-10", "pre", month <= "2024-03", "Nov 2023-Mar 2024", month <= "2024-12", "Apr-Dec 2024", default = "Jan 2025-Jul 2026")]
did_item <- function(d, tr) { d <- copy(d)[, tw := fifelse(admin1_cmp == tr & win != "pre", win, "none")]
  m <- tryCatch(feols(ly ~ i(tw, ref = "none") | vendor_id + month, d, warn = FALSE, notes = FALSE), error = function(e) NULL); if (is.null(m)) return(NULL); cf <- coef(m); setNames(cf, sub("tw::", "", names(cf))) }
ITR <- rbindlist(lapply(sort(unique(ITD$item)), function(k) { d <- ITD[item == k]; a <- did_item(d[admin1_cmp %in% c("MMR012", ALLC)], "MMR012"); if (is.null(a)) return(NULL)
  pl <- rbindlist(lapply(ALLC, function(s) { x <- did_item(d[admin1_cmp != "MMR012"], s); if (is.null(x)) NULL else as.data.table(as.list(x))[, state := s] }), fill = TRUE)
  rbindlist(lapply(names(a), function(w) data.table(item = k, window = w, estimate = a[[w]], pct = 100 * (exp(a[[w]]) - 1), p_perm = if (w %in% names(pl)) (1 + sum(abs(pl[[w]]) >= abs(a[[w]]), na.rm = TRUE)) / (1 + sum(!is.na(pl[[w]]))) else NA,
    placebos = if (w %in% names(pl)) sum(!is.na(pl[[w]])) else 0, rakhine_markets_post = ITD[item == k & admin1_cmp == "MMR012" & win == w, uniqueN(vendor_id)]))) }))
# Other border states one at a time (supports "no single state stood apart"; no random numbers), then pooled against the interior
BSTATE <- rbindlist(lapply(intersect(BORDER, ALLC), function(s) { pt <- perm_test(D[admin1_cmp != "MMR012"], s, ALLC); data.table(state = s, post_mean = pt$actual[["post_mean"]], p = pt$p[["post_mean"]], n = pt$n_placebo) }))
bd <- intersect(BORDER, ALLC); Dn <- D[admin1_cmp != "MMR012"]
pooled <- function(trs) { d <- copy(Dn)[, tq := fifelse(admin1_cmp %in% trs, q, "none")]; m <- feols(ly ~ i(tq, ref = c(REFQ, "none")) | vendor_id + month, d, warn = FALSE, notes = FALSE); cf <- coef(m); mean(cf[sub("tq::", "", names(cf)) >= "2023Q4"]) }
pa <- pooled(bd); ppool <- replicate(min(N_PERM, 499), pooled(sample(ALLC, length(bd))))
POOL <- data.table(estimate = pa, p = (1 + sum(abs(ppool) >= abs(pa))) / (1 + length(ppool)), n = length(ppool), states = length(bd))
# Synthetic control, state-quarter, 2021Q3-2024Q4
SQ <- SMW[!is.na(p5), .(ly = mean(log(p5))), by = .(geo, q = qtr(month))][q >= "2021Q3" & q <= "2024Q4"]
QS <- sort(unique(SQ$q)); full <- SQ[, .N, by = geo][N == length(QS), geo]; SQ <- SQ[geo %in% full]
synth <- function(tr, donors) { Y <- dcast(SQ[geo %in% c(tr, donors)], q ~ geo, value.var = "ly"); pre <- Y$q <= REFQ
  y1 <- Y[[tr]]; X <- as.matrix(Y[, donors, with = FALSE]); X0 <- X[pre, , drop = FALSE]; y0 <- y1[pre]
  k <- ncol(X0); Dm <- crossprod(X0) + diag(1e-8, k); dv <- crossprod(X0, y0)
  A <- cbind(rep(1, k), diag(k)); w <- quadprog::solve.QP(Dm, dv, A, c(1, rep(0, k)), meq = 1)$solution; w[w < 0] <- 0; w <- w / sum(w)
  gap <- y1 - X %*% w; list(q = Y$q, gap = as.vector(gap), w = setNames(w, donors), ratio = sqrt(mean(gap[!pre]^2)) / sqrt(mean(gap[pre]^2))) }
stopifnot("MMR012" %in% full, length(full) >= 4)
donors <- setdiff(full, "MMR012"); sc <- synth("MMR012", donors)
scp <- lapply(donors, function(s) synth(s, setdiff(donors, s)))
ratios <- c(sc$ratio, sapply(scp, `[[`, "ratio"))
SC <- data.table(q = sc$q, rakhine_gap = sc$gap)
SCW <- data.table(donor = unname(gname[donors]), weight = sc$w)
SCS <- data.table(estimate = mean(sc$gap[sc$q >= "2023Q4"]), p = mean(ratios >= ratios[1]), n = length(donors), pre_rmspe = sqrt(mean(sc$gap[sc$q <= REFQ]^2)))
# E3: MHWS vendor prices by food
G_E <- EXPO_E %>% select(geo, geog)
M3 <- prices %>% filter(source == "MHWS", !is.na(admin1_cmp)) %>% mutate(item = if_else(item %in% RICE_ITEMS, "rice", item)) %>%
  group_by(geo = admin1_cmp, round, month, item, vendor_id) %>% summarise(p = min(price_per_kg), .groups = "drop") %>%   # one quote per vendor (cheaper rice variety)
  group_by(geo, round, month, item) %>% summarise(p = median(p), n = n(), .groups = "drop") %>% filter(n >= 3) %>% left_join(G_E, by = "geo") %>%
  mutate(post = round >= 7, lp = log(p), rk = as.numeric(geog == "Rakhine" & post), bd = as.numeric(geog == "Other border states" & post))
M3 <- M3 %>% group_by(geo, item) %>% filter(any(post), any(!post)) %>% ungroup()
DMI <- bind_rows(lapply(unique(M3$item), function(k) { d <- M3 %>% filter(item == k) %>% mutate(unit = geo)
  m <- feols(lp ~ rk + bd | unit + month, d, cluster = ~geo, notes = FALSE)
  tibble(item = k, term = c("Rakhine x post", "other border states x post"), estimate = coef(m)[c("rk", "bd")], se_state_cluster = se(m)[c("rk", "bd")], n_obs = nobs(m), states = n_distinct(d$geo),
         vendors_quotes_rakhine = sum(d$n[d$geog == "Rakhine"])) })) %>% mutate(pct = 100 * (exp(estimate) - 1))

# ---- 6.1 Numbers ---------------------------------------------------------------------------------------------------------------------
AM <- pt_main$actual; APv <- pt_main$p; NPL <- pt_main$n_placebo
for (k in c("q4_23", "q1_24", "last", "post_mean", "pre_mean")) {
  add_num(paste0("rakhine_", k, "_logpts"), AM[[k]], "log points", sprintf("%d states", NPL + 1), sprintf("Rakhine minus other states, WFP five-group cost, %s, relative to July-September 2023", k), "3.4; Table 2; SM7a")
  add_num(paste0("rakhine_", k, "_pct"), pct_from_log(AM[[k]]), "%", sprintf("%d states", NPL + 1), sprintf("same, per cent (100 x (exp(b) - 1)), %s", k), "Abstract; 3.4; Discussion; Table 2; SM7a")
  add_num(paste0("rakhine_", k, "_p"), APv[[k]], "permutation p", sprintf("%d placebo states with this estimate", sum(!is.na(pt_main$placebo[[k]]))), sprintf("permutation p, %s", k), "3.4; Table 2; SM7a") }
add_num("rakhine_states_compared", NPL + 1, "states", "", "Rakhine and the placebo states with markets before and after the event", "2.6; 3.4; Table 2; Figure 4 note")
add_num("rakhine_min_p", 1 / (NPL + 1), "p", "", "smallest attainable permutation p (1/13)", "2.6; Discussion; Table 2; Figure 4 note")
add_num("rakhine_markets_q_from_apr2025_min", min(ES_R[q >= "2025Q2", rakhine_markets]), "markets", "", "fewest Rakhine markets with a complete basket per quarter from April 2025", "3.4")
add_num("rakhine_markets_q_from_apr2025_max", max(ES_R[q >= "2025Q2", rakhine_markets]), "markets", "", "most Rakhine markets with a complete basket per quarter from April 2025", "3.4")
for (i in seq_len(nrow(PDATE))) add_num(sprintf("rakhine_placebo_date_%s_p", PDATE$after[i]), PDATE$p[i], "permutation p", PDATE$n[i], sprintf("placebo event date after %s in Rakhine, mean of the next two quarters (%.3f log points)", PDATE$after[i], PDATE$estimate[i]), "3.4; SM7c")
add_num("rakhine_balanced_q1_24_pct", pct_from_log(pt_bal$actual[["q1_24"]]), "%", sprintf("%d markets", length(bal)), "Jan-Mar 2024 estimate on markets observed in both 2023Q3 and 2024Q1", "3.4; SM7c")
add_num("rakhine_synth_q1_24_pct", pct_from_log(SC[q == "2024Q1", rakhine_gap]), "%", sprintf("%d donors", length(donors)), "synthetic-control gap, January-March 2024", "3.4; SM7c")
for (k in c("onion", "tomato", "palm_oil", "egg", "pulses", "rice")) add_num(paste0("rakhine_item_", k, "_nov23_mar24_pct"), ITR[item == k & window == "Nov 2023-Mar 2024", pct], "%", ITR[item == k & window == "Nov 2023-Mar 2024", placebos] + 1,
  sprintf("%s price, Rakhine relative to other states, November 2023-March 2024 against July 2020-October 2023 (WFP)", k), "3.4; SM7b")
add_num("rakhine_item_rice_2025_26_pct", ITR[item == "rice" & window == "Jan 2025-Jul 2026", pct], "%", "", "rice price, Rakhine relative to other states, January 2025-July 2026 (WFP)", "3.4; SM7b")
add_num("rakhine_item_rice_2025_26_p", ITR[item == "rice" & window == "Jan 2025-Jul 2026", p_perm], "permutation p", "", "permutation p for the same", "3.4; SM7b")
for (k in c("rice", "fresh_fish", "chicken_meat")) add_num(paste0("rakhine_mhws_", k, "_pct"), DMI %>% filter(item == k, term == "Rakhine x post") %>% pull(pct), "%", DMI %>% filter(item == k, term == "Rakhine x post") %>% pull(states),
  sprintf("MHWS vendor price of %s, Rakhine relative to the interior, rounds 7-9 against 1-6", k), "3.4; SM7b")
add_num("mhws_other_border_max_abs_pct", max(abs(DMI %>% filter(term == "other border states x post") %>% pull(pct))), "%", "", "largest absolute premium of any food in the other border states, MHWS vendor prices (little premium)", "3.4")
add_num("border_pooled_pct", pct_from_log(POOL$estimate), "%", sprintf("%d border states; %d random sets", POOL$states, POOL$n), "other border states pooled against the interior, mean after October 2023 (WFP)", "3.4; Discussion; Table 2; SM7c")
add_num("border_pooled_p", POOL$p, "permutation p", POOL$n, "permutation p over random state sets of the same size", "3.4; Table 2; SM7c")
add_num("border_pooled_states", POOL$states, "states", "", "other border states with WFP markets before and after the event", "3.4; Table 2")
add_num("border_single_state_min_p", min(BSTATE$p), "permutation p", nrow(BSTATE), "smallest permutation p of a single other border state (mean post effect) - no single state stood apart", "3.4")

# ---- 6.2 Supplementary Materials 7a, 7b, 7c ------------------------------------------------------------------------------------------
QN <- list(Q1 = c("January", "March"), Q2 = c("April", "June"), Q3 = c("July", "September"), Q4 = c("October", "December"))
qlab <- function(q) { a <- QN[[substr(q, 5, 6)]]; paste0(a[1], EN, a[2], " ", substr(q, 1, 4)) }
pstr <- function(pv, nst) sprintf("%.3f (%d of %d)", pv, as.integer(round(pv * nst)), nst)
ES <- ES_R[order(q)]; RAWI <- RAW[order(q)]
pmap <- list("2023Q4" = "q4_23", "2024Q1" = "q1_24"); pmap[[ES$q[nrow(ES)]]] <- "last"
rows7a <- list(panel_row(paste0("A. Quarterly estimates relative to July", EN, "September 2023"), 8))
for (qq in c(ES$q[ES$q < REFQ], REFQ, ES$q[ES$q > REFQ])) { rw <- RAWI[q == qq]
  if (qq == REFQ) { rows7a[[length(rows7a) + 1]] <- c(qlab(qq), "0 (reference)", "0 (reference)", "", "", "", as.character(rw$markets_TRUE), as.character(rw$markets_FALSE)); next }
  r <- ES[q == qq]; nst <- as.integer(r$placebos) + 1L; p <- if (qq %in% names(pmap)) pstr(s6(APv[[pmap[[qq]]]]), nst) else ""
  bq <- if (qq %in% names(pmap)) AM[[pmap[[qq]]]] else r$b
  rows7a[[length(rows7a) + 1]] <- c(paste0(qlab(qq), if (qq == ES$q[nrow(ES)]) " (July only)" else ""), num(s6(bq), 3), num(pct_from_log(s6(bq)), 1), rng(s6(r$placebo_lo), s6(r$placebo_hi)), as.character(nst), p,
    as.character(r$rakhine_markets), as.character(rw$markets_FALSE)) }
rows7a[[length(rows7a) + 1]] <- panel_row("B. Means over quarters", 8)
for (kk in list(c("pre_mean", paste0("Before the event, July 2020", EN, "June 2023")), c("post_mean", "After the event, from October 2023"))) { nst <- NPL + 1L
  rows7a[[length(rows7a) + 1]] <- c(kk[2], num(s6(AM[[kk[1]]]), 3), num(pct_from_log(s6(AM[[kk[1]]])), 1), "", as.character(nst), pstr(s6(APv[[kk[1]]]), nst), "", "") }
write_table("SM7a", c("Quarter", "Log points", "Per cent", "Middle 95% of placebo states (log points)", "States compared", "Permutation p (rank)", "Rakhine markets", "Markets in other states"), rows7a,
  "Supplementary Material 7a. WFP diet cost in Rakhine relative to other states, by quarter",
  c(abA("WFP"), sprintf("Source: authors' calculations from %s.", SRC_WFP),
    paste0("Note: Event study of the log five-group cost in WFP markets with market and month effects and quarterly ", sprintf("Rakhine-by-time coefficients relative to July%sSeptember 2023. Per cent is 100 × (exp(b) − 1). ", EN),
           "Inference is by permutation: each other state with markets before and after the event was assigned the treatment in turn, and the placebo column gives the 2.5th to 97.5th percentiles of those placebo estimates. The permutation ",
           "p counts the states, Rakhine included, whose absolute estimate is at least as large as Rakhine's, so the rank is p times the number of states compared and p cannot fall below one over that number. Permutation p-values were ",
           "computed for the quarters shown and for the means in panel B only. Markets are those with a complete five-group basket in the quarter. The last quarter rests on July 2026, the last month of data.")))
WINS7 <- list(c("Nov 2023-Mar 2024", paste0("November 2023", EN, "March 2024")), c("Apr-Dec 2024", paste0("April", EN, "December 2024")), c("Jan 2025-Jul 2026", paste0("January 2025", EN, "July 2026")))
rows7b <- list(panel_row(paste0("A. WFP markets, Rakhine relative to other states, against July 2020", EN, "October 2023"), 8))
for (k in c("onion", "tomato", "palm_oil", "egg", "pulses", "rice")) for (wl in WINS7) { r <- ITR[item == k & window == wl[1]]
  rows7b[[length(rows7b) + 1]] <- c(FOODL[[k]], wl[2], num(s6(r$estimate), 3), num(s6(r$pct), 1), pval(s6(r$p_perm)), "", as.character(r$rakhine_markets_post), as.character(r$placebos + 1)) }
rows7b[[length(rows7b) + 1]] <- panel_row(paste0("B. MHWS vendor prices, rounds 7", EN, "9 against rounds 1", EN, "6, relative to interior states"), 8)
ML <- c(rice = "Rice", fresh_fish = "Fresh fish", fish_dried = "Dried fish", chicken_meat = "Chicken", onion = "Onion", cooking_oil = "Cooking oil", pulses = "Pulses", potato = "Potato", banana = "Banana")
for (k in names(ML)) for (tt in list(c("Rakhine x post", "Rakhine"), c("other border states x post", "Other border states"))) { r <- DMI %>% filter(item == k, term == tt[1])
  rows7b[[length(rows7b) + 1]] <- c(ML[[k]], tt[2], num(r$estimate, 3), num(r$pct, 1), "", num(r$se_state_cluster, 3), if (tt[2] == "Rakhine") cnt(r$vendors_quotes_rakhine) else "", as.character(r$states)) }
write_table("SM7b", c("Food", "Window or comparison", "Log points", "Per cent", "Permutation p", "SE (log points)", "Rakhine markets or vendor quotes", "States"), rows7b,
  "Supplementary Material 7b. Change in food prices in Rakhine relative to other states after November 2023, by food",
  c(abA("MHWS", "SE", "WFP"), sprintf("Source: authors' calculations from %s and %s.", SRC_WFP, SRC_MHWS),
    paste0("Note: Panel A gives difference-in-differences estimates of log price per kilogram in WFP markets, Rakhine against ", sprintf("all other states, for each window against July 2020%sOctober 2023, with permutation p-values over the other ", EN),
           sprintf("states (minimum 1/%d, or %s). States counts Rakhine and the placebo states. Panel B gives estimates from MHWS ", NPL + 1, sprintf("%.3f", 1 / (NPL + 1))),
           "state-round prices with state and round effects, in which Rakhine and the other border states are each compared ", sprintf("with the interior states, rounds 7%s9 (April 2024%sNovember 2025) against rounds 1%s6. Its SEs are clustered ", EN, EN, EN),
           "by state and are not reliable with one treated state. Rakhine vendor quotes are the quotes behind the Rakhine estimate. Per cent is 100 × (exp(b) − 1).")))
rows7c <- list(panel_row("A. Placebo event dates in Rakhine", 5))
for (i in seq_len(nrow(PDATE))) { r <- PDATE[i]; rows7c[[length(rows7c) + 1]] <- c(sprintf("Event placed after %s, mean of %s and %s", qlab(r$after), qlab(r$q1), qlab(r$q2)), num(s6(r$estimate), 3), num(pct_from_log(s6(r$estimate)), 1), pval(s6(r$p)), sprintf("Permutation over %d placebo states", r$n)) }
rows7c[[length(rows7c) + 1]] <- panel_row("B. Markets observed both before and after the event", 5)
KEYS <- c(q4_23 = paste0("October", EN, "December 2023"), q1_24 = paste0("January", EN, "March 2024"), last = "July 2026", post_mean = "Mean after the event", pre_mean = "Mean before the event")
for (k in names(KEYS)) rows7c[[length(rows7c) + 1]] <- c(sprintf("%s (%d markets)", KEYS[[k]], length(bal)), num(s6(pt_bal$actual[[k]]), 3), num(pct_from_log(s6(pt_bal$actual[[k]])), 1), pval(s6(pt_bal$p[[k]])), sprintf("Permutation over %d placebo states", pt_bal$n_placebo))
rows7c[[length(rows7c) + 1]] <- panel_row("C. Synthetic control, Rakhine minus synthetic Rakhine", 5)
rows7c[[length(rows7c) + 1]] <- c(paste0("Mean gap, October 2023", EN, "December 2024"), num(s6(SCS$estimate), 3), num(pct_from_log(s6(SCS$estimate)), 1), pval(s6(SCS$p)), sprintf("Rank of post-to-pre fit ratio among Rakhine and %d donor states", SCS$n))
for (i in which(SC$q >= REFQ)) rows7c[[length(rows7c) + 1]] <- c(paste0("Gap, ", qlab(SC$q[i])), num(s6(SC$rakhine_gap[i]), 3), num(pct_from_log(s6(SC$rakhine_gap[i])), 1), "", "")
rows7c[[length(rows7c) + 1]] <- panel_row("D. Other border states pooled", 5)
rows7c[[length(rows7c) + 1]] <- c(sprintf("%d border states against the interior, mean after October 2023", POOL$states), num(s6(POOL$estimate), 3), num(pct_from_log(s6(POOL$estimate)), 1), pval(s6(POOL$p)), sprintf("Permutation over %d random sets of %d states", POOL$n, POOL$states))
wtxt <- paste(sprintf("%s %.2f", SCW[order(-weight)]$donor, s6(SCW[order(-weight)]$weight)), collapse = ", ")
write_table("SM7c", c("Check", "Log points", "Per cent", "p", "Comparison"), rows7c, "Supplementary Material 7c. Robustness of the Rakhine estimates",
  c(abA("WFP"), sprintf("Source: authors' calculations from %s.", SRC_WFP),
    paste0(sprintf("Note: All estimates use the WFP five-group cost in log points relative to July%sSeptember 2023 unless stated. Per cent is 100 × (exp(b) − 1). Panel A moves the event to two earlier dates in Rakhine. Panel B ", EN),
           sprintf("repeats the event study on markets with a complete basket in both July%sSeptember 2023 and January%sMarch 2024. Panel C compares state-quarter costs in Rakhine with a weighted combination of donor states fitted ", EN, EN),
           sprintf("over July%sSeptember 2021 to July%sSeptember 2023 (fit error %.3f log points), with weights %s. Its p is the share of Rakhine and placebo states whose ratio of post-event to pre-event fit error is at least Rakhine's. ", EN, EN, SCS$pre_rmspe, wtxt),
           sprintf("Panel D treats the eight other border states together against the four interior states with WFP markets, with a p-value from %d random sets of the same size.", POOL$n))))

# ==== 7. Comparison with the 2015 zones (Figure 6) ===============================================================================
# Module E4. Ratios and ranks that can be compared with Mahrt et al. (2019) on its five agro-ecological zones (Hills, Dry, Delta,
# Coastal, Yangon; every state maps whole to one zone): (1) diet cost as a multiple of the same energy from the cheapest staple (2015: CoRD /
# CoCA; now: HDB / (cheaper rice variety's cost per kcal x 2,330), MHWS); (2) zone cost relative to the national value, population-weighted
# over the MHWS states with a basket in each of 2022-2025; (3) Spearman correlation of zone ranks with 2015; (4) share unable to afford in
# rounds 1 and 9 under the income rule and under a food-spending rule (seven-day food spending per HDB energy equivalent per day below the
# state HDB cost), household bootstrap within state (200 replicates, seed 20261116). Levels are not comparable across the two periods.
set.seed(FE_SEED)                                           # module E4 stream
ZONES <- c("Hills", "Dry", "Delta", "Coastal", "Yangon")
Z <- EXPO_E %>% select(geo, zone, pop)
P15 <- tribble(~zone, ~cora_kyat, ~cord_kyat, ~cordfp_kyat, ~cord_rel_national, ~cordfp_rel_national, ~cord_to_coca, ~cordfp_to_coca, ~unaff_cord_2010, ~unaff_cord_2015, ~unaff_cordfp_2015, ~median_food_exp_ae,
  "National", 317, 808, 1189, 1.00, 1.00, 2.5, 3.7, 32, 24, 52, 1140,
  "Hills", 378, 902, 1336, 1.12, 1.12, 2.4, 3.5, 36, 38, 69, 1039,
  "Dry", 361, 727, 1087, 0.90, 0.91, 2.0, 3.0, 25, 21, 50, 1081,
  "Delta", 289, 841, 1241, 1.04, 1.04, 2.9, 4.3, 27, 21, 47, 1197,
  "Coastal", 260, 830, 1072, 1.03, 0.90, 3.2, 4.1, 52, 32, 50, 1093,
  "Yangon", 248, 773, 1200, 0.96, 1.01, 3.1, 4.8, 40, 17, 47, 1366)    # Mahrt et al. (2019) Tables 6, 8, 9 and 10 (MPLCS, January-April 2015)
riceZ <- agg_state %>% filter(item %in% RICE_ITEMS) %>% group_by(source, geo, month) %>% summarise(rice_kcal = min(cost_per_kcal), .groups = "drop")
SZ <- cohd_state %>% filter(source == "MHWS", !is.na(cohd_mmk)) %>% select(source, geo, month, cohd_mmk, cohd_usd) %>% inner_join(riceZ, by = c("source", "geo", "month")) %>%
  mutate(multiple = cohd_mmk / (rice_kcal * 2330), year = substr(month, 1, 4)) %>% left_join(Z, by = "geo")
SY <- SZ %>% group_by(source, year, geo, zone, pop) %>% summarise(periods = n(), multiple = mean(multiple), cost_mmk = mean(cohd_mmk), cost_usd = mean(cohd_usd), .groups = "drop")
MY <- c("2022", "2023", "2024", "2025")
FX_M <- SY %>% filter(year %in% MY) %>% count(geo) %>% filter(n == length(MY)) %>% pull(geo)
zone_tab <- function(d) { nat <- d %>% summarise(m = weighted.mean(multiple, pop), c = weighted.mean(cost_usd, pop), ck = weighted.mean(cost_mmk, pop))
  d %>% group_by(zone) %>% summarise(states = n(), multiple = weighted.mean(multiple, pop), cost_mmk = weighted.mean(cost_mmk, pop), .groups = "drop") %>%
    mutate(rel_national = cost_mmk / nat$ck) %>% bind_rows(tibble(zone = "National", states = nrow(d), multiple = nat$m, cost_mmk = nat$ck, rel_national = 1)) }
ZT <- bind_rows(lapply(MY, function(y) zone_tab(SY %>% filter(year == y, geo %in% FX_M)) %>% mutate(year = y))) %>% group_by(year) %>%
  mutate(spread_high_low = max(rel_national[zone != "National"]) / min(rel_national[zone != "National"])) %>% ungroup()
costZ <- cohd_state %>% filter(source == "MHWS", !is.na(cohd_mmk)) %>% select(geo, month, cost = cohd_mmk)
HZ <- hh %>% filter(round %in% c(1, 9), !is.na(hhsize), hhsize >= 1, !is.na(admin1_cmp)) %>% select(round, month, hhid, geo = admin1_cmp, hhweight, hhsize, e_hdb, ae_mlcs, income_total_mmk, income_incomplete) %>%
  inner_join(costZ, by = c("geo", "month")) %>% left_join(nfl, by = "round") %>% left_join(FOOD7, by = c("round", "hhid")) %>% left_join(Z %>% select(geo, zone), by = "geo") %>%
  mutate(w = hhweight * hhsize, unaff_income = if_else(!income_incomplete, cost * e_hdb > income_total_mmk / 30.4 - nf_line * ae_mlcs, NA),
         unaff_food = if_else(!is.na(food7) & food7 > 0, food7 / 7 < cost * e_hdb, NA), food_ratio = food7 / 7 / e_hdb / cost)
st19 <- HZ %>% distinct(round, geo) %>% count(geo) %>% filter(n == 2) %>% pull(geo); HZ <- HZ %>% filter(geo %in% st19)
aff <- function(d) d %>% group_by(round, zone) %>% summarise(households_income = sum(!is.na(unaff_income)), households_food = sum(!is.na(unaff_food)), states = n_distinct(geo),
  unaff_income = weighted.mean(unaff_income, w, na.rm = TRUE), unaff_food = weighted.mean(unaff_food, w, na.rm = TRUE), .groups = "drop")
both <- function(d) bind_rows(aff(d), aff(d %>% mutate(zone = "National")))
A0 <- both(HZ)
AB <- replicate(FE_NB, { b <- HZ %>% group_by(round, geo) %>% slice_sample(prop = 1, replace = TRUE) %>% ungroup(); x <- both(b) %>% arrange(round, zone); cbind(x$unaff_income, x$unaff_food) }, simplify = "array")
A0 <- A0 %>% arrange(round, zone) %>% mutate(income_lo = apply(AB[, 1, ], 1, quantile, .025), income_hi = apply(AB[, 1, ], 1, quantile, .975), food_lo = apply(AB[, 2, ], 1, quantile, .025), food_hi = apply(AB[, 2, ], 1, quantile, .975))
rk <- function(x) rank(-x, ties.method = "average")
R15 <- P15 %>% filter(zone != "National")
RK <- bind_rows(
  lapply(MY, function(y) { d <- ZT %>% filter(year == y, zone != "National") %>% arrange(match(zone, R15$zone))
    tibble(measure = "cost relative to national", period = y, zone = d$zone, rank_now = rk(d$rel_national), rank_2015 = rk(R15$cord_rel_national[match(d$zone, R15$zone)])) }),
  lapply(MY, function(y) { d <- ZT %>% filter(year == y, zone != "National")
    tibble(measure = "diet cost as multiple of staple energy cost", period = y, zone = d$zone, rank_now = rk(d$multiple), rank_2015 = rk(R15$cord_to_coca[match(d$zone, R15$zone)])) }),
  lapply(c(1, 9), function(r) { d <- A0 %>% filter(round == r, zone != "National")
    bind_rows(tibble(measure = "share unable to afford, income rule", period = paste("round", r), zone = d$zone, rank_now = rk(d$unaff_income), rank_2015 = rk(R15$unaff_cord_2015[match(d$zone, R15$zone)])),
              tibble(measure = "share unable to afford, food-spending rule", period = paste("round", r), zone = d$zone, rank_now = rk(d$unaff_food), rank_2015 = rk(R15$unaff_cord_2015[match(d$zone, R15$zone)]))) })) %>%
  group_by(measure, period) %>% mutate(spearman_with_2015 = cor(rank_now, rank_2015, method = "spearman"), n_zones = n()) %>% ungroup()
sp <- function(m, p) RK %>% filter(measure == m, period == p) %>% pull(spearman_with_2015) %>% first()
add_num("zones_2015_multiple_national", P15$cord_to_coca[P15$zone == "National"], "ratio", "MPLCS 2015", "2015 least-cost recommended diet / staple-only diet (Mahrt et al. 2019, published)", "3.5")
for (y in c("2022", "2025")) { add_num(paste0("zones_multiple_national_", y), ZT %>% filter(year == y, zone == "National") %>% pull(multiple), "ratio", sprintf("%d states", length(FX_M)), sprintf("HDB cost / cost of the same energy from rice, %s, population-weighted over the MHWS states with a basket in each of 2022-2025", y), "3.5")
  add_num(paste0("zones_spread_", y), ZT %>% filter(year == y) %>% pull(spread_high_low) %>% first(), "ratio", "5 zones", sprintf("spread between zones (highest / lowest relative cost), %s", y), "3.5")
  add_num(paste0("zones_coastal_rel_", y), ZT %>% filter(year == y, zone == "Coastal") %>% pull(rel_national), "ratio", "", sprintf("coastal zone (Rakhine and Tanintharyi) cost relative to national, %s", y), "3.5")
  add_num(paste0("zones_spearman_multiple_", y), sp("diet cost as multiple of staple energy cost", y), "Spearman", "5 zones", sprintf("rank correlation with 2015, cost as a multiple of staple energy, %s", y), "3.5")
  add_num(paste0("zones_spearman_relcost_", y), sp("cost relative to national", y), "Spearman", "5 zones", sprintf("rank correlation with 2015, relative cost, %s (did not persist)", y), "3.5") }
add_num("zones_spread_2015", max(R15$cord_rel_national) / min(R15$cord_rel_national), "ratio", "5 zones", "spread between zones in 2015 (CoRD relative to national, published)", "3.5")
for (r in c(1, 9)) { add_num(sprintf("zones_spearman_income_r%d", r), sp("share unable to afford, income rule", paste("round", r)), "Spearman", "5 zones", sprintf("rank correlation with 2015, share unable to afford, income rule, round %d", r), "3.5")
  add_num(sprintf("zones_spearman_food_r%d", r), sp("share unable to afford, food-spending rule", paste("round", r)), "Spearman", "5 zones", sprintf("rank correlation with 2015, share unable to afford, food-spending rule, round %d", r), "3.5")
  x <- A0 %>% filter(round == r, zone == "National")
  add_num(sprintf("food_rule_unaff_r%d", r), 100 * x$unaff_food, "%", sprintf("%d states; %d households", x$states, x$households_food), sprintf("share unable to afford under the food-spending rule, round %d, states priced in rounds 1 and 9", r), "3.5")
  add_num(sprintf("food_rule_unaff_r%d_lo", r), 100 * x$food_lo, "%", FE_NB, "lower 95% limit, household bootstrap", "3.5"); add_num(sprintf("food_rule_unaff_r%d_hi", r), 100 * x$food_hi, "%", FE_NB, "upper 95% limit", "3.5") }

# ==== 8. Monitoring reach and the March 2025 coverage decomposition =================================================================
# Modules S5 (March 2025 cut) and S6 (market-level decomposition). Markets with any WFP retail quote in September 2024-February 2025;
# kept = any quote in March-August 2025. Linear probability models of being kept on state violence per 100,000 people (log, March 2024-
# February 2025) and township violence (log 1 + events), SE clustered by state, wild cluster bootstrap p (999 draws) where one regressor.
# Decomposition: change in the median five-group cost across WFP markets, February to March 2025 = price change on markets priced in both
# months + the rest (which markets reported).
set.seed(ST_SEED + 5)                                       # module S5 stream
wcb_p5 <- function(d, y, x, fe, cl, B = N_PERM) { d <- d[is.finite(d[[y]]) & is.finite(d[[x]])]
  dm <- if (length(fe) > 0) fixest::demean(as.matrix(d[, c(y, x), with = FALSE]), d[, fe, with = FALSE]) else scale(as.matrix(d[, c(y, x), with = FALSE]), scale = FALSE)
  yt <- dm[, 1]; xt <- dm[, 2]; g <- as.integer(factor(d[[cl]])); G <- max(g)
  tstat <- function(yy) { b <- sum(xt * yy) / sum(xt^2); u <- yy - b * xt; s <- rowsum(xt * u, g); b / sqrt(sum(s^2) / sum(xt^2)^2 * G / (G - 1)) }
  t0 <- tstat(yt); tb <- replicate(B, { v <- sample(c(-1, 1), G, TRUE); tstat(yt * v[g]) }); c(t = t0, p = mean(abs(tb) >= abs(t0)), G = G) }
WAny <- as.data.table(WQ)[, .(items = uniqueN(item)), by = .(vendor_id, admin1_cmp, month)]
relp <- MK[!is.na(p5)][, rel := log(p5) - median(log(p5)), by = month]
build_cut <- function(pre, post, ev_win) {
  P <- WAny[month %in% pre, .(items = max(items), months_pre = uniqueN(month)), by = .(vendor_id, admin1_cmp)]
  P[, kept := vendor_id %in% WAny[month %in% post, vendor_id]]
  P <- merge(P, MT, by = "vendor_id", all.x = TRUE)
  P <- merge(P, TS[month %in% ev_win, .(tsp_events = sum(events)), by = TS_PCODE], by = "TS_PCODE", all.x = TRUE)
  P <- merge(P, SMR[month %in% ev_win, .(st_events_pc = sum(events) / pop[1] * 1e5), by = .(admin1_cmp = state)], by = "admin1_cmp", all.x = TRUE)
  P <- merge(P, relp[month %in% pre, .(rel_price = mean(rel)), by = vendor_id], by = "vendor_id", all.x = TRUE)
  P[, `:=`(ltsp = log1p(tsp_events), lst = log(st_events_pc), keptn = as.numeric(kept))][] }
PC <- build_cut(months_seq("2024-09", "2025-02"), months_seq("2025-03", "2025-08"), months_seq("2024-03", "2025-02"))
# Specifications in S5's order. Specification 2 (township events, no state effects) is not reported; it is run because its wild bootstrap
# draws precede specification 3 in the same random-number stream.
SPEC5 <- list(list(f = keptn ~ lst, fe = NULL, x = "lst", d = "state events per 100k (log), no FE"),
              list(f = keptn ~ ltsp, fe = NULL, x = "ltsp", d = "township events (log 1+), no FE"),
              list(f = keptn ~ ltsp | admin1_cmp, fe = "admin1_cmp", x = "ltsp", d = "township events (log 1+), within state"),
              list(f = keptn ~ lst + items + months_pre + rel_price, fe = NULL, x = "lst", d = "state events per 100k, adjusted for items priced, regularity, pre-cut price level"),
              list(f = keptn ~ ltsp + items + months_pre + rel_price | admin1_cmp, fe = "admin1_cmp", x = "ltsp", d = "township events, within state, adjusted"))
R5 <- rbindlist(lapply(SPEC5, function(s) { dd <- PC[is.finite(get(s$x))]
  m <- feols(s$f, dd, cluster = ~admin1_cmp, warn = FALSE, notes = FALSE)
  w <- if (length(all.vars(s$f)) == 2) wcb_p5(dd, "keptn", s$x, s$fe, "admin1_cmp") else c(p = NA)
  data.table(spec = s$d, estimate = coef(m)[[s$x]], ci_lo = confint(m)[s$x, 1], ci_hi = confint(m)[s$x, 2], p = if (is.na(w[["p"]])) fixest::pvalue(m)[[s$x]] else w[["p"]],
             p_type = if (is.na(w[["p"]])) "cluster-robust" else "wild cluster bootstrap", n = nobs(m), clusters = uniqueN(dd$admin1_cmp)) }))
add_num("wfp_markets_before_cut", nrow(PC), "markets", "", "WFP markets with any retail quote September 2024-February 2025", "3.5; Table 1; SM1")
add_num("wfp_markets_kept_after_cut", sum(PC$kept), "markets", "", "of those, markets with any quote March-August 2025", "3.5; Table 1; SM1")
with(R5[1], { add_num("monitoring_kept_state_violence_pp", -100 * estimate, "percentage points fewer kept per log unit", sprintf("%d markets; %d states", n, clusters), "markets less often kept where state violence per head was higher (linear probability, sign reversed)", "3.5")
  add_num("monitoring_kept_state_violence_pp_lo", -100 * ci_hi, "points", "", "lower 95% limit (clustered by state)", "3.5"); add_num("monitoring_kept_state_violence_pp_hi", -100 * ci_lo, "points", "", "upper 95% limit", "3.5")
  add_num("monitoring_kept_state_violence_wild_p", p, "p", N_PERM, "wild cluster bootstrap p", "3.5") })
with(R5[4], { add_num("monitoring_kept_adjusted_pp", -100 * estimate, "percentage points fewer kept per log unit", sprintf("%d markets", n), "same, adjusted for foods priced, reporting regularity and pre-cut price level (markets with a complete basket before the cut)", "3.5")
  add_num("monitoring_kept_adjusted_pp_lo", -100 * ci_hi, "points", "", "lower 95% limit", "3.5"); add_num("monitoring_kept_adjusted_pp_hi", -100 * ci_lo, "points", "", "upper 95% limit", "3.5")
  add_num("monitoring_kept_adjusted_n", n, "markets", "", "markets in the adjusted model", "3.5") })
with(R5[3], add_num("monitoring_kept_within_state", 100 * estimate, "percentage points per log unit", sprintf("%d markets; p %.2f", n, p), "township violence within states (state effects): absent", "3.5"))
with(R5[5], add_num("monitoring_kept_within_state_adjusted", 100 * estimate, "percentage points per log unit", sprintf("%d markets; p %.2f", n, p), "township violence within states, adjusted", "3.5"))
mdec <- function(w1, w2) { a1 <- MK[!is.na(p5) & month %in% w1, .(y = mean(p5)), by = vendor_id]; a2 <- MK[!is.na(p5) & month %in% w2, .(y = mean(p5)), by = vendor_id]
  fx_ <- intersect(a1$vendor_id, a2$vendor_id); base <- median(a1$y); tot <- median(a2$y) - base; pr <- median(a2[vendor_id %in% fx_]$y) - median(a1[vendor_id %in% fx_]$y)
  data.table(n1 = nrow(a1), n2 = nrow(a2), n_fixed = length(fx_), total_pct = 100 * tot / base, price_pct = 100 * pr / base, coverage_pct = 100 * (tot - pr) / base) }
MD <- mdec("2025-02", "2025-03")
add_num("coverage_feb_mar2025_total_pct", MD$total_pct, "%", sprintf("%d -> %d markets", MD$n1, MD$n2), "change in the median five-group cost across WFP markets, February to March 2025 (kyat)", "3.5")
add_num("coverage_feb_mar2025_price_pct", MD$price_pct, "% of February level", sprintf("%d markets", MD$n_fixed), "price part: change in the median on markets priced in both months", "3.5")
add_num("coverage_feb_mar2025_coverage_pct", MD$coverage_pct, "% of February level", "", "coverage part: the rest (which markets reported)", "3.5")
add_num("coverage_feb_mar2025_markets_both", MD$n_fixed, "markets", "", "markets priced in both February and March 2025", "3.5")

# ==== 9. Minimum expenditure basket comparison ======================================================================================
# Module E5 on the frozen section 17 of 02_cohd_analysis.R (lines 877-897, copied verbatim below; writers removed). Both baskets
# priced from the same JMMI partner-interview state-month medians (all 11 MEB food items priced). MEB food component per person per day =
# itemised cost x 1.481 / 4.6 / 30.4 (basis c); HDB per average household member = HDB cost x MHWS round-9 HDB energy equivalents per member.
# Relation to violence: Spearman correlation across states of the mean ratio with ACLED events per 100,000 people, May 2025-August 2026,
# permutation p (5,000 permutations, seed 20261116).
set.seed(FE_SEED)                                           # module E5 stream
MEB_HH <- 4.6; TOPUP_A <- 0.326; CMWG_ITEMS <- 307167; CMWG_OTHER <- 147798; TOPUP_C <- CMWG_OTHER / CMWG_ITEMS; CMWG_FOOD <- 454966
mebq_all <- read_csv(file.path(FDB, "meb_food_basket.csv"), show_col_types = FALSE)
mebq <- mebq_all %>% filter(round == max(round)) %>% select(item, label, basket_unit, qty = quantity) %>% left_join(fii_all %>% select(item, hdb_group, kcal_per_kg_ap), by = "item") %>%
  mutate(kg_month = if_else(item == "palm_oil", qty * 0.92, qty), hdb_group = if_else(item == "fish_paste", "Condiment (fish paste)", hdb_group), kcal_month = kg_month * kcal_per_kg_ap)
jp <- price_raw %>% filter(source == "JMMI", !outlier, jmmi_origin == "partner_interview", item %in% mebq$item, !is.na(admin1_cmp)) %>%
  group_by(geo = admin1_cmp, month, item) %>% summarise(p = median(price_per_kg), nq = n(), .groups = "drop") %>% filter(nq >= MIN_QUOTES_STATE)
meb_sm <- jp %>% inner_join(mebq %>% select(item, kg_month, kcal_month), by = "item") %>% group_by(geo, month) %>%
  summarise(items = n(), meb_hh_month = sum(p * kg_month), kcal_month = sum(kcal_month), .groups = "drop") %>% filter(items == 11) %>%
  mutate(meb_a_pp_day = meb_hh_month * (1 + TOPUP_A) / MEB_HH / 30.4, meb_b_per_2330 = meb_hh_month / kcal_month * 2330, meb_c_pp_day = meb_hh_month * (1 + TOPUP_C) / MEB_HH / 30.4)
eq9 <- HH_AFF %>% filter(round == 9) %>% group_by(geo = admin1_cmp) %>% summarise(e_per_member = weighted.mean(e_ratio, hhweight * hhsize), .groups = "drop")
EQ9_NAT <- with(HH_AFF %>% filter(round == 9), weighted.mean(e_ratio, hhweight * hhsize))
MH <- meb_sm %>% inner_join(cohd_state %>% filter(source == "JMMI", !is.na(cohd_mmk)) %>% select(geo, geo_name, month, cohd_mmk, starts_with("cost_")), by = c("geo", "month")) %>%
  left_join(eq9, by = "geo") %>% mutate(e_per_member = coalesce(e_per_member, EQ9_NAT), hdb_avg_member = cohd_mmk * e_per_member)
LAST3M <- sort(unique(MH$month), decreasing = TRUE)[1:3]
# Check 9a (optional): state ratios over the last three months equal the reference series of the companion pipeline
# (hdb_vs_meb_by_state_jun_aug_2026.csv, ratio_c, 6 decimals). Skipped when the file is absent.
f_chk9a <- file.path(PATH_REFCHECK, "hdb_vs_meb_by_state_jun_aug_2026.csv")
if (file.exists(f_chk9a)) {
  fzm <- read_csv(f_chk9a, show_col_types = FALSE)
  ckm <- MH %>% filter(month %in% LAST3M) %>% group_by(geo) %>% summarise(r = mean(cohd_mmk / meb_c_pp_day)) %>% inner_join(fzm %>% select(geo, ratio_c), by = "geo")
  if (nrow(ckm) != nrow(fzm) || max(abs(ckm$r - ckm$ratio_c)) > 1e-5) stop("Check 9a failed: HDB / MEB ratios differ from the frozen series.")
  say("Check 9a passed: HDB / MEB ratios for %d states in June-August 2026 equal the frozen series (max abs diff %.1e).", nrow(ckm), max(abs(ckm$r - ckm$ratio_c)))
} else say("Check 9a skipped: %s not found (optional reference series; see code/paths.R).", f_chk9a)
G9 <- EXPO_E %>% select(geo, conflict_group, geog, ev_jmmi_per100k, ev_mhws_per100k)
SM9 <- MH %>% transmute(geo, geo_name, month, ratio_avg_member = hdb_avg_member / meb_c_pp_day) %>% left_join(G9, by = "geo")
ST9 <- SM9 %>% group_by(geo, geo_name, conflict_group, geog, ev_jmmi_per100k, ev_mhws_per100k) %>% summarise(months = n(), ratio_avg_member = mean(ratio_avg_member), .groups = "drop") %>% arrange(desc(ratio_avg_member))
rho9 <- cor(ST9$ratio_avg_member, ST9$ev_jmmi_per100k, method = "spearman")
p9 <- mean(replicate(5000, abs(cor(sample(ST9$ratio_avg_member), ST9$ev_jmmi_per100k, method = "spearman")) >= abs(rho9)))
add_num("meb_ratio_median", median(SM9$ratio_avg_member), "ratio", sprintf("%d state-months; %d states", nrow(SM9), n_distinct(SM9$geo)), "HDB per average household member / MEB food component (basis c), median over state-months", "Discussion; Table 2")
add_num("meb_ratio_p25", unname(quantile(SM9$ratio_avg_member, 0.25)), "ratio", nrow(SM9), "lower quartile", "Table 2")
add_num("meb_ratio_p75", unname(quantile(SM9$ratio_avg_member, 0.75)), "ratio", nrow(SM9), "upper quartile", "Table 2")
add_num("meb_state_months", nrow(SM9), "state-months", "", "JMMI state-months with the full MEB basket and an HDB cost", "Discussion; Table 1; Table 2")
add_num("meb_states", n_distinct(SM9$geo), "states", "", "states in the MEB comparison", "Discussion; Table 2")
add_num("meb_share_of_hdb", 100 / median(SM9$ratio_avg_member), "%", "", "MEB food component as a share of the HDB cost at the median ratio (just over half)", "Discussion")
add_num("meb_spearman_violence", rho9, "Spearman", sprintf("%d states", nrow(ST9)), "Spearman correlation across states of the mean HDB / MEB ratio with violence per 100,000 people, May 2025-August 2026", "Discussion")
add_num("meb_spearman_violence_p", p9, "permutation p", 5000, "permutation p", "Discussion")
# State range of the mean ratio (deterministic)
st9_min <- ST9 %>% slice_min(ratio_avg_member, n = 1); st9_max <- ST9 %>% slice_max(ratio_avg_member, n = 1)
add_num("meb_ratio_state_min", st9_min$ratio_avg_member, "ratio", st9_min$geo_name, "lowest state mean of the HDB / MEB ratio", "Results")
add_num("meb_ratio_state_max", st9_max$ratio_avg_member, "ratio", st9_max$geo_name, "highest state mean of the HDB / MEB ratio", "Results")
add_num("meb_share_state_min", 100 / st9_max$ratio_avg_member, "%", st9_max$geo_name, "MEB food component as a share of the HDB cost, lowest state", "Results")
add_num("meb_share_state_max", 100 / st9_min$ratio_avg_member, "%", st9_min$geo_name, "MEB food component as a share of the HDB cost, highest state", "Results")

# ==== 10. Supplementary Material 1 (methods of the 2019 study against this study) ==================================================
# Text kept as an input file (data/lookup/methods_pivot_table_final.csv, the authors' comparison table). The seasonality
# cell is replaced with the same-season wording and hyphens in number and month ranges become en dashes.
PIV <- read_csv(file.path(PATH_LOOKUP, "methods_pivot_table_final.csv"), show_col_types = FALSE, col_types = cols(.default = col_character()))
FIXED_SEASON <- paste0("Rounds fielded in the same season: hot pre-monsoon (April", EN, "June 2022, March", EN, "June 2023, April", EN, "June 2024), main harvest (October", EN, "December 2022 and 2024) and monsoon lean season (July", EN,
                       "August 2022, August", EN, "November 2023, July", EN, "November 2025)")
rows1 <- lapply(seq_len(nrow(PIV)), function(i) { cells <- as.character(unlist(PIV[i, ]))
  cells <- ifelse(startsWith(cells, "Rounds fielded in the same calendar months"), FIXED_SEASON, cells)
  cells <- gsub("(?<=\\d)-(?=\\d)", EN, cells, perl = TRUE)
  gsub(sprintf("(?<=[0-9a-z])-(?=(%s))", paste(MONTHS, collapse = "|")), EN, cells, perl = TRUE) })
alltxt <- paste(sapply(rows1, paste, collapse = " "), collapse = " ")
AB1 <- list(c("CoRD", "cost of a recommended diet"), c("CoRD-FP", "cost of a recommended diet with food preferences"), c("HDB", "Healthy Diet Basket"), c("IHLCA", "Integrated Household Living Conditions Assessment"),
            c("JMMI", "Joint Market Monitoring Initiative"), c("MHWS", "Myanmar Household Welfare Survey"), c("MLCS", "Myanmar Living Conditions Survey"), c("MPLCS", "Myanmar Poverty and Living Conditions Survey"),
            c("WFP", "World Food Programme"), c("FAO", "Food and Agriculture Organization of the United Nations"))
AB1 <- AB1[sapply(AB1, function(z) grepl(paste0("\\b", gsub("-", "\\\\-", z[1]), "\\b(?!-)"), alltxt, perl = TRUE))]
write_table("SM1", c("Element of method", "Mahrt et al. (2019), 2010 and 2015", "This study, 2020 to 2026", "Why the change was forced", "Likely direction of bias", "What remains comparable"), rows1,
  "Supplementary Material 1. Methods of the 2019 study set against the methods of this study",
  c(do.call(abbr, AB1), sprintf("Source: authors' comparison of the design reported by Mahrt et al. (2019) with the design of this study, which uses %s, %s and %s.", SRC_WFP, SRC_MHWS, SRC_JMMI),
    paste0("Note: Each row sets one element of the 2015 design against the element used here, the reason the change was forced, the likely direction of bias and what can still be compared. Levels of cost and of the share unable to ",
           "afford the diet cannot be compared across the two periods. Ratios, ranks and the direction of change can.")))

# ==== 11. Tables 1 and 2 =========================================================================================================
# Published layout of the manuscript tables; every number is inserted from the estimates above.
NV <- function(k) { x <- rbindlist(NUMS)[key == k, value]; if (length(x) != 1) stop("numbers: key not found or duplicated: ", k); x }
mon_short <- function(m) paste(month.abb[as.integer(substr(m, 6, 7))], substr(m, 1, 4))
mon_long <- function(m) paste(month.name[as.integer(substr(m, 6, 7))], substr(m, 1, 4))
fshort <- function(r) { a <- MHWS_W$from[r]; b <- MHWS_W$to[r]
  if (substr(a, 1, 4) == substr(b, 1, 4)) paste0(month.abb[as.integer(substr(a, 6, 7))], EN, mon_short(b)) else paste0(mon_short(a), EN, mon_short(b)) }
wfp_last <- max(WQ$month); jmmi_m <- range(prices$month[prices$source == "JMMI"])
rows_t1 <- list(
  c("WFP market monitoring", "World Food Programme, via the Humanitarian Data Exchange", paste0(mon_long(min(WQ$month)), EN, mon_long(wfp_last)),
    "Monthly retail prices of rice, pulses, palm oil, onion, tomato, egg and salt; five-group partial cost (no fruit)",
    sprintf("Purposive markets where WFP operates. Before the takeover %d%s%d markets a month with a complete basket, in %d border states and Rakhine; %d markets active September 2024%sFebruary 2025, %d afterwards",
            NV("wfp_pre_markets_complete_min"), EN, NV("wfp_pre_markets_complete_max"), NV("wfp_pre_states"), NV("wfp_markets_before_cut"), EN, NV("wfp_markets_kept_after_cut")),
    sprintf("%s screened item quotes from %s; %d fixed pre-takeover markets; %d fixed states; %s market-months in the conflict models", cnt(NV("wfp_quotes_from2020")), mon_long(min(WQ$month)),
            NV("wfp_fixed_markets"), NV("wfp_fixed_states"), cnt(NV("gradient_wfp_market_months_with_rakhine")))),
  c("MHWS food-vendor module", "IFPRI (Myanmar Household Welfare Survey)", paste0("Nine rounds, ", month.name[as.integer(substr(MHWS_W$from[1], 6, 7))], " ", substr(MHWS_W$from[1], 1, 4), EN, "November 2025"),
    "Vendor-reported prices of ten foods covering six food groups (nine in the main estimate, with potato as a scenario) (fruit from banana only)",
    sprintf("Respondents who sell food, within a national phone panel; up to %d states with a complete basket per round", max(NRS$states)),
    sprintf("%d states in both round 1 and round 9", NV("mhws_states_r1_r9"))),
  c("MHWS household module", "IFPRI", "Same nine rounds", "Household activity income by source, domestic and international remittances, household composition; community-reported daily wages by sex in construction and agriculture",
    "National phone panel, population weights",
    sprintf("%s%s%s households per round (remittance sample); %s (round 1) and %s (round 9) households in %d states for affordability; %s%s%s wage reports per wage type and round (%d states)",
            cnt(NV("remit_households_min")), EN, cnt(NV("remit_households_max")), cnt(NV("households_r1_14states")), cnt(NV("households_r9_14states")), NV("mhws_states_r1_r9"),
            cnt(round(NV("wage_reports_min"), -2)), EN, cnt(round(NV("wage_reports_max"), -2)), NV("wage_states"))),
  c("JMMI", "Cash and Markets Working Group (REACH); partner interviews only, WFP-supplied rows excluded", paste0(mon_long(jmmi_m[1]), EN, mon_long(jmmi_m[2])), "Vendor prices of ten foods covering six food groups; MEB food items",
    "Accessible townships, purposive",
    sprintf("%d township-months in %d townships, of which %d in %d townships enter the conflict models; %d state-months in %d states; %d state-months with the full MEB basket",
            NV("jmmi_township_months"), NV("jmmi_townships"), NV("jmmi_township_months_model"), NV("jmmi_townships_model"), NV("jmmi_state_months"), NV("jmmi_states"), NV("meb_state_months"))),
  c("Exchange rates", "Central Bank of Myanmar reference rate (World Bank real-time series); parallel rate compiled by the research team from secondary market sources and Spring Development Bank publications",
    paste0("January 2019", EN, mon_long(max(FXR$month))), "Official and parallel kyat per US dollar; parallel premium", "National, monthly", sprintf("%d months", NV("fx_months_table1"))),
  c("ACLED", "Armed Conflict Location & Event Data", paste0("January 2021", EN, mon_long(substr(ACS$last_event, 1, 7))), "Battles, explosions and remote violence, violence against civilians; placed in MIMU townships by coordinates",
    "All townships", sprintf("%s events", cnt(NV("acled_events")))),
  c("MPLCS 2015 (published estimates)", "Ministry of Planning and Finance with the World Bank; costed by Mahrt et al. (2019)", paste0("January", EN, "April 2015"),
    "Cost of a recommended diet and of calorie adequacy; share unable to afford relative to food spending, by agro-ecological zone", "Nationally representative", "3,648 households"))
write_table("Table1", c("Source", "Collector", "Period used", "What is priced or measured", "Coverage", "n"), rows_t1, "Table 1. Data sources used to price the diet and to describe the conflict economy",
  c("Abbreviations: ACLED, Armed Conflict Location & Event Data; JMMI, Joint Market Monitoring Initiative; MEB, minimum expenditure basket; MHWS, Myanmar Household Welfare Survey; MPLCS, Myanmar Poverty and Living Conditions Survey; WFP, World Food Programme.",
    "Source: authors' compilation from the sources listed.", "Note: none of the price sources is a probability sample of markets."))
pc1 <- function(k) paste0(num(NV(k), 1), "%")
cir <- function(k, d) rng(NV(paste0(k, "_lo")), NV(paste0(k, "_hi")), d)
hh_pair <- function(kk) sprintf("%d states; %s households", NV(paste0("states_", kk)), cnt(NV(paste0("households_", kk))))
rows_t2 <- list(
  c(sprintf("Share unable to afford, round 1 (%s), all priced states", fshort(1)), pc1("share_unaff_r1"), cir("share_unaff_r1", 1), sprintf("%d states; %s households", NV("states_r1_aff"), cnt(NV("households_r1_aff")))),
  c(sprintf("Share unable to afford, round %d (%s), highest round", WORST, fshort(WORST)), pc1(sprintf("share_unaff_r%d", WORST)), cir(sprintf("share_unaff_r%d", WORST), 1), sprintf("%d states; %s households", NV(sprintf("states_r%d_aff", WORST)), cnt(NV(sprintf("households_r%d_aff", WORST))))),
  c(sprintf("Share unable to afford, round 9 (%s)", fshort(9)), pc1("share_unaff_r9"), cir("share_unaff_r9", 1), sprintf("%d states; %s households", NV("states_r9_aff"), cnt(NV("households_r9_aff")))),
  c(paste0("Change, Oct", EN, "Dec rounds, 2022 to 2024 (points)"), num(NV("change_r4_r8"), 1), cir("change_r4_r8", 1), hh_pair("r4_r8")),
  c(paste0("Change, Jul", EN, "Nov rounds, 2022 to 2025 (points)"), num(NV("change_r3_r9"), 1), cir("change_r3_r9", 1), hh_pair("r3_r9")),
  c("Season-adjusted trend (points a year)", num(NV("trend_season_adjusted"), 1), cir("trend_season_adjusted", 1), "9 rounds"),
  c(paste0("Change, Jul", EN, "Nov rounds, 2022 to 2023 (points)"), num(NV("change_r3_r6"), 1), cir("change_r3_r6", 1), hh_pair("r3_r6")),
  c(paste0("Fall, Jul", EN, "Nov rounds, 2023 to 2025 (points)"), num(-NV("change_r6_r9"), 1), rng(-NV("change_r6_r9_hi"), -NV("change_r6_r9_lo"), 1), hh_pair("r6_r9")),
  c("MHWS six-group cost, round 9 / round 1, kyat", num(NV("mhws_kyat_r9_r1"), 2), cir("mhws_kyat_r9_r1", 2), sprintf("%d states", NV("mhws_states_r1_r9"))),
  c("Parallel rate over the same fielding windows, ratio", num(NV("parallel_rate_fielding_r9_r1"), 2), EMD, EMD),
  c("MHWS six-group cost, round 9 / round 1, US dollars", num(NV("mhws_usd_r9_r1"), 2), cir("mhws_usd_r9_r1", 2), sprintf("%d states", NV("mhws_states_r1_r9"))),
  c("WFP five-group cost, Sep 2025 / Jan 2022, kyat, fixed markets", num(NV("wfp_fixed_market_kyat_sep25_jan22"), 2), cir("wfp_fixed_market_kyat_sep25_jan22", 2),
    sprintf("%d fixed markets (%d and %d priced in the two months)", NV("wfp_fixed_markets"), NV("wfp_fixed_markets_priced_jan2022"), NV("wfp_fixed_markets_priced_sep2025"))),
  c(paste0("WFP five-group cost, 2024 / Jul 2020", EN, "Jan 2021, US dollars, fixed markets"), num(NV("wfp_fixed_market_usd_2024"), 2), cir("wfp_fixed_market_usd_2024", 2),
    sprintf("%d fixed markets (mean of %s a month in 2024)", NV("wfp_fixed_markets"), num(NV("wfp_pre_markets_still_priced_2024"), 0))),
  c(paste0("Pass-through, parallel rate to five-group cost, months 0", EN, "6"), num(NV("passthrough_6m_five_group"), 2), cir("passthrough_6m_five_group", 2), sprintf("%d months", NV("passthrough_months"))),
  c("Men's construction wage, person-days of the diet, round 1", num(NV("wage_constr_men_r1"), 2), cir("wage_constr_men_r1", 2), sprintf("%d states; %s reports", NV("wage_states"), cnt(NV("wage_constr_men_reports_r1")))),
  c("Men's construction wage, person-days of the diet, round 9", num(NV("wage_constr_men_r9"), 2), cir("wage_constr_men_r9", 2), sprintf("%d states; %s reports", NV("wage_states"), cnt(NV("wage_constr_men_reports_r9")))),
  c("Households receiving remittances, round 1", pc1("remit_share_hh_r1"), cir("remit_share_hh_r1", 1), sprintf("%s households", cnt(NV("remit_households_r1")))),
  c("Households receiving remittances, round 9", pc1("remit_share_hh_r9"), cir("remit_share_hh_r9", 1), sprintf("%s households", cnt(NV("remit_households_r9")))),
  c("Rise in share unable if remittances removed, round 9 (points)", num(NV("remit_cf_r9_all_states"), 1), cir("remit_cf_r9_all_states", 1), sprintf("%s households", cnt(NV("households_r9_aff")))),
  c("Conflict elasticity, WFP markets excl. Rakhine", num(NV("gradient_wfp_excl_rakhine"), 3), cir("gradient_wfp_excl_rakhine", 3),
    sprintf("%s market-months; %d townships", cnt(NV("gradient_wfp_excl_rakhine_n")), NV("gradient_wfp_excl_rakhine_townships"))),
  c("Minimum detectable cost difference at 90th percentile of exposure", paste0(num(NV("gradient_wfp_excl_rakhine_mde"), 1), "%"), EMD, "same"),
  c(sprintf("Rakhine vs other states, Jan%sMar 2024 (permutation p %s)", EN, sprintf("%.3f", NV("rakhine_q1_24_p"))), paste0(num(NV("rakhine_q1_24_pct"), 0), "%"),
    sprintf("rank %d of %d states", as.integer(round(NV("rakhine_q1_24_p") * NV("rakhine_states_compared"))), NV("rakhine_states_compared")), sprintf("%d states", NV("rakhine_states_compared"))),
  c(sprintf("Rakhine vs other states, mean of post-event quarters (p %s)", sprintf("%.3f", NV("rakhine_post_mean_p"))), paste0(num(NV("rakhine_post_mean_pct"), 0), "%"),
    sprintf("rank %d of %d states", as.integer(round(NV("rakhine_post_mean_p") * NV("rakhine_states_compared"))), NV("rakhine_states_compared")), sprintf("%d states", NV("rakhine_states_compared"))),
  c(sprintf("Other border states pooled vs interior, post-event (p %s)", sprintf("%.3f", NV("border_pooled_p"))), paste0(num(NV("border_pooled_pct"), 0), "%"), EMD, sprintf("%d border states", NV("border_pooled_states"))),
  c("HDB / MEB food component, median", num(NV("meb_ratio_median"), 2), paste0("IQR ", rng(NV("meb_ratio_p25"), NV("meb_ratio_p75"), 2)), sprintf("%d state-months, %d states", NV("meb_state_months"), NV("meb_states"))))
write_table("Table2", c("Quantity", "Estimate", "95% CI", "n"), rows_t2, "Table 2. Headline estimates",
  c("Abbreviations: CI, confidence interval; HDB, Healthy Diet Basket; IQR, interquartile range; MEB, minimum expenditure basket; MHWS, Myanmar Household Welfare Survey; WFP, World Food Programme.",
    "Source: authors' calculations from WFP market monitoring (July 2020 to July 2026), MHWS rounds 1 to 9 (December 2021 to November 2025), JMMI (May 2025 to August 2026) and ACLED event data.",
    "Note: intervals come from bootstrap resampling of vendors, households or markets as described in Section 2.7. Estimates based on permutation inference have no conventional interval, and the permutation p-value and rank are given instead. The number of households for paired comparisons is the pooled number in the two rounds."))

# ==== 12. Figures =================================================================================================================
# PNG, 300 dpi, white background, no titles or footnotes inside figures (legends are in the manuscript), bold lower-case panel tags, no maps.
# Theme: theme_nature() copied from 02_cohd_analysis.R lines 1133-1138 (the house figure style). Okabe-Ito colours with fixed meanings:
# orange = parallel exchange rate and vermillion = Rakhine (or estimates that include Rakhine) wherever they appear, and nowhere else;
# black = official rate; blue = WFP fixed markets (and estimates without Rakhine in Figure 5a); sky blue = WFP fixed markets outside
# Rakhine; bluish green = WFP fixed states; reddish purple = MHWS. Seasons (Figures 2 and 3): post-harvest dry black, hot pre-monsoon reddish
# purple, monsoon lean blue, main harvest bluish green.
theme_nature <- function(base = 9) theme_classic(base_size = base) + theme(
  axis.line = element_line(colour = "grey20", linewidth = 0.35), axis.ticks = element_line(colour = "grey20", linewidth = 0.35), axis.ticks.length = unit(2, "pt"),
  axis.text = element_text(colour = "grey20"), axis.title = element_text(colour = "grey20"), panel.grid = element_blank(),
  legend.position = "top", legend.justification = "left", legend.title = element_blank(), legend.key.size = unit(0.35, "cm"), legend.text = element_text(size = base - 1), legend.margin = margin(0, 0, 0, 0),
  strip.background = element_blank(), strip.text = element_text(hjust = 0, face = "bold", colour = "grey20", size = base),
  plot.tag = element_text(face = "bold", size = base + 2), plot.background = element_rect(fill = "white", colour = NA), plot.margin = margin(4, 8, 4, 4))
TH <- theme_nature(8)
C_PAR <- "#E69F00"; C_OFF <- "#000000"; C_FM <- "#0072B2"; C_FMX <- "#56B4E9"; C_FS <- "#009E73"; C_MH <- "#CC79A7"; C_RK <- "#D55E00"; C_NR <- "#0072B2"
SEAS_COL <- c("Post-harvest dry (Dec–Feb)" = "#000000", "Hot, pre-monsoon (Mar–Jun)" = "#CC79A7", "Monsoon (Jul–Nov)" = "#0072B2", "Main harvest (Oct–Dec)" = "#009E73")
seas_key <- function(r) names(SEAS_COL)[match(SEAS[as.character(r)], c("Post-harvest dry", "Hot, pre-monsoon", "Monsoon", "Main harvest"))]
save_fig <- function(p, n, w, h) ggsave(file.path(FIGO, paste0("Figure", n, ".png")), p, width = w, height = h, units = "cm", dpi = 300, bg = "white")
mdate <- function(m) as.Date(paste0(m, "-15"))
rlab <- function(r) sprintf("R%d\n%s\n%s", r, format(mon(MHWS_W$from[r]), "%b %y"), format(mon(MHWS_W$to[r]), "%b %y"))
tag_theme <- theme(plot.tag = element_text(face = "bold", size = 10))

# ---- Figure 2: share unable to afford by round and season (a), median income relative to household diet cost (b) ---------------------
F1D <- copy(RQ)[, `:=`(x = round, season = factor(seas_key(round), levels = names(SEAS_COL)))]
F1L <- rbind(F1D[, .(x, season, y = 100 * share_fixed, lo = 100 * share_fixed_lo, hi = 100 * share_fixed_hi, set = sprintf("%d states priced in all rounds", length(FIX9)))],
             F1D[, .(x = x + 0.22, season, y = 100 * share_all, lo = NA_real_, hi = NA_real_, set = "All priced states (text, Table 1)")])
F1L[, set := factor(set, levels = unique(set))]
f1a <- ggplot(F1L, aes(x, y, colour = season)) +
  geom_line(data = F1L[set == levels(set)[1]], aes(group = season), linewidth = 0.4, alpha = 0.8) +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.15, linewidth = 0.4, na.rm = TRUE) +
  geom_point(aes(shape = set), size = 1.9, fill = "white", stroke = 0.6) +
  scale_shape_manual(values = c(16, 21)) + scale_colour_manual(values = SEAS_COL, drop = FALSE) +
  scale_x_continuous(breaks = 1:9, labels = rlab(1:9)) + scale_y_continuous(limits = c(50, 80), breaks = seq(50, 80, 5)) +
  labs(x = NULL, y = "Unable to afford the diet (%)") + TH + theme(axis.text.x = element_text(size = 6.5)) +
  guides(colour = guide_legend(nrow = 2, order = 1), shape = guide_legend(nrow = 2, order = 2))
f1b <- ggplot(F1D, aes(x, income_to_diet_median, colour = season)) + geom_hline(yintercept = 1, colour = "grey70", linewidth = 0.3) +
  geom_line(aes(group = season), linewidth = 0.4, alpha = 0.8) + geom_errorbar(aes(ymin = ratio_lo, ymax = ratio_hi), width = 0.15, linewidth = 0.4) + geom_point(size = 1.9) +
  scale_colour_manual(values = SEAS_COL, drop = FALSE, guide = "none") + scale_x_continuous(breaks = 1:9, labels = rlab(1:9)) +
  labs(x = NULL, y = "Median income /\nhousehold diet cost") + TH + theme(axis.text.x = element_text(size = 6.5))
save_fig((f1a / f1b) + plot_layout(heights = c(1.4, 1)) + plot_annotation(tag_levels = "a") & tag_theme, 2, 17, 14)

# ---- Figure 3: exchange rates (a, b) and the diet's cost in kyat and dollars (c WFP, d MHWS); parallel rate orange in every panel --------
FP <- FXM %>% filter(month >= "2019-01", month <= "2026-09") %>% mutate(date = mon(month))
RNG2 <- range(FP$date)
f2a <- ggplot(FP) + geom_vline(xintercept = as.Date("2021-02-01"), linetype = "dashed", linewidth = 0.25, colour = "grey50") +
  geom_ribbon(aes(date, ymin = par_buy, ymax = par_sell), fill = C_PAR, alpha = 0.3) +
  geom_line(aes(date, official, colour = "Official reference rate"), linewidth = 0.5) + geom_line(aes(date, parallel, colour = "Parallel-market rate (band: buying to selling)"), linewidth = 0.5, na.rm = TRUE) +
  scale_colour_manual(values = c("Official reference rate" = C_OFF, "Parallel-market rate (band: buying to selling)" = C_PAR)) +
  scale_y_log10(breaks = c(1500, 2000, 3000, 4000, 5000), labels = scales::comma) + scale_x_date(limits = RNG2, date_breaks = "1 year", date_labels = "%Y") +
  labs(x = NULL, y = "Kyat per US dollar (log scale)") + TH + guides(colour = guide_legend(nrow = 2))
f2b <- ggplot(FP %>% filter(!is.na(premium))) + geom_col(aes(date, 100 * premium), fill = C_PAR, width = 22) + geom_hline(yintercept = 100, linetype = "dotted", linewidth = 0.25) +
  scale_x_date(limits = RNG2, date_breaks = "1 year", date_labels = "%Y") + labs(x = NULL, y = "Parallel premium over\nthe official rate (%)") + TH
I2 <- copy(IDX)[, ser := fcase(grepl("^fixed-market \\(", series), sprintf("WFP, %d pre-coup markets", length(FIXM)), grepl("excluding Rakhine", series), sprintf("WFP, same markets outside Rakhine (%d)", uniqueN(FMDx$vendor_id)),
  default = sprintf("WFP, %d fixed states", length(FIXS)))][, `:=`(date = mdate(month), cur = fifelse(cur == "MMK", "Kyat", "US dollars (parallel rate)"))]
SER_COL <- setNames(c(C_FM, C_FMX, C_FS, C_PAR), c(sprintf("WFP, %d pre-coup markets", length(FIXM)), sprintf("WFP, same markets outside Rakhine (%d)", uniqueN(FMDx$vendor_id)), sprintf("WFP, %d fixed states", length(FIXS)), "Parallel exchange rate"))
FXI <- unique(I2[, .(date, index = fx_index)])[, `:=`(cur = "Kyat", ser = "Parallel exchange rate")]
L2 <- rbind(I2[, .(date, index, cur, ser)], FXI)
f2c <- ggplot() + geom_hline(yintercept = 1, colour = "grey75", linewidth = 0.3) +
  geom_ribbon(data = I2, aes(date, ymin = lo, ymax = hi, fill = ser), alpha = 0.15, colour = NA) +
  geom_line(data = L2, aes(date, index, colour = ser, linetype = ser), linewidth = 0.5) +
  geom_vline(xintercept = as.Date("2021-02-01"), colour = "grey55", linewidth = 0.3, linetype = "dotted") +
  facet_wrap(~cur, scales = "free_y") + scale_colour_manual(values = SER_COL, breaks = names(SER_COL)) + scale_fill_manual(values = SER_COL, guide = "none") +
  scale_linetype_manual(values = setNames(c("solid", "solid", "solid", "22"), names(SER_COL)), breaks = names(SER_COL)) +
  labs(x = NULL, y = "Index, Jul 2020\u2013Jan 2021 = 1") + TH + guides(colour = guide_legend(nrow = 2), linetype = guide_legend(nrow = 2))
# MHWS by round on the states priced in rounds 1 and 9 (mean over those priced in each round), relative to round 1; vendor-bootstrap intervals
csM <- as.data.table(cohd_state)[source == "MHWS" & !is.na(cohd_mmk), .(geo, month, cohd_mmk, cohd_usd)]
relM <- function(Dd, v) rbindlist(lapply(MHWS_MONTHS, function(m) { g <- intersect(Dd[month == m & geo %in% ss, geo], Dd[month == MHWS_MONTHS[1], geo])
  data.table(month = m, states = length(g), r = Dd[month == m & geo %in% g, mean(get(v))] / Dd[month == MHWS_MONTHS[1] & geo %in% g, mean(get(v))]) }))
DMf <- DM[!is.na(cohd_mmk)]
MHp <- rbind(relM(csM, "cohd_mmk")[, cur := "Kyat"], relM(csM, "cohd_usd")[, cur := "US dollars (parallel rate)"])
MHb <- rbind(DMf[, relM(.SD, "cohd_mmk"), by = b][, cur := "Kyat"], DMf[, relM(.SD, "cohd_usd"), by = b][, cur := "US dollars (parallel rate)"])
F2D <- merge(MHp, MHb[, .(lo = quantile(r, 0.025), hi = quantile(r, 0.975)), by = .(month, cur)], by = c("month", "cur"))[, date := mdate(month)]
stopifnot(abs(F2D[month == "2025-09" & cur == "Kyat", r] - NV("mhws_kyat_r9_r1")) < 1e-12)
FXW <- as.data.table(fxw)[, .(month, fxi = fx_window_mean / fx_window_mean[1])][, `:=`(cur = "Kyat", date = mdate(month))]
MCOL <- c("MHWS six-group cost, 14 states" = C_MH, "Parallel exchange rate (fielding-window mean)" = C_PAR)
names(MCOL)[1] <- sprintf("MHWS six-group cost, %d states", length(ss))
f2d <- ggplot(F2D, aes(date, r, colour = names(MCOL)[1])) + geom_hline(yintercept = 1, colour = "grey75", linewidth = 0.3) +
  geom_line(data = FXW, aes(date, fxi, colour = names(MCOL)[2]), linetype = "22", linewidth = 0.6) +
  geom_line(linewidth = 0.5) + geom_errorbar(aes(ymin = lo, ymax = hi), width = 30, linewidth = 0.4) + geom_point(size = 1.6) +
  geom_text(data = F2D[month == "2025-09"], aes(label = sprintf("%.2f", r)), size = 2.6, nudge_x = 120, hjust = 0, show.legend = FALSE) +
  facet_wrap(~cur, scales = "free_y") + scale_x_date(limits = as.Date(c("2021-12-01", "2026-06-01"))) + scale_colour_manual(values = MCOL, breaks = names(MCOL)) +
  guides(colour = guide_legend(override.aes = list(linetype = c("solid", "22"), shape = c(16, NA)))) +
  labs(x = NULL, y = "MHWS six-group cost,\nround 1 (Jan 2022) = 1") + TH
save_fig(((f2a | f2b) + plot_layout(widths = c(1.25, 1))) / f2c / f2d + plot_layout(heights = c(1, 1.15, 1)) + plot_annotation(tag_levels = "a") & tag_theme, 3, 18, 25)

# ---- Figure 4: wage purchasing power by sex and sector (a), income by source per round (b) -------------------------------------------
F3W <- WR %>% mutate(sector = ifelse(grepl("^constr", wage_type), "Construction", "Agriculture"), sex = ifelse(grepl("female", wage_type), "Women", "Men"),
  date = mdate(MHWS_MONTHS[round]), season = factor(seas_key(round), levels = names(SEAS_COL)), sector = factor(sector, levels = c("Construction", "Agriculture")))
f3a <- ggplot(F3W, aes(date, hdb_person_days)) + geom_line(aes(linetype = sex, colour = sex, group = sex), linewidth = 0.45) +
  geom_errorbar(aes(ymin = ci_lo, ymax = ci_hi, colour = sex), width = 25, linewidth = 0.3) +
  geom_point(aes(fill = season, shape = sex), size = 2, stroke = 0.35, colour = "black") + facet_wrap(~sector) +
  scale_colour_manual(values = c(Men = "black", Women = "grey45")) + scale_linetype_manual(values = c(Men = 1, Women = 2)) +
  scale_shape_manual(values = c(Men = 21, Women = 24)) + scale_fill_manual(values = SEAS_COL, drop = FALSE) +
  scale_x_date(breaks = mdate(MHWS_MONTHS), labels = paste0("R", 1:9)) + scale_y_continuous(limits = c(1.7, 4.3), breaks = 2:4) +
  labs(x = "MHWS round", y = "Person-days of the diet\nbought by one day's wage") + TH +
  guides(fill = guide_legend(override.aes = list(shape = 22, size = 3), nrow = 2, order = 2), colour = guide_legend(order = 1), linetype = guide_legend(order = 1), shape = guide_legend(order = 1))
SRC_F <- c("casual wage work" = "Casual wage work", "salaried work" = "Salaried work", "own farm, livestock or fishing" = "Own farm, livestock, fishing", "non-farm enterprise" = "Non-farm enterprise",
           "rent" = "Rent", "remittances, domestic" = "Remittances, domestic", "remittances, international" = "Remittances, international")
SRC_COL <- c("Casual wage work" = "#0072B2", "Salaried work" = "#56B4E9", "Own farm, livestock, fishing" = "#009E73", "Non-farm enterprise" = "#F0E442",
             "Rent" = "#999999", "Remittances, domestic" = "#CC79A7", "Remittances, international" = "#000000")
F3I <- INC %>% filter(source != "total") %>% mutate(source = factor(SRC_F[source], levels = rev(SRC_F)))
seas_short <- SEASON_SHORT   # same short season names as the text (the old "Monsoon lean" key printed NA)
f3b <- ggplot(F3I, aes(factor(round), mean_pc_day_hdb_days)) + geom_col(aes(fill = source), width = 0.72, colour = "white", linewidth = 0.15) +
  scale_fill_manual(values = SRC_COL, breaks = unname(SRC_F)) + scale_x_discrete(labels = sprintf("R%d\n%s\n%s", 1:9, format(mon(MHWS_MONTHS), "%b %y"), seas_short[SEAS[as.character(1:9)]])) +
  scale_y_continuous(breaks = seq(0, 3, 0.5), expand = expansion(mult = c(0, 0.03))) +
  labs(x = NULL, y = "Mean income per person per day,\nperson-days of the diet") + TH + guides(fill = guide_legend(nrow = 3))
save_fig((f3a / f3b) + plot_layout(heights = c(1, 1.05)) + plot_annotation(tag_levels = "a") & tag_theme, 4, 18, 18)

# ---- Figure 5: conflict gradient (a), Rakhine event study (b), Rakhine by food (c) -----------------------------------------------------
F4A <- G3[placebo == FALSE & exposure %in% c("events_3", "events_3_pc", "win") & period %in% c("Jul 2020-Jul 2026", "rounds 1-9", "May 2025-Aug 2026") &
          fe %in% c("vendor_id + month", "geo + month", "TS_PCODE + month") & design %in% c("market-month", "state-month", "state-round", "township-month")]
ULEV <- c("WFP markets\n(township events)", "JMMI townships\n(township events)", "WFP states\n(events per 100,000)", "JMMI states\n(events per 100,000)", "MHWS states\n(events per 100,000)")
F4A[, unit := factor(fcase(source == "WFP" & design == "market-month", ULEV[1], source == "JMMI" & design == "township-month", ULEV[2], source == "WFP" & design == "state-month", ULEV[3],
                           source == "JMMI" & design == "state-month", ULEV[4], source == "MHWS", ULEV[5]), levels = rev(ULEV))]
F4A[, smp := factor(fifelse(sample == "all", "With Rakhine", "Without Rakhine"), levels = c("With Rakhine", "Without Rakhine"))]
mde_lab <- F4A[, .(lab = sprintf("Smallest detectable %.0f%% (%.0f%% with Rakhine)", mde_at_p90_pct[smp == "Without Rakhine"], mde_at_p90_pct[smp == "With Rakhine"])), by = unit]
f4a <- ggplot(F4A, aes(estimate, unit, colour = smp)) + geom_vline(xintercept = 0, colour = "grey60", linewidth = 0.3) +
  geom_pointrange(aes(xmin = ci_lo, xmax = ci_hi), position = position_dodge(width = 0.55), size = 0.22, linewidth = 0.5) +
  geom_text(data = mde_lab, aes(x = 0.47, y = unit, label = lab), inherit.aes = FALSE, size = 2.3, hjust = 1, colour = "grey30") +
  scale_colour_manual(values = c("With Rakhine" = C_RK, "Without Rakhine" = C_NR)) + scale_x_continuous(limits = c(-0.1, 0.47), breaks = seq(-0.1, 0.2, 0.05)) +
  labs(x = "Elasticity of diet cost to (1 + violent events), 95% CI", y = NULL) + TH
F4B <- rbind(ES_R[, .(date = as.Date(paste0(substr(q, 1, 4), "-", sprintf("%02d", (as.integer(substr(q, 6, 6)) - 1) * 3 + 2), "-15")), b, placebo_lo, placebo_hi)],
             data.table(date = as.Date("2023-08-15"), b = 0, placebo_lo = 0, placebo_hi = 0))[order(date)]
f4b <- ggplot(F4B, aes(date, b)) + geom_ribbon(aes(ymin = placebo_lo, ymax = placebo_hi), fill = "grey85") + geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
  geom_vline(xintercept = as.Date("2023-11-13"), linetype = "dashed", colour = "grey35", linewidth = 0.4) +
  geom_line(colour = C_RK, linewidth = 0.6) + geom_point(colour = C_RK, size = 1.3) +
  scale_y_continuous(breaks = seq(-0.25, 1, 0.25), sec.axis = sec_axis(~ 100 * (exp(.) - 1), name = "Difference (%)", breaks = c(-20, 0, 25, 50, 100, 150))) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") + labs(x = NULL, y = "Rakhine minus other states\n(log points)") + TH
F4C <- copy(ITR)[, food := FOODL[item]]
ord <- F4C[window == "Nov 2023-Mar 2024"][order(estimate), food]; F4C[, food := factor(food, levels = ord)]
WIN_COL <- c("Nov 2023–Mar 2024" = C_RK, "Apr–Dec 2024" = "#CC79A7", "Jan 2025–Jul 2026" = "#000000")
F4C[, win := factor(c("Nov 2023-Mar 2024" = "Nov 2023–Mar 2024", "Apr-Dec 2024" = "Apr–Dec 2024", "Jan 2025-Jul 2026" = "Jan 2025–Jul 2026")[window], levels = names(WIN_COL))]
LMIN <- sprintf("Largest of %d states (p = %s)", NPL + 1, sprintf("%.3f", 1 / (NPL + 1))); LNOT <- sprintf("Not the largest (p > %s)", sprintf("%.3f", 1 / (NPL + 1)))
F4C[, minp := factor(fifelse(p_perm <= 1 / (NPL + 1) + 1e-5, LMIN, LNOT), levels = c(LMIN, LNOT))]
f4c <- ggplot(F4C, aes(estimate, food, colour = win, shape = minp)) + geom_vline(xintercept = 0, colour = "grey60", linewidth = 0.3) +
  geom_point(position = position_dodge(width = 0.6), size = 1.9, stroke = 0.7) +
  scale_colour_manual(values = WIN_COL) + scale_shape_manual(values = c(16, 1), drop = FALSE) +
  scale_x_continuous(sec.axis = sec_axis(~ 100 * (exp(.) - 1), name = "Difference (%)", breaks = c(-20, 0, 50, 100, 200))) +
  labs(x = "Rakhine minus other states, log points against Jul 2020–Oct 2023", y = NULL) + TH + theme(legend.box = "vertical", legend.box.just = "left", legend.spacing.y = unit(0, "cm")) +
  guides(colour = guide_legend(nrow = 1, order = 1), shape = guide_legend(nrow = 1, order = 2, override.aes = list(colour = "grey50")))
save_fig((f4a / f4b / f4c) + plot_layout(heights = c(1.1, 1, 1)) + plot_annotation(tag_levels = "a") & tag_theme, 5, 18, 23)

# ---- Figure 6: the 2015 zones; staple multiple (a), relative cost (b), share unable to afford by rule (c) -----------------------------
PER_COL <- c("2015" = "#999999", "2022" = "#56B4E9", "2025" = "#0072B2")
d5a <- bind_rows(R15 %>% transmute(zone, year = "2015", v = cord_to_coca), ZT %>% filter(year %in% c("2022", "2025"), zone != "National") %>% transmute(zone, year, v = multiple)) %>% mutate(zone = factor(zone, ZONES))
d5b <- bind_rows(R15 %>% transmute(zone, year = "2015", v = cord_rel_national), ZT %>% filter(year %in% c("2022", "2025"), zone != "National") %>% transmute(zone, year, v = rel_national)) %>% mutate(zone = factor(zone, ZONES))
afz <- A0 %>% filter(zone != "National") %>% mutate(year = ifelse(round == 1, "2022", "2025"))
RULES5 <- c("2015 estimate (not comparable)", "Food-spending rule", "Income rule (main measure)")
d5c <- bind_rows(R15 %>% transmute(zone, year = "2015", rule = RULES5[1], v = unaff_cord_2015, lo = NA_real_, hi = NA_real_),
                 afz %>% transmute(zone, year, rule = RULES5[2], v = 100 * unaff_food, lo = 100 * food_lo, hi = 100 * food_hi),
                 afz %>% transmute(zone, year, rule = RULES5[3], v = 100 * unaff_income, lo = 100 * income_lo, hi = 100 * income_hi)) %>% mutate(zone = factor(zone, ZONES), rule = factor(rule, RULES5))
dg <- position_dodge(width = 0.8)
g5a <- ggplot(d5a, aes(zone, v, fill = year)) + geom_col(position = dg, width = 0.75) + scale_fill_manual(values = PER_COL) +
  scale_y_continuous(limits = c(0, 5), expand = expansion(mult = c(0, 0.02))) + labs(x = NULL, y = "Diet cost / cost of the same\nenergy from the cheapest staple") + TH
g5b <- ggplot(d5b, aes(zone, v, colour = year)) + geom_hline(yintercept = 1, linewidth = 0.3) +
  geom_linerange(aes(ymin = 1, ymax = v), position = position_dodge(width = 0.8), linewidth = 4.2) + scale_colour_manual(values = PER_COL, guide = "none") +
  scale_y_continuous(limits = c(0.88, 1.38), breaks = seq(0.9, 1.3, 0.1)) + labs(x = NULL, y = "Zone cost relative to national\n(bars drawn from 1; same states)") + TH
g5c <- ggplot(d5c, aes(zone, v, fill = year)) + geom_col(position = dg, width = 0.75) + geom_errorbar(aes(ymin = lo, ymax = hi), position = dg, width = 0.25, linewidth = 0.3, na.rm = TRUE) +
  facet_grid(~rule, scales = "free_x", space = "free_x") + scale_fill_manual(values = PER_COL) +
  scale_y_continuous(limits = c(0, 90), breaks = seq(0, 75, 25), expand = expansion(mult = c(0, 0.02))) + labs(x = NULL, y = "Share of people unable\nto afford the diet (%)") + TH
save_fig(((g5a | g5b) / g5c) + plot_layout(guides = "collect", heights = c(1, 1.1)) + plot_annotation(tag_levels = "a") & tag_theme & theme(legend.position = "top", legend.justification = "left"), 6, 18, 19)
add_num("figure_fixed_states_note", length(FIX9), "states", "", "Figure 1 note: ten states priced in all nine rounds (filled points)", "Figure 1 note")
add_num("figure_wage_states_note", length(WFIX), "states", "", "Figure 3 note: ten states with all four wage types in every round", "Figure 3 note")
add_num("figure_rakhine_states_note", NPL + 1, "states", "", "Figure 4 note: largest of the 13 states (permutation p 0.077)", "Figure 4 note")

# ---- Figure 1: study framework (a diagram, no data) -----------------------------------------------------------------
# Columns: drivers of the conflict economy (acting together, not separated in the analysis) -> channels with the trace each leaves in the
# data -> what is measured -> affordability. National route (channels 1 and 2) in blue, local route (channel 3) in vermillion, as in
# Figure 5. The dashed arrow is the demand feedback from incomes to prices, which the price data cannot identify.
local({
  bx <- function(x0, x1, y0, y1, fill, col = "grey30", lty = 1) annotate("rect", xmin = x0, xmax = x1, ymin = y0, ymax = y1, fill = fill, colour = col, linewidth = 0.35, linetype = lty)
  tx <- function(x, y, lab, size = 2.5, face = "plain", hjust = 0, col = "black") annotate("text", x = x, y = y, label = lab, size = size, fontface = face, hjust = hjust, vjust = 1, colour = col, lineheight = 0.95)
  ar <- function(x0, y0, x1, y1, lty = 1, col = "grey30") annotate("segment", x = x0, y = y0, xend = x1, yend = y1, linewidth = 0.4, linetype = lty, colour = col,
                                                                  arrow = grid::arrow(length = grid::unit(1.6, "mm"), type = "closed"))
  NAT <- "#DCEAF5"; LOC <- "#FBE1D3"; DRV <- "grey93"; MES <- "grey97"; OUTC <- "grey80"
  # Boxes are sized to their text (no empty space) and centred on the rows they connect; all text upright (no italics).
  ctx <- function(x, y, lab, size = 2.3, face = "plain", col = "black") annotate("text", x = x, y = y, label = lab, size = size, fontface = face, hjust = 0.5, vjust = 0.5, colour = col, lineheight = 0.95)
  # box with its name in bold on the first nb lines and the description below in plain type, lines centred on the box
  cbox <- function(x0, x1, yc, h, fill, lab, size = 2.3, nb = 1) {
    L <- strsplit(lab, "\n")[[1]]; n <- length(L); lh <- 1.42 * size / 2.3
    c(list(bx(x0, x1, yc - h / 2, yc + h / 2, fill)),
      lapply(seq_len(n), function(i) ctx((x0 + x1) / 2, yc + ((n - 1) / 2 - (i - 1)) * lh, L[i], size, if (i <= nb) "bold" else "plain"))) }
  Y1 <- 37.9; Y2 <- 26.7; Y3 <- 14.2                     # centres of channel boxes 1, 2 and 3
  YM <- (8.0 + 42.8) / 2                                # middle of the channel column
  YC <- YM + 7.25; YI <- YM - 7.25                      # cost box above the middle, income box below it, same distance
  elb <- function(x0, y0, xm, y1) list(annotate("segment", x = x0, xend = xm, y = y0, yend = y0, linewidth = 0.4, colour = "grey30"),
                                       annotate("segment", x = xm, xend = xm, y = y0, yend = y1, linewidth = 0.4, colour = "grey30"), ar(xm, y1, 67, y1))
  g <- ggplot() + coord_cartesian(xlim = c(0, 100), ylim = c(0, 46.5), expand = FALSE) + theme_void() + theme(plot.background = element_rect(fill = "white", colour = NA)) +
    ctx(10, 45.6, "Conflict economy", 2.7, "bold") + ctx(43, 45.6, "Channels and the trace each leaves in the data", 2.7, "bold") +
    ctx(74, 45.6, "What is measured", 2.7, "bold") + ctx(92.25, 45.6, "Outcome", 2.7, "bold") +
    cbox(1, 19, Y1, 5.6, DRV, "Armed conflict\nfighting, trade routes\ncut, displacement") +
    cbox(1, 19, Y2, 8.4, DRV, "Post-coup\neconomic policy\nfixed official rate,\nforced conversion,\nimport licensing", nb = 2) +
    cbox(1, 19, Y3, 5.6, DRV, "Cuts in assistance\nWFP food assistance,\n2025") +
    annotate("segment", x = 19, xend = 20.5, y = c(Y1, Y2, Y3), yend = c(Y1, Y2, Y3), linewidth = 0.4, colour = "grey30") +
    annotate("segment", x = 20.5, xend = 20.5, y = Y3, yend = Y1, linewidth = 0.4, colour = "grey30") +
    bx(24, 62, 33.0, 42.8, NAT) + tx(25, 42.2, "1  Currency and traded-food prices (national route)", 2.4, "bold") +
    tx(25, 40.2, "Parallel exchange rate passed to kyat food prices\nTrace: the same movement in states with more and\nless violence\n[WFP markets, MHWS vendors, exchange rates:\npass-through, kyat and dollar cost]", 2.05) +
    bx(24, 62, 21.8, 31.6, NAT) + tx(25, 31.0, "2  Wages and household income (national route)", 2.4, "bold") +
    tx(25, 29.0, "Wages, wage work, farm and enterprise income,\nremittances\nTrace: alike across states with low, middle and high\nviolence [MHWS households and community wages:\nperson-days of the diet]", 2.05) +
    bx(24, 62, 8.0, 20.4, LOC) + tx(25, 19.8, "3  Local supply (local route)", 2.4, "bold") +
    tx(25, 17.8, "(a) Fighting near markets\nTrace: a cost gradient with local violence [ACLED with\nWFP markets and JMMI townships: gradient, neighbours,\ndistance bands, minimum detectable differences]", 2.05) +
    tx(25, 12.3, "(b) Trade routes cut (Rakhine, November 2023)\nTrace: a break in one state, led by brought-in foods\n[event study with permutation inference]", 2.05) +
    ar(20.5, Y1, 24, Y1) + ar(20.5, Y2, 24, Y2) + ar(20.5, Y3, 24, Y3) +
    # measured boxes and the outcome box are centred on the middle of the channel column (YM), symmetric above and below it
    cbox(67, 81, YC, 8.4, MES, "Cost of a healthy\ndiet\nleast-cost Healthy\nDiet Basket, six\nfood groups", 2.25, nb = 2) +
    cbox(67, 81, YI, 5.6, MES, "Household income\nnet of basic\nnon-food needs", 2.25) +
    elb(62, Y1, 64.5, YC + 2) + elb(62, Y3, 63.5, YC - 2) + elb(62, Y2, 65.5, YI) +
    annotate("segment", x = 71.5, xend = 71.5, y = YI + 2.8 + 0.8, yend = YC - 4.2 - 2.2, linewidth = 0.4, linetype = "42", colour = "grey30") +
    ar(71.5, YC - 4.2 - 2.3, 71.5, YC - 4.2 - 0.8) +
    annotate("text", x = 72.6, y = YM, label = "demand feedback\n(not identified)", size = 2.05, hjust = 0, vjust = 0.5, colour = "black", lineheight = 0.95) +
    cbox(84.5, 99.5, YM, 7.0, OUTC, "Affordability\nshare of people\nunable to afford a\nhealthy diet", 2.25) +
    ar(81, YC, 84.5, YM + 1.8) + ar(81, YI, 84.5, YM - 1.8) +
    bx(1, 99.5, 0.6, 6.4, "grey96", "grey70") + tx(2, 5.8, "What monitoring can still measure when official statistics lapse", 2.4, "bold") +
    tx(2, 3.9, "Fixed places and like seasons; costs in kyat, in dollars at the parallel rate and in person-days of the diet, with no imputed price index;\nratios and ranks against the 2015 survey-based estimates (Supplementary Material 1); the food component of the minimum expenditure basket as a benchmark", 2.05)
  ggsave(file.path(FIGO, "Figure1.png"), g, width = 18, height = 8.6, units = "cm", dpi = 300, bg = "white")
})

# ==== 13. Numbers file and run log ==================================================================================================
add_num("setting_bootstrap_replicates", N_BOOT, "replicates", "", "bootstrap replicates for diet costs, affordability and market indices", "2.7; SM notes")
add_num("setting_wild_bootstrap_draws", N_PERM, "draws", "", "wild cluster bootstrap draws (Rademacher)", "SM6 note")
add_num("setting_fe_bootstrap_replicates", FE_NB, "replicates", "", "bootstrap replicates for wages, income by source, fixed-state remittances and zones", "not stated in the text")
NUMS_DT <- rbindlist(NUMS)
if (anyDuplicated(NUMS_DT$key)) stop("Duplicated keys in the numbers file: ", paste(NUMS_DT$key[duplicated(NUMS_DT$key)], collapse = ", "))
fwrite(NUMS_DT, file.path(OUT, "numbers.csv"))
fwrite(rbindlist(TNOTES), file.path(TABO, "table_titles_and_notes.csv"))
T_END <- Sys.time()
say("03_conflict_economy_analysis.R finished %s (%.1f min)", format(T_END), as.numeric(difftime(T_END, T_START, units = "mins")))
writeLines(c("Run log: code/03_conflict_economy_analysis.R (one clean run)",
  sprintf("Start: %s", format(T_START, "%Y-%m-%d %H:%M:%S %Z")), sprintf("End:   %s", format(T_END, "%Y-%m-%d %H:%M:%S %Z")),
  sprintf("Runtime: %.1f minutes", as.numeric(difftime(T_END, T_START, units = "mins"))),
  sprintf("Bootstrap replicates (modules S: vendor, market-cluster, household x vendor): %d", N_BOOT),
  sprintf("Bootstrap replicates (modules E: wage reports, households for income by source, fixed-state remittances, zones): %d", FE_NB),
  sprintf("Wild cluster bootstrap draws (Rademacher): %d", N_PERM),
  sprintf("Permutations: Rakhine event study and foods, every eligible placebo state (%d placebo states, minimum p 1/%d); other border states pooled, %d random state sets; HDB/MEB ratio against violence, 5,000 permutations", NPL, NPL + 1, POOL$n),
  sprintf("Seeds: modules S set.seed(%d + k) for module Sk (k = 1 to 5); modules E set.seed(%d); unreported draws reproduced by RNG burns (see script header)", ST_SEED, FE_SEED),
  sprintf("Numbers written: %d; tables written: %s", nrow(NUMS_DT), paste(names(TABLES), collapse = ", ")),
  "", "Checks and progress messages:", LOG, "", "Session information:", capture.output(sessionInfo())), file.path(OUT, "run_log.txt"))

# ==== 14. Sensitivity analyses (blocks R1-R7) ======================================================================================
# Runs after numbers.csv and the run log are written, with its own seeds (ST_SEED + 20 onwards), so no earlier estimate, table, figure
# or random-number stream can change. It reads only objects that the script has already built (HS, C0, CBL, GRP, hh_mult_all, SPECS,
# SEASON, tyear, seas_fit, RQ0, DEC, TR, A0, HZ, WR, G3, SP, COV, MK, WQ, price_raw, FXM, INFL, ACT) and writes to outputs/sensitivity/.
#   R1  Affordability upper bound: incomes inflated (total; informal sources only), zero-income households excluded, non-food line
#       inflated by CPI then the parallel rate, diet cost 10% lower; shares by round, like-season changes and the season-adjusted trend,
#       joint vendor x household bootstrap (all 500 cost draws of section 1). Break-even income factors.
#   R2  Affordability definitions on the same rounds: current rule, 52% of income, 100% of income, food-spending rule (rounds 1, 9),
#       wage person-days and wage-days per household-day.
#   R3  Coverage of the parallel and official exchange-rate series, month by month.
#   R4  Minimum detectable differences and the largest differences compatible with the data, main designs.
#   R5  Inference behind each Table 2 entry.
#   R6  WFP market counts behind "between 49 and 59 markets".
#   R7  Outlier screen and three-quote minimum: what they remove (the scenario rows from the companion pipeline are copied only when
#       the optional reference file method_scenarios.csv is present).
# =============================================================================
RV <- file.path(OUT, "sensitivity"); dir.create(RV, recursive = TRUE, showWarnings = FALSE)
say("Sensitivity analyses (section 14) started %s", format(Sys.time()))

# ==== R1. Affordability under alternative income, line and cost assumptions ========================================================
# Same unit, weights, states and cost draws as section 2. Scenario = (income per day used, non-food line, diet-cost multiplier, rule,
# household selection). The base scenario must reproduce RQ0$share_all and the like-season changes in DEC exactly (checked below).
HSX <- copy(HS)[order(row)]
ACTd <- as.data.table(ACT)[, .(round, hhid, informal = rowSums(cbind(`casual wage work`, `own farm, livestock or fishing`, `non-farm enterprise`), na.rm = TRUE) / 30.4)]
HSX[ACTd, informal := i.informal, on = .(round, hhid)]; HSX[is.na(informal), informal := 0]
HSX[, nf_fx := INFL$nonfood_line_cpifx[match(round, INFL$round)]]
rg <- HSX[, paste(round, geo)]; RGT <- unique(HSX[, .(round, geo)])[, key := paste(round, geo)]; rg_id <- match(rg, RGT$key)
cost_vec <- function(C) { m <- setNames(C$cost, paste(C$round, C$geo)); unname(m[rg]) }
SCN <- list(
  list(id = "base", lab = "Current rule (income net of the 2017 non-food line)", y = HSX$y, nf = HSX$nf, cm = 1, rule = "nonfood", sel = rep(TRUE, nrow(HSX))),
  list(id = "inc10", lab = "All income +10%", y = HSX$y * 1.10, nf = HSX$nf, cm = 1, rule = "nonfood", sel = rep(TRUE, nrow(HSX))),
  list(id = "inc20", lab = "All income +20%", y = HSX$y * 1.20, nf = HSX$nf, cm = 1, rule = "nonfood", sel = rep(TRUE, nrow(HSX))),
  list(id = "inc30", lab = "All income +30%", y = HSX$y * 1.30, nf = HSX$nf, cm = 1, rule = "nonfood", sel = rep(TRUE, nrow(HSX))),
  list(id = "inf20", lab = "Farm, enterprise and casual wage income +20%", y = HSX$y + 0.20 * HSX$informal, nf = HSX$nf, cm = 1, rule = "nonfood", sel = rep(TRUE, nrow(HSX))),
  list(id = "inf50", lab = "Farm, enterprise and casual wage income +50%", y = HSX$y + 0.50 * HSX$informal, nf = HSX$nf, cm = 1, rule = "nonfood", sel = rep(TRUE, nrow(HSX))),
  list(id = "nozero", lab = "Zero-income households excluded", y = HSX$y, nf = HSX$nf, cm = 1, rule = "nonfood", sel = HSX$y > 0),
  list(id = "inc20_nozero", lab = "All income +20% and zero-income households excluded", y = HSX$y * 1.20, nf = HSX$nf, cm = 1, rule = "nonfood", sel = HSX$y > 0),
  list(id = "nf_cpifx", lab = "Non-food line inflated by CPI to January 2022, then the parallel rate", y = HSX$y, nf = HSX$nf_fx, cm = 1, rule = "nonfood", sel = rep(TRUE, nrow(HSX))),
  list(id = "cost90", lab = "Diet cost 10% lower (illustrating longer food lists)", y = HSX$y, nf = HSX$nf, cm = 0.9, rule = "nonfood", sel = rep(TRUE, nrow(HSX))),
  list(id = "fs52", lab = "Diet cost above 52% of income (earlier version)", y = HSX$y, nf = HSX$nf, cm = 1, rule = "fs52", sel = rep(TRUE, nrow(HSX))),
  list(id = "inc100", lab = "Diet cost above total income", y = HSX$y, nf = HSX$nf, cm = 1, rule = "inc100", sel = rep(TRUE, nrow(HSX))))
ind_of <- function(sc, cv) { d <- cv * sc$cm * HSX$e
  switch(sc$rule, nonfood = d > sc$y - sc$nf * HSX$a, fs52 = d > 0.52 * sc$y, inc100 = d > sc$y) }
tab_of <- function(sc, cv, mult) { ok <- !is.na(cv) & sc$sel; ind <- ind_of(sc, cv); ind[!ok] <- FALSE; w <- HSX$w * mult * ok
  t <- rowsum(cbind(w * ind, w, ok * 1), rg_id, reorder = TRUE); data.table(RGT[as.integer(rownames(t))], num = t[, 1], den = t[, 2], hh = t[, 3]) }
sh_rs <- function(t, r, states = NULL) { x <- t[round == r & den > 0 & (is.null(states) | geo %in% states)]; sum(x$num) / sum(x$den) }
PAIRS_R1 <- lapply(SPECS, function(sp) list(r0 = sp$r0, r1 = sp$r1, states = sp$states))
stat_of <- function(t) { s <- sapply(1:9, function(r) sh_rs(t, r)); ch <- sapply(PAIRS_R1, function(p) sh_rs(t, p$r1, p$states) - sh_rs(t, p$r0, p$states))
  c(setNames(s, paste0("r", 1:9)), setNames(ch, sapply(PAIRS_R1, function(p) sprintf("ch_%d_%d", p$r0, p$r1))), trend = seas_fit(s)[["trend"]]) }
cv0 <- cost_vec(C0); one <- rep(1, nrow(HSX))
PT <- lapply(SCN, function(sc) stat_of(tab_of(sc, cv0, one))); names(PT) <- sapply(SCN, `[[`, "id")
# Check R1a: the base scenario reproduces the published round shares and like-season changes
chkR1 <- max(abs(PT$base[paste0("r", 1:9)] - RQ0$share_all), abs(PT$base[sprintf("ch_%d_%d", DEC$r0, DEC$r1)] - DEC$change))
if (chkR1 > 1e-10) stop("Check R1a failed: the vectorised base scenario does not reproduce section 2.")
say("Check R1a passed: base scenario reproduces the nine round shares and %d like-season changes (max abs diff %.1e).", nrow(DEC), chkR1)
set.seed(ST_SEED + 20)
BTR1 <- vector("list", NB)
for (b in seq_len(NB)) { mu <- hh_mult_all(); cvb <- cost_vec(CBL[[as.character(b)]])
  BTR1[[b]] <- rbindlist(lapply(SCN, function(sc) as.data.table(as.list(stat_of(tab_of(sc, cvb, mu))))[, scn := sc$id]))[, b := b] }
BTR1 <- rbindlist(BTR1)
STATS <- names(PT$base)
R1L <- rbindlist(lapply(SCN, function(sc) { bb <- BTR1[scn == sc$id]
  data.table(scenario = sc$id, label = sc$lab, stat = STATS, estimate = unname(PT[[sc$id]][STATS]), lo = sapply(STATS, function(s) qlo(bb[[s]])), hi = sapply(STATS, function(s) qhi(bb[[s]])),
             boot_var = sapply(STATS, function(s) var(bb[[s]]))) }))
# season-adjusted trend interval as in section 2 (t with 4 df; residual and bootstrap variance combined)
Xs <- model.matrix(~ factor(SEASON) + tyear); vfac <- solve(crossprod(Xs))["tyear", "tyear"]
for (sc in SCN) { s <- PT[[sc$id]][paste0("r", 1:9)]; e <- seas_fit(s); se_tot <- sqrt(e[["resid_sd"]]^2 * vfac + R1L[scenario == sc$id & stat == "trend", boot_var])
  R1L[scenario == sc$id & stat == "trend", `:=`(lo = e[["trend"]] - qt(0.975, 4) * se_tot, hi = e[["trend"]] + qt(0.975, 4) * se_tot)] }
chkT <- abs(R1L[scenario == "base" & stat == "trend", estimate] - TR[measure == "share_all", trend_per_year_season_adjusted])
if (chkT > 1e-10) stop("Check R1b failed: base trend differs from section 2.")
R1L[, boot_var := NULL]
R1L[, `:=`(estimate_pct = 100 * estimate, lo_pct = 100 * lo, hi_pct = 100 * hi)]
NH <- tab_of(SCN[[1]], cv0, one)[, .(households = sum(hh), states = uniqueN(geo[hh > 0])), by = round]
NH0 <- tab_of(SCN[[which(sapply(SCN, `[[`, "id") == "nozero")]], cv0, one)[, .(households_nozero = sum(hh)), by = round]
fwrite(R1L[, .(scenario, label, stat, estimate_pct, lo_pct, hi_pct)], file.path(RV, "R1_affordability_sensitivity_long.csv"))
# Wide summary: one row per scenario
R1W <- R1L[, .(range_rounds = sprintf("%.1f-%.1f", min(estimate_pct[stat %in% paste0("r", 1:9)]), max(estimate_pct[stat %in% paste0("r", 1:9)])),
  r1 = sprintf("%.1f (%.1f-%.1f)", estimate_pct[stat == "r1"], lo_pct[stat == "r1"], hi_pct[stat == "r1"]),
  r6 = sprintf("%.1f (%.1f-%.1f)", estimate_pct[stat == "r6"], lo_pct[stat == "r6"], hi_pct[stat == "r6"]),
  r9 = sprintf("%.1f (%.1f-%.1f)", estimate_pct[stat == "r9"], lo_pct[stat == "r9"], hi_pct[stat == "r9"]),
  OctDec_2022_2024 = sprintf("%.1f (%.1f to %.1f)", estimate_pct[stat == "ch_4_8"], lo_pct[stat == "ch_4_8"], hi_pct[stat == "ch_4_8"]),
  JulNov_2022_2025 = sprintf("%.1f (%.1f to %.1f)", estimate_pct[stat == "ch_3_9"], lo_pct[stat == "ch_3_9"], hi_pct[stat == "ch_3_9"]),
  MarJun_2022_2024 = sprintf("%.1f (%.1f to %.1f)", estimate_pct[stat == "ch_2_7"], lo_pct[stat == "ch_2_7"], hi_pct[stat == "ch_2_7"]),
  JulNov_2022_2023 = sprintf("%.1f (%.1f to %.1f)", estimate_pct[stat == "ch_3_6"], lo_pct[stat == "ch_3_6"], hi_pct[stat == "ch_3_6"]),
  JulNov_2023_2025 = sprintf("%.1f (%.1f to %.1f)", estimate_pct[stat == "ch_6_9"], lo_pct[stat == "ch_6_9"], hi_pct[stat == "ch_6_9"]),
  trend_season_adj = sprintf("%.1f (%.1f to %.1f)", estimate_pct[stat == "trend"], lo_pct[stat == "trend"], hi_pct[stat == "trend"])), by = .(scenario, label)]
fwrite(R1W, file.path(RV, "R1_affordability_sensitivity_summary.csv"))
# Break-even: income factor at which the share would fall to 50% (point estimate, each round, all income scaled)
be <- function(r) { f <- function(k) sh_rs(tab_of(list(y = HSX$y * k, nf = HSX$nf, cm = 1, rule = "nonfood", sel = rep(TRUE, nrow(HSX))), cv0, one), r) - 0.5
  uniroot(f, c(1, 10), tol = 1e-6)$root }
BE <- data.table(round = 1:9, income_factor_for_50pct = sapply(1:9, be))
# Zero-income share of people, by round (all priced states)
ZS <- HSX[!is.na(cv0), .(zero_income_share_people = sum(w * (y == 0)) / sum(w), zero_income_share_households = sum(wh * (y == 0)) / sum(wh), households = .N, zero_income_households = sum(y == 0)), by = round][order(round)]
fwrite(merge(merge(merge(NH, NH0, by = "round"), ZS[, .(round, zero_income_households, zero_income_share_people)], by = "round"), BE, by = "round"), file.path(RV, "R1_sample_zero_income_breakeven.csv"))
# Food-spending rule against the income rule on the same households (rounds 1 and 9, states priced in both; section 7 objects)
FSR <- as.data.table(A0)[zone == "National", .(round, states, households_income, households_food, unaff_income_pct = 100 * unaff_income, unaff_food_pct = 100 * unaff_food,
  food_lo = 100 * food_lo, food_hi = 100 * food_hi, income_lo = 100 * income_lo, income_hi = 100 * income_hi)]
# share with food spending above the diet cost but income (net of non-food) below it, and the reverse (same households, both measures present)
HZb <- as.data.table(HZ)[!is.na(unaff_income) & !is.na(unaff_food)]
FSX <- HZb[, .(households_both = .N, unaff_income_pct = 100 * weighted.mean(unaff_income, w), unaff_food_pct = 100 * weighted.mean(unaff_food, w),
  income_only_pct = 100 * weighted.mean(unaff_income & !unaff_food, w), food_only_pct = 100 * weighted.mean(!unaff_income & unaff_food, w),
  median_food_spend_to_diet = { o <- order(food_ratio); food_ratio[o][which(cumsum(w[o]) >= sum(w) / 2)[1]] }), by = round]
fwrite(merge(FSR, FSX, by = "round", suffixes = c("", "_bothmeasures")), file.path(RV, "R1_food_spending_rule_rounds1_9.csv"))
say("R1 done: %d scenarios x %d replicates.", length(SCN), NB)

# ==== R2. Affordability definitions compared on the same rounds =================================================================
WAGE <- as.data.table(WR)[wage_type == "construction_male", .(round, wage_pd = hdb_person_days, wage_lo = ci_lo, wage_hi = ci_hi, wage_states = states)]
EH <- HSX[!is.na(cv0), .(mean_hdb_equiv_hh = sum(wh * e) / sum(wh)), by = round]
gs <- function(id, r) R1L[scenario == id & stat == paste0("r", r)]
R2 <- rbindlist(lapply(1:9, function(r) { a <- gs("base", r); b <- gs("fs52", r); c <- gs("inc100", r); f <- FSR[round == r]; wg_ <- WAGE[round == r]; eh <- EH[round == r]
  data.table(round = r, fielding = FIELD[[r]], season = SEAS[[r]], states = NH[round == r, states], households = NH[round == r, households],
    current_rule = sprintf("%.1f (%.1f-%.1f)", a$estimate_pct, a$lo_pct, a$hi_pct), rule_52pct_income = sprintf("%.1f (%.1f-%.1f)", b$estimate_pct, b$lo_pct, b$hi_pct),
    rule_total_income = sprintf("%.1f (%.1f-%.1f)", c$estimate_pct, c$lo_pct, c$hi_pct),
    food_spending_rule = if (nrow(f)) sprintf("%.1f (%.1f-%.1f); %d states, %s households", f$unaff_food_pct, f$food_lo, f$food_hi, f$states, format(f$households_food, big.mark = ",")) else "not asked",
    current_rule_same_sample_as_food = if (nrow(f)) sprintf("%.1f (%.1f-%.1f)", f$unaff_income_pct, f$income_lo, f$income_hi) else "",
    wage_person_days_men_construction = sprintf("%.2f (%.2f-%.2f); %d states", wg_$wage_pd, wg_$wage_lo, wg_$wage_hi, wg_$wage_states),
    wage_days_per_household_day = sprintf("%.2f", eh$mean_hdb_equiv_hh / wg_$wage_pd), mean_hdb_equivalents_per_household = sprintf("%.2f", eh$mean_hdb_equiv_hh)) }))
fwrite(R2, file.path(RV, "R2_affordability_definitions_by_round.csv"))
say("R2 done.")

# ==== R3. Coverage of the exchange-rate series =======================================================================================
pr_raw <- fread(file.path(PATH_FX, "parallel_rate_monthly.csv"))
pr_cmp <- fread(file.path(PATH_FX, "parallel_rate_monthly_compiled.csv"))
xl <- tryCatch({ x <- as.data.table(readxl::read_excel(file.path(PATH_FX, "Exchange Rate (Market Data).xlsx"))); x[, month := sprintf("%d-%02d", as.integer(Year), match(Month, month.name))]; x },
  error = function(e) NULL)
FXC <- as.data.table(FXM)[month >= "2020-07" & month <= "2026-12", .(month, official, parallel, fx_index, fx_flag)]
FXC[, `:=`(in_workbook = if (is.null(xl)) NA else month %in% xl$month, in_compiled = month %in% pr_cmp$month,
           note_parallel_file = pr_raw$note[match(month, pr_raw$month)])]
FXC[, status_rate_used := fcase(month <= "2020-12", "official rate stands in (no parallel observation; premium assumed small)",
                                month == "2021-01", "February 2021 parallel value carried back one month",
                                in_compiled & month <= "2026-09", "parallel rate recorded for the month (buying and selling rates)",
                                default = "carried forward from September 2026 (not used in any estimate)")]
FXC[, official_repeat := !is.na(official) & official == shift(official)]
FXC[, used_in_estimates := month <= "2026-09"]
fwrite(FXC, file.path(RV, "R3_exchange_rate_coverage_by_month.csv"))
cov_sum <- function(d, lab) d[used_in_estimates == TRUE, .(window = lab, months = .N, parallel_recorded = sum(grepl("^parallel rate recorded", status_rate_used)),
  carried_back = sum(grepl("carried back", status_rate_used)), official_stand_in = sum(grepl("official rate stands", status_rate_used)), interpolated = 0L,
  official_months_identical_to_previous = sum(official_repeat, na.rm = TRUE))]
R3S <- rbind(cov_sum(FXC, "July 2020-September 2026 (all months used)"), cov_sum(FXC[month >= "2021-02"], "February 2021-September 2026"), cov_sum(FXC[month >= "2024-07"], "July 2024-September 2026 (after mid-2024)"))
R3S[, share_recorded_pct := 100 * parallel_recorded / months]
fwrite(R3S, file.path(RV, "R3_exchange_rate_coverage_summary.csv"))
say("R3 done: parallel recorded in %d of %d months used; after mid-2024 %d of %d.", R3S$parallel_recorded[1], R3S$months[1], R3S$parallel_recorded[3], R3S$months[3])

# ==== R4. Minimum detectable differences and largest differences compatible with the data, by design ==================================
# 'Main' = the primary exposure of each source and unit (events over the current and two previous months; the fielding window for MHWS),
# place and time effects, full period, with and without Rakhine. Differences are between an unexposed place and one at the 90th percentile
# of exposure among exposed places: MDE = exp(2.8 SE x log(1 + x90)) - 1; compatible range = exp(CI limit x log(1 + x90)) - 1.
MAIN_SPEC <- G3[placebo == FALSE & ((design == "market-month" & exposure == "events_3" & fe == "vendor_id + month" & period == "Jul 2020-Jul 2026") |
  (design == "state-month" & exposure == "events_3_pc" & fe == "geo + month") | (design == "township-month" & exposure == "events_3" & fe == "TS_PCODE + month") |
  (design == "state-round" & exposure == "win"))]
R4 <- MAIN_SPEC[, .(source, design, sample, n, clusters, estimate, ci_lo, ci_hi, p_use, x_p90_exposed, mde_at_p90_pct,
  effect_at_p90_pct, compatible_lo_pct = 100 * (exp(ci_lo * log1p(x_p90_exposed)) - 1), compatible_hi_pct = 100 * (exp(ci_hi * log1p(x_p90_exposed)) - 1))]
R4[, main_design := sample == "excl. Rakhine" | (source == "JMMI" & design == "township-month")]
setorder(R4, sample, source, design)
fwrite(R4, file.path(RV, "R4_minimum_detectable_differences.csv"))
say("R4 done: MDE range without Rakhine %.1f-%.1f%%.", min(R4[sample == "excl. Rakhine", mde_at_p90_pct]), max(R4[sample == "excl. Rakhine", mde_at_p90_pct]))

# ==== R5. Inference behind each Table 2 entry (written by hand from the methods of sections 1-9) =====================================
R5 <- data.table(row = 1:25, quantity = TABLES$Table2$rows %>% sapply(`[`, 1),
  inference = c(rep("Bootstrap percentile CI (500 joint vendor x household replicates)", 3), rep("Bootstrap percentile CI (500 joint replicates)", 2),
    "t(4) interval combining residual and bootstrap variance", rep("Bootstrap percentile CI (500 joint replicates)", 2), "Bootstrap percentile CI (500 vendor replicates)", "None (ratio of observed rates)",
    "Bootstrap percentile CI (500 vendor replicates)", rep("Bootstrap percentile CI (500 market-cluster replicates)", 2), "Newey-West (HAC) CI, 6 lags",
    rep("Bootstrap percentile CI (200 wage-report replicates)", 2), rep("Bootstrap percentile CI (500 household replicates)", 2), "Bootstrap percentile CI (500 joint replicates)",
    "Cluster-robust CI (township clusters)", "Derived from the cluster-robust SE (2.8 x SE)", "Permutation over 12 placebo states (rank, minimum p 1/13)", "Permutation over 12 placebo states (rank, minimum p 1/13)",
    "Permutation over 499 random sets of 8 states", "Descriptive (interquartile range across state-months)"))
fwrite(R5, file.path(RV, "R5_table2_inference.csv"))

# ==== R6. WFP market counts ==========================================================================================================
wmk <- tryCatch(fread(file.path(PATH_WFP, "wfp_markets_mmr.csv")), error = function(e) NULL)
WFPIa <- as.data.table(WFPI)
R6 <- data.table(
  item = c("Markets in WFP's published market list for Myanmar (wfp_markets_mmr.csv, all years)", "Markets with any WFP food price, all years (2008-2026)",
           "Markets with any screened quote, July 2020-July 2026", "Markets with any quote in a month, July 2020-January 2021 (min-max)",
           "Markets with a complete five-group basket in a month, July 2020-January 2021 (min-max)", "Distinct markets with a complete basket at least once, July 2020-January 2021",
           "Fixed-market set (complete before February 2021 and priced afterwards)", "States with WFP markets with a complete basket before February 2021",
           "Markets with any quote in a month, 2024-2025 (mean)"),
  value = c(if (is.null(wmk)) NA_character_ else as.character(nrow(wmk)), as.character(uniqueN(WFPIa$market_id)), as.character(uniqueN(WQ$vendor_id)),
            COV[month %in% PRE, sprintf("%d-%d", min(markets_any), max(markets_any))], COV[month %in% PRE, sprintf("%d-%d", min(markets_complete), max(markets_complete))],
            as.character(length(pre_mk)), as.character(length(FIXM)), as.character(n_pre_states), COV[substr(month, 1, 4) %in% c("2024", "2025"), sprintf("%.1f", mean(markets_any))]))
fwrite(R6, file.path(RV, "R6_wfp_market_counts.csv"))
fwrite(COV, file.path(RV, "R6_wfp_coverage_by_month.csv"))

# ==== R7. Outlier screen and three-quote minimum ======================================================================================
PR <- as.data.table(price_raw)[!(source == "JMMI" & !is.na(jmmi_origin) & jmmi_origin == "wfp_supplement")]
R7a <- PR[, .(quotes = .N, flagged = sum(outlier), flagged_pct = 100 * mean(outlier), below_0_1x = NA_integer_), by = source]
cells <- as.data.table(prices)[!is.na(admin1_cmp), .(n = .N), by = .(source, admin1_cmp, month, item)]
R7b <- cells[, .(state_item_months = .N, with_1_or_2_quotes = sum(n < 3), share_dropped_pct = 100 * mean(n < 3), quotes_in_dropped_cells_pct = 100 * sum(n[n < 3]) / sum(n)), by = source]
fwrite(merge(R7a[, -"below_0_1x"], R7b, by = "source"), file.path(RV, "R7_outlier_and_minimum_quotes.csv"))
ms <- tryCatch(fread(file.path(PATH_REFCHECK, "method_scenarios.csv")), error = function(e) NULL)   # optional reference file
if (!is.null(ms)) fwrite(ms[scenario %in% c("Baseline", "Outlier screen pooled across months", "No outlier screen", "Minimum 2 quotes per state-month-item", "Minimum 3 distinct vendors per state-month-item")],
  file.path(RV, "R7_method_scenarios_from_frozen_pipeline.csv"))
say("Sensitivity analyses (section 14) finished %s", format(Sys.time()))
writeLines(LOG, file.path(RV, "run_log_additions.txt"))

# ==== END OF SCRIPT ====
