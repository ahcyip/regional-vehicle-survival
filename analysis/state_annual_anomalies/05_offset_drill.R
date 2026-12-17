# 05_offset_drill.R
# Drill into whole-curve offsets (ages 2-20): owner type, class, county concentration;
# national level by pair (the "later years sit higher" pattern); Wyoming and DC old-age detail.
suppressPackageStartupMessages(library(tidyverse))
setwd("C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/state_annual_anomalies")
options(width = 230, pillar.width = 230)
cty <- readRDS("cache_county.rds") |> filter(year != 2024.1)
st_my <- readRDS("cache_state_my.rds") |> filter(year != 2024.1)
stt <- readRDS("cache_state_tech.rds") |> filter(year != 2024.1)

pair_rates <- function(d, by, years = 2014:2024) {
  map(years, function(y1) {
    d1 <- d |> filter(year == y1) |> summarise(CY1 = sum(stock), .by = all_of(c(by, "vehicle_model_year")))
    d2 <- d |> filter(year == y1 + 1) |> summarise(CY2 = sum(stock), .by = all_of(c(by, "vehicle_model_year")))
    full_join(d1, d2, by = c(by, "vehicle_model_year")) |> mutate(y1 = y1, Age1 = y1 - vehicle_model_year)
  }) |> list_rbind() |> mutate(across(c(CY1, CY2), \(x) replace_na(x, 0)))
}
natA <- pair_rates(st_my, character()) |> filter(between(Age1, 1, 47)) |> transmute(y1, Age1, s_nat = CY2 / CY1)

# ---- national level by pair, ages 2-20 and 21-35 (the "later pairs sit higher" pattern)
nat_lvl <- pair_rates(st_my, character()) |>
  mutate(band = case_when(between(Age1, 2, 20) ~ "2-20", between(Age1, 21, 35) ~ "21-35")) |> filter(!is.na(band)) |>
  summarise(rate = sum(CY2) / sum(CY1), .by = c(y1, band)) |> pivot_wider(names_from = band, values_from = rate)
cat("== National rate by pair (all states incl. coverage breaks), % ==\n"); print(nat_lvl |> mutate(across(-y1, \(x) round(100 * x, 2))))
st_lvl <- pair_rates(st_my, "state_name") |> filter(between(Age1, 2, 20)) |>
  summarise(rate = sum(CY2) / sum(CY1), .by = c(state_name, y1)) |>
  mutate(above_med = rate > median(rate), .by = state_name)
cat("\nShare of states whose ages 2-20 rate is above their own median, by pair:\n")
print(st_lvl |> summarise(share_above = mean(above_med), .by = y1))

# ---- per-state offset by owner type and class
off_by <- function(stn, by) {
  pair_rates(st_my |> filter(state_name == stn), by) |> filter(between(Age1, 2, 20)) |>
    left_join(natA, by = join_by(y1, Age1)) |>
    summarise(off = sum(CY2 - CY1 * s_nat) / sum(CY1), .by = all_of(c(by, "y1"))) |>
    mutate(off = round(100 * (off - median(off)), 2), .by = all_of(by)) |>
    pivot_wider(names_from = all_of(by), values_from = off)
}
cty_contrib <- function(stn, yr) {
  pair_rates(cty |> filter(state_name == stn), "county_name") |> filter(between(Age1, 2, 20)) |>
    left_join(natA, by = join_by(y1, Age1)) |>
    summarise(exc = sum(CY2 - CY1 * s_nat), CY1 = sum(CY1), .by = c(county_name, y1)) |>
    mutate(usual = median(exc / CY1), .by = county_name) |>
    filter(y1 == yr) |> mutate(dev_veh = exc - usual * CY1, dev_pt = round(100 * dev_veh / CY1, 2)) |>
    mutate(share_of_state_dev = round(dev_veh / sum(dev_veh), 3), share_CY1 = round(CY1 / sum(CY1), 3)) |>
    arrange(desc(abs(dev_veh))) |> slice_head(n = 6)
}
cases <- tribble(~st, ~yr,
  "Texas", 2018, "Texas", 2015, "Pennsylvania", 2014, "New Jersey", 2014, "Maryland", 2020, "Michigan", 2018,
  "Georgia", 2020, "Tennessee", 2017, "New Jersey", 2019, "Minnesota", 2021, "Oregon", 2019, "Missouri", 2021,
  "Washington", 2016, "Illinois", 2020)
for (stn in unique(cases$st)) {
  cat("\n\n########", stn, ": offset ages 2-20 vs national, state's usual removed (points)\n")
  print(off_by(stn, "regtype") |> left_join(off_by(stn, "VehicleClass"), by = join_by(y1)), n = 11)
  for (yr in cases$yr[cases$st == stn]) {
    cat("  top county contributions, pair", yr, "/", yr + 1, "\n"); print(cty_contrib(stn, yr))
  }
}

# ---- state stock by snapshot (all ages) vs national, for the offset states: one file out of line?
tot <- st_my |> summarise(stock = sum(stock), .by = c(year, state_name)) |>
  mutate(share = stock / sum(stock), .by = year) |>
  arrange(state_name, year) |>
  mutate(chg_share_pct = round(100 * (share / lag(share) - 1), 2), .by = state_name)
cat("\n== change in state's share of national stock from previous snapshot (%), all ages ==\n")
print(tot |> filter(state_name %in% unique(cases$st)) |> select(year, state_name, chg_share_pct) |>
        pivot_wider(names_from = state_name, values_from = chg_share_pct), n = 12)

# ---- Wyoming and DC old ages: counts by model year
for (stn in c("Wyoming", "District of Columbia")) {
  cat("\n==", stn, "annual rates ages 28-42 by pair (%), and CY1 counts ==\n")
  x <- pair_rates(st_my |> filter(state_name == stn), character()) |> filter(between(Age1, 28, 42))
  print(x |> mutate(s = round(100 * CY2 / CY1)) |> select(y1, Age1, s) |> pivot_wider(names_from = y1, values_from = s), n = 20)
  print(x |> select(y1, Age1, CY1) |> pivot_wider(names_from = y1, values_from = CY1), n = 20)
}
cat("\n== Wyoming MY 1975-1990 counts by snapshot and owner type ==\n")
print(st_my |> filter(state_name == "Wyoming", between(vehicle_model_year, 1975, 1990)) |>
        summarise(stock = sum(stock), .by = c(year, regtype, VehicleClass)) |>
        pivot_wider(names_from = c(regtype, VehicleClass), values_from = stock) |> arrange(year))
cat("\n== Wyoming county counts MY 1975-1990 by snapshot (top 8 counties) ==\n")
wy <- cty |> filter(state_name == "Wyoming", between(vehicle_model_year, 1975, 1990)) |>
  summarise(stock = sum(stock), .by = c(year, county_name))
topc <- wy |> summarise(s = sum(stock), .by = county_name) |> slice_max(s, n = 8) |> pull(county_name)
print(wy |> filter(county_name %in% topc) |> pivot_wider(names_from = county_name, values_from = stock) |> arrange(year))
