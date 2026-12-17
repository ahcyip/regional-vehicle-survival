# 04_offsets_and_old_ages.R
# Whole-curve offsets and old-age runaways: which snapshot moved?
# For each state x pair, offset = CY1-weighted mean of (state rate - national rate) over an age band.
# A single file out of line shows as an offset in pair (t-1,t) followed by the opposite offset in (t,t+1).
suppressPackageStartupMessages(library(tidyverse))
setwd("C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/state_annual_anomalies")
options(width = 230, pillar.width = 230)
st_my <- readRDS("cache_state_my.rds")

pair_rates <- function(d, by, years = 2014:2024, y2024 = 2024) {
  map(years, function(y1) {
    a <- if (y1 == 2024) y2024 else y1
    b <- if (y1 + 1 == 2024) y2024 else y1 + 1
    d1 <- d |> filter(year == a) |> summarise(CY1 = sum(stock), .by = all_of(c(by, "vehicle_model_year")))
    d2 <- d |> filter(year == b) |> summarise(CY2 = sum(stock), .by = all_of(c(by, "vehicle_model_year")))
    full_join(d1, d2, by = c(by, "vehicle_model_year")) |> mutate(y1 = y1, Age1 = y1 - vehicle_model_year)
  }) |> list_rbind() |> mutate(across(c(CY1, CY2), \(x) replace_na(x, 0)))
}

cur <- st_my |> filter(year != 2024.1)
sr <- pair_rates(cur, c("state_name", "regtype")) |> filter(between(Age1, 1, 47))
nr <- sr |> summarise(nCY1 = sum(CY1), nCY2 = sum(CY2), .by = c(y1, Age1)) |> mutate(s_nat = nCY2 / nCY1)
sa <- sr |> summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(state_name, y1, Age1)) |>
  left_join(nr, by = join_by(y1, Age1)) |> mutate(s = CY2 / CY1, dev = s - s_nat)

band_offset <- function(d, lo, hi) d |> filter(between(Age1, lo, hi)) |>
  summarise(off = weighted.mean(dev, CY1), CY1 = sum(CY1), .by = c(state_name, y1))
off_young <- band_offset(sa, 2, 20)
off_old <- band_offset(sa, 28, 47)
# subtract each state's own median offset so that persistent shape is not counted
rel <- function(o) o |> mutate(off_rel = off - median(off), .by = state_name)
off_young <- rel(off_young); off_old <- rel(off_old)
write_csv(off_young, "offsets_ages2to20_by_state_pair.csv"); write_csv(off_old, "offsets_ages28to47_by_state_pair.csv")

flag_reversal <- function(o, thr) o |>
  arrange(state_name, y1) |>
  mutate(nxt = lead(off_rel), .by = state_name) |>
  filter(abs(off_rel) >= thr, !is.na(nxt), sign(nxt) != sign(off_rel), abs(nxt) >= thr / 2) |>
  mutate(file_out_of_line = y1 + 1, veh = off_rel * CY1)
cat("== Ages 2-20: pairs >= 1.5 pt off the state's usual offset, followed by an opposite move (file y1+1 out of line) ==\n")
print(flag_reversal(off_young, 0.015) |> mutate(across(c(off, off_rel, nxt), \(x) round(100 * x, 2))) |> arrange(desc(abs(veh))), n = 40)
cat("\n== Ages 2-20: largest offsets (state usual offset removed), points ==\n")
print(off_young |> mutate(veh = off_rel * CY1) |> arrange(desc(abs(veh))) |> slice_head(n = 30) |>
        mutate(across(c(off, off_rel), \(x) round(100 * x, 2))), n = 30)
cat("\n== Ages 28-47: pairs >= 5 pt off, followed by an opposite move ==\n")
print(flag_reversal(off_old, 0.05) |> mutate(across(c(off, off_rel, nxt), \(x) round(100 * x, 1))) |> arrange(desc(abs(veh))), n = 40)

# state share of national, by snapshot, for model-year blocks (all owners), both 2024 files
blocks <- st_my |>
  mutate(block = case_when(vehicle_model_year <= 1979 ~ "MY<=1979", vehicle_model_year <= 1989 ~ "MY1980-89",
                           vehicle_model_year <= 1999 ~ "MY1990-99", vehicle_model_year <= 2009 ~ "MY2000-09",
                           TRUE ~ "MY2010+")) |>
  summarise(stock = sum(stock), .by = c(year, state_name, block, regtype)) |>
  mutate(nat = sum(stock), .by = c(year, block, regtype))
share <- blocks |> summarise(stock = sum(stock), nat = sum(nat) / n_distinct(state_name), .by = c(year, state_name, block))
# (nat computed per regtype; sum over regtypes)
share <- blocks |> summarise(stock = sum(stock), .by = c(year, state_name, block)) |>
  mutate(nat = sum(stock), .by = c(year, block)) |> mutate(share = stock / nat)
write_csv(share, "state_share_by_myblock_snapshot.csv")

show_counts <- function(stn, my_lo, my_hi, by = NULL) {
  d <- st_my |> filter(state_name == stn, between(vehicle_model_year, my_lo, my_hi))
  natd <- st_my |> filter(between(vehicle_model_year, my_lo, my_hi)) |> summarise(nat = sum(stock), .by = year)
  d |> summarise(stock = sum(stock), .by = all_of(c("year", by))) |>
    left_join(natd, by = join_by(year)) |> mutate(per_10k_nat = round(1e4 * stock / nat, 1)) |> arrange(year)
}
cat("\n== Old model-year counts by snapshot (state, MY range; per 10,000 national of the same MYs). 2024.1 = delivered 2024 file ==\n")
cases <- tribble(~st, ~lo, ~hi,
  "Colorado", 1967, 1990, "Idaho", 1967, 1990, "West Virginia", 1967, 1990, "Oregon", 1967, 1990,
  "Illinois", 1967, 1990, "Texas", 1967, 1990, "Washington", 1967, 1990, "Wyoming", 1967, 1990,
  "Minnesota", 1967, 1990, "Arizona", 1967, 1990, "California", 1967, 1990, "District of Columbia", 1967, 1995)
for (i in seq_len(nrow(cases))) {
  cat("\n--", cases$st[i], cases$lo[i], "-", cases$hi[i], "\n")
  x <- show_counts(cases$st[i], cases$lo[i], cases$hi[i], by = "regtype") |>
    select(year, regtype, stock) |> pivot_wider(names_from = regtype, values_from = stock) |>
    left_join(show_counts(cases$st[i], cases$lo[i], cases$hi[i]) |> select(year, total = stock, per_10k_nat), by = join_by(year))
  print(x, n = 13)
}
