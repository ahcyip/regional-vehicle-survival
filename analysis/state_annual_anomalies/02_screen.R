# 02_screen.R
# Systematic screen of the state x year-pair x age annual net survival rates drawn
# in docs/figures/paper_trb/fig2b_states_annual_by_yearpair.png (all LDV classes
# and owner types summed, ages 1-47). Each rate is compared with (a) the state's
# median over year-pairs at that age and (b) the national rate for that pair and age.
# Outputs: screen_cells.csv and one table per anomaly type (screen_*.csv).
suppressPackageStartupMessages(library(tidyverse))
setwd("C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/state_annual_anomalies")
dat <- "../../data/"

st <- read_csv(paste0(dat, "pipeline_state_survival_14to25.csv"), show_col_types = FALSE) |>
  filter(!is.na(VehicleClass), between(Age1, 1, 47), county_name == "STATE") |>
  mutate(state_name = str_replace(state_name, "District Of Columbia", "District of Columbia")) |>
  summarise(CY1 = sum(CY1, na.rm = TRUE), CY2 = sum(CY2, na.rm = TRUE), .by = c(year_pair, state_name, Age1)) |>
  filter(CY1 > 0) |>
  mutate(s = CY2 / CY1, y1 = as.integer(str_sub(year_pair, 1, 4)), MY = y1 - Age1,
         yp = paste0(y1, "/", str_sub(year_pair, 7, 8)))
nat <- read_csv(paste0(dat, "pipeline_national_survival_14to25.csv"), show_col_types = FALSE) |>
  filter(!is.na(VehicleClass), between(Age1, 1, 47)) |>
  summarise(nCY1 = sum(CY1, na.rm = TRUE), nCY2 = sum(CY2, na.rm = TRUE), .by = c(year_pair, Age1)) |>
  mutate(s_nat = nCY2 / nCY1)
nat_avg <- nat |> summarise(s_nat_avg = mean(s_nat), .by = Age1)

cells <- st |>
  left_join(nat |> select(year_pair, Age1, s_nat), by = join_by(year_pair, Age1)) |>
  left_join(nat_avg, by = join_by(Age1)) |>
  mutate(s_med = median(s), .by = c(state_name, Age1)) |>
  mutate(dev_med = s - s_med, dev_nat = s - s_nat,
         veh_med = CY1 * dev_med, veh_nat = CY1 * dev_nat,
         age_band = if_else(Age1 <= 15, "1-15", "16-47"))
write_csv(cells, "screen_cells.csv")

# ---- A. fixed-age steps: jump in (state - national) between consecutive ages, same sign in most pairs
steps <- cells |>
  arrange(state_name, year_pair, Age1) |>
  mutate(jump = dev_nat - lag(dev_nat), .by = c(state_name, year_pair)) |>
  filter(!is.na(jump)) |>
  summarise(med_jump = median(jump), share_same_sign = mean(sign(jump) == sign(median(jump))),
            n_pairs = n(), CY1 = median(CY1), .by = c(state_name, Age1)) |>
  # a step at age a is a level change between a-1 and a that persists in nearly every pair
  filter(share_same_sign >= 0.9, abs(med_jump) >= 0.02) |>
  mutate(veh = abs(med_jump) * CY1) |>
  arrange(Age1 > 15, desc(veh))
write_csv(steps, "screen_fixed_age_steps.csv")

# ---- B. whole-curve offsets: a state x pair sitting above/below its other pairs at all ages (ages 2-20)
offsets <- cells |>
  filter(between(Age1, 2, 20)) |>
  summarise(offset = weighted.mean(dev_med, CY1), offset_nat = weighted.mean(dev_nat, CY1),
            spread = sd(dev_med), CY1 = sum(CY1), .by = c(state_name, year_pair, yp)) |>
  mutate(veh = offset * CY1) |>
  arrange(desc(abs(veh)))
write_csv(offsets, "screen_curve_offsets.csv")

# ---- C. fixed-model-year features: after removing the state's age profile and each
# pair's level, does a residual follow a model year across pairs?
resid <- cells |>
  left_join(offsets |> select(state_name, year_pair, offset), by = join_by(state_name, year_pair)) |>
  mutate(r = dev_med - offset)
my_feat <- resid |>
  filter(Age1 <= 40) |>
  summarise(med_r = median(r), share_same_sign = mean(sign(r) == sign(median(r))), n_pairs = n(),
            ages = paste(range(Age1), collapse = "-"), CY1 = median(CY1), .by = c(state_name, MY)) |>
  filter(n_pairs >= 4, share_same_sign >= 0.85, abs(med_r) >= 0.015) |>
  mutate(veh = abs(med_r) * CY1) |> arrange(desc(veh))
write_csv(my_feat, "screen_fixed_my.csv")

# ---- D. sawtooth: second difference alternating in sign at consecutive ages (ages 3-30)
saw <- cells |>
  arrange(state_name, year_pair, Age1) |>
  mutate(d2 = s - (lag(s) + lead(s)) / 2, .by = c(state_name, year_pair)) |>
  filter(between(Age1, 3, 30), !is.na(d2)) |>
  summarise(amp_age = cor(d2, (-1)^Age1) * sd(d2), amp_my = cor(d2, (-1)^MY) * sd(d2),
            alt_age = cor(d2, (-1)^Age1), alt_my = cor(d2, (-1)^MY), sd_d2 = sd(d2),
            .by = c(state_name, year_pair, yp, y1))
saw_state <- saw |>
  summarise(mean_abs_alt = mean(abs(alt_age)), consistent_age = abs(mean(alt_age)), consistent_my = abs(mean(alt_my)),
            sd_d2 = median(sd_d2), .by = state_name) |>
  arrange(desc(mean_abs_alt))
write_csv(saw, "screen_sawtooth_by_pair.csv"); write_csv(saw_state, "screen_sawtooth_by_state.csv")

# ---- E. old-age runaways: ages 30-47, one pair far from the state's median
runaways <- cells |>
  filter(Age1 >= 28) |>
  summarise(mean_dev = mean(dev_med), max_abs = max(abs(dev_med)), CY1 = sum(CY1),
            .by = c(state_name, year_pair, yp)) |>
  filter(abs(mean_dev) >= 0.05) |>
  mutate(veh = mean_dev * CY1) |> arrange(desc(abs(veh)))
write_csv(runaways, "screen_old_age_runaways.csv")

# ---- F. persistent shape: state median curve minus national, by age band; valley depth
shape <- cells |>
  summarise(s_med = median(s), s_nat_avg = first(s_nat_avg), CY1 = median(CY1), .by = c(state_name, Age1)) |>
  mutate(band = cut(Age1, c(0, 8, 14, 25, 35, 47), labels = c("1-8", "9-14", "15-25", "26-35", "36-47"))) |>
  summarise(state = weighted.mean(s_med, CY1), nat = weighted.mean(s_nat_avg, CY1), .by = c(state_name, band)) |>
  mutate(diff = state - nat) |>
  select(state_name, band, diff) |> pivot_wider(names_from = band, values_from = diff)
valley <- cells |>
  summarise(s_med = median(s), .by = c(state_name, Age1)) |>
  summarise(valley_min = min(s_med[between(Age1, 12, 30)]), age_min = Age1[between(Age1, 12, 30)][which.min(s_med[between(Age1, 12, 30)])],
            young = mean(s_med[between(Age1, 3, 6)]), old = mean(s_med[between(Age1, 35, 40)]), .by = state_name) |>
  mutate(valley_depth = (young + old) / 2 - valley_min)
# per pair valley depth (is the valley in every pair?)
valley_pair <- cells |>
  summarise(vmin = min(s[between(Age1, 12, 30)]), young = mean(s[between(Age1, 3, 6)]), .by = c(state_name, yp)) |>
  mutate(drop = young - vmin) |>
  summarise(drop_min = min(drop), drop_med = median(drop), drop_max = max(drop), .by = state_name)
shape <- shape |> left_join(valley, by = join_by(state_name)) |> left_join(valley_pair, by = join_by(state_name)) |>
  arrange(desc(valley_depth))
write_csv(shape, "screen_shape_vs_national.csv")

# ---- summary of the largest single-cell deviations, ages 1-15 first
top_cells <- cells |>
  mutate(score = abs(veh_med)) |>
  arrange(age_band, desc(score)) |>
  slice_head(n = 40, by = age_band)
write_csv(top_cells, "screen_top_cells.csv")

options(width = 200, pillar.width = 200)
cat("\n== A. fixed-age steps (>= 2 pt, same sign in >= 90% of pairs) ==\n"); print(steps, n = 40)
cat("\n== B. whole-curve offsets ages 2-20 (top 30 by vehicles) ==\n"); print(offsets |> mutate(across(c(offset, offset_nat, spread), \(x) round(100 * x, 2))), n = 30)
cat("\n== C. fixed-model-year features ==\n"); print(my_feat |> mutate(med_r = round(100 * med_r, 2)), n = 30)
cat("\n== D. sawtooth (states) ==\n"); print(saw_state |> mutate(across(where(is.numeric), \(x) round(x, 3))), n = 15)
cat("\n== E. old-age runaways (ages 28+, mean dev >= 5 pt) ==\n"); print(runaways |> mutate(across(c(mean_dev, max_abs), \(x) round(100 * x, 1))), n = 40)
cat("\n== F. shape vs national (points) ==\n"); print(shape |> mutate(across(where(is.numeric) & !c(age_min), \(x) round(100 * x, 1))), n = 51)
cat("\n== top cells ages 1-15 ==\n"); print(top_cells |> filter(age_band == "1-15") |> select(state_name, yp, Age1, MY, CY1, s, s_med, s_nat, dev_med, dev_nat, veh_med) |> mutate(across(c(s, s_med, s_nat, dev_med, dev_nat), \(x) round(100 * x, 1))), n = 40)
