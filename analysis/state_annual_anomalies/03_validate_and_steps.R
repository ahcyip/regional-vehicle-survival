# 03_validate_and_steps.R
# (1) check that the cache reproduces the pipeline state counts behind the figure;
# (2) fixed-age steps (Montana, Mississippi, Kansas, North Dakota; NY/NJ/MI young ages):
#     by owner type, class, powertrain, and county concentration;
# (3) Missouri and other sawtooth states: alternation by age parity vs model-year parity per pair.
suppressPackageStartupMessages(library(tidyverse))
setwd("C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/state_annual_anomalies")
options(width = 220, pillar.width = 220)

cty <- readRDS("cache_county.rds")
stt <- readRDS("cache_state_tech.rds")
st_my <- cty |> summarise(stock = sum(stock), .by = c(year, state_name, vehicle_model_year, regtype, VehicleClass))
saveRDS(st_my, "cache_state_my.rds")

# pair helper: rates for any grouping, year-pair y1 -> y1+1 (2024 = alt_file; 2024.1 = delivered)
pair_rates <- function(d, by, years = 2014:2024, y2024 = 2024) {
  map(years, function(y1) {
    a <- if (y1 == 2024) y2024 else y1
    b <- if (y1 + 1 == 2024) y2024 else y1 + 1
    d1 <- d |> filter(year == a) |> summarise(CY1 = sum(stock), .by = all_of(c(by, "vehicle_model_year")))
    d2 <- d |> filter(year == b) |> summarise(CY2 = sum(stock), .by = all_of(c(by, "vehicle_model_year")))
    full_join(d1, d2, by = c(by, "vehicle_model_year")) |>
      mutate(y1 = y1, Age1 = y1 - vehicle_model_year)
  }) |> list_rbind() |>
    mutate(across(c(CY1, CY2), \(x) replace_na(x, 0)))
}

# ---- (1) validation against the pipeline CSV
pipe <- read_csv("screen_cells.csv", show_col_types = FALSE)
mine <- pair_rates(st_my |> filter(year != 2024.1), "state_name") |>
  filter(between(Age1, 1, 47)) |> summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(state_name, y1, Age1))
chk <- pipe |> select(state_name, y1, Age1, pCY1 = CY1, pCY2 = CY2) |>
  left_join(mine, by = join_by(state_name, y1, Age1))
cat("validation: max abs diff CY1", max(abs(chk$pCY1 - chk$CY1), na.rm = TRUE),
    " CY2", max(abs(chk$pCY2 - chk$CY2), na.rm = TRUE), " rows", nrow(chk), " NA", sum(is.na(chk$CY1)), "\n")

nat <- pair_rates(st_my |> filter(year != 2024.1), character()) |>
  filter(between(Age1, 1, 47)) |> mutate(s_nat = CY2 / CY1) |> select(y1, Age1, s_nat)
# note: national here includes the coverage-break state-years (the pipeline's national leaves them out);
# used only as a yardstick for owner/class splits.

# ---- (2) fixed-age steps
step_states <- tribble(~state_name, ~ages, ~rule,
  "Montana", 9:15, "permanent registration allowed for light vehicles 11 years or older (MCA 61-3-562)",
  "Mississippi", 22:30, "antique plate for vehicles 25 years or older, issued in lieu of annual plates",
  "Kansas", 32:40, "antique plate for vehicles 35 years or older, one-time fee, no annual renewal",
  "North Dakota", 37:44, "antique plate for vehicles 40 years or older")

by_owner <- pair_rates(st_my |> filter(year != 2024.1, state_name %in% step_states$state_name),
                       c("state_name", "regtype")) |>
  summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(state_name, regtype, Age1)) |>
  mutate(s = CY2 / CY1)
by_class <- pair_rates(st_my |> filter(year != 2024.1, state_name %in% step_states$state_name),
                       c("state_name", "VehicleClass")) |>
  summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(state_name, VehicleClass, Age1)) |>
  mutate(s = CY2 / CY1)
natp <- pair_rates(st_my |> filter(year != 2024.1), character()) |>
  summarise(nCY1 = sum(CY1), nCY2 = sum(CY2), .by = Age1) |> mutate(s_nat = nCY2 / nCY1)
for (i in seq_len(nrow(step_states))) {
  stn <- step_states$state_name[i]; ag <- step_states$ages[[i]]
  cat("\n==== ", stn, " ages ", min(ag), "-", max(ag), " (pooled over all pairs; rule: ", step_states$rule[i], ")\n", sep = "")
  bo <- by_owner |> filter(state_name == stn, Age1 %in% ag) |> select(regtype, Age1, s) |>
    pivot_wider(names_from = regtype, values_from = s)
  bc <- by_class |> filter(state_name == stn, Age1 %in% ag) |> select(VehicleClass, Age1, s) |>
    pivot_wider(names_from = VehicleClass, values_from = s)
  sh <- by_owner |> filter(state_name == stn, Age1 %in% ag) |> mutate(sh = CY1 / sum(CY1), .by = Age1) |>
    filter(regtype != "indivnonflt") |> select(Age1, org_share = sh)
  print(bo |> left_join(bc, by = join_by(Age1)) |> left_join(natp |> select(Age1, s_nat), by = join_by(Age1)) |>
          left_join(sh, by = join_by(Age1)) |> mutate(across(-Age1, \(x) round(100 * x, 1))))
}

# cumulative loss across the step relative to national (how many vehicles leave the file at the step)
step_size <- pair_rates(st_my |> filter(year != 2024.1, state_name %in% step_states$state_name), "state_name") |>
  left_join(pair_rates(st_my |> filter(year != 2024.1), character()) |> mutate(s_nat = CY2 / CY1) |>
              select(y1, Age1, s_nat), by = join_by(y1, Age1)) |>
  inner_join(step_states |> unnest(ages) |> rename(Age1 = ages), by = join_by(state_name, Age1)) |>
  mutate(s = CY2 / CY1, rel = s / s_nat)
# baseline: the state's own relative rate just outside the step window (first two and last two ages)
step_cum <- step_size |>
  summarise(rel_in = list(rel), .by = c(state_name, y1)) |>
  left_join(step_size |> summarise(CY1_at_start = CY1[which.min(Age1)], .by = c(state_name, y1)), by = join_by(state_name, y1))
step_tab <- step_size |>
  mutate(edge = Age1 %in% c(min(Age1), min(Age1) + 1, max(Age1), max(Age1) - 1), .by = state_name) |>
  summarise(base = exp(mean(log(rel[edge]))),
            cum_rel = exp(sum(log(rel[!edge]))) / exp(mean(log(rel[edge])))^sum(!edge),
            veh_lost = sum((CY1 * (s_nat * exp(mean(log(rel[edge]))) - s))[!edge]),
            .by = c(state_name, y1))
cat("\n==== Cumulative extra loss across the step (relative to national x state's own edge level), by pair\n")
print(step_tab |> mutate(cum_extra_loss_pct = round(100 * (1 - cum_rel), 1), veh_lost = round(veh_lost)) |>
        select(state_name, y1, cum_extra_loss_pct, veh_lost) |>
        pivot_wider(names_from = state_name, values_from = c(cum_extra_loss_pct, veh_lost)), n = 20)
write_csv(step_tab, "steps_cumulative_by_pair.csv")

# county concentration of the step: share of the step's extra loss by county (pooled)
cty_step <- cty |> filter(year != 2024.1, state_name %in% step_states$state_name) |>
  pair_rates(c("state_name", "county_name")) |>
  inner_join(step_states |> unnest(ages) |> rename(Age1 = ages), by = join_by(state_name, Age1)) |>
  mutate(core = Age1 %in% list(Montana = 11:12, Mississippi = 25:27, Kansas = 35:37, `North Dakota` = 39:41)[[first(state_name)]],
         .by = state_name) |>
  summarise(CY1 = sum(CY1[core]), CY2 = sum(CY2[core]), .by = c(state_name, county_name)) |>
  mutate(s = CY2 / CY1, share_CY1 = CY1 / sum(CY1), .by = state_name)
cat("\n==== Step ages pooled: spread of county rates (counties with >= 500 vehicles at the core ages)\n")
print(cty_step |> filter(CY1 >= 500) |>
        summarise(n_cty = n(), state_rate = sum(CY2) / sum(CY1), p10 = quantile(s, 0.1), median = median(s), p90 = quantile(s, 0.9),
                  .by = state_name) |> mutate(across(state_rate:p90, \(x) round(100 * x, 1))))

# ---- fixed-age young dips (NY, NJ, MI, FL, CA, MD, MO at ages 1-4): owner type
young_states <- c("New York", "New Jersey", "Michigan", "Florida", "California", "Maryland", "Missouri", "Oklahoma", "Georgia", "Virginia")
yo <- pair_rates(st_my |> filter(year != 2024.1, state_name %in% young_states), c("state_name", "regtype")) |>
  filter(between(Age1, 0, 5)) |>
  summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(state_name, regtype, Age1)) |>
  mutate(s = CY2 / CY1, sh = CY1 / sum(CY1), .by = c(state_name, Age1))
yo_all <- pair_rates(st_my |> filter(year != 2024.1, state_name %in% young_states), "state_name") |>
  filter(between(Age1, 0, 5)) |> summarise(s_all = sum(CY2) / sum(CY1), .by = c(state_name, Age1))
natr <- pair_rates(st_my |> filter(year != 2024.1), "regtype") |> filter(between(Age1, 0, 5)) |>
  summarise(s = sum(CY2) / sum(CY1), .by = c(regtype, Age1)) |> pivot_wider(names_from = regtype, values_from = s, names_prefix = "nat_")
cat("\n==== Young ages, pooled over pairs: rate by owner type, org share of CY1\n")
print(yo |> select(state_name, regtype, Age1, s, sh) |>
        pivot_wider(names_from = regtype, values_from = c(s, sh)) |>
        left_join(yo_all, by = join_by(state_name, Age1)) |> left_join(natr, by = join_by(Age1)) |>
        select(-sh_indivnonflt) |> mutate(across(-c(state_name, Age1), \(x) round(100 * x, 1))) |> arrange(state_name, Age1), n = 70)
write_csv(yo, "young_ages_by_owner.csv")

# ---- (3) sawtooth: rate minus mean of neighbours, by age parity and MY parity, per pair
saw_states <- c("Missouri", "Oregon", "Indiana", "Alaska", "Illinois", "Arizona", "Louisiana", "Ohio", "Maryland", "Wisconsin", "Texas", "California")
sw <- pair_rates(st_my |> filter(year != 2024.1, state_name %in% saw_states), "state_name") |>
  filter(between(Age1, 1, 32)) |>
  arrange(state_name, y1, Age1) |>
  mutate(s = CY2 / CY1, d2 = s - (lag(s) + lead(s)) / 2, .by = c(state_name, y1)) |>
  filter(between(Age1, 3, 30))
saw_par <- sw |>
  summarise(even_age_minus_odd = mean(d2[Age1 %% 2 == 0]) - mean(d2[Age1 %% 2 == 1]),
            even_MY_minus_odd = mean(d2[vehicle_model_year %% 2 == 0]) - mean(d2[vehicle_model_year %% 2 == 1]),
            .by = c(state_name, y1))
cat("\n==== Sawtooth (ages 3-30): mean second difference, even minus odd, in points; by pair\n")
print(saw_par |> mutate(across(c(even_age_minus_odd, even_MY_minus_odd), \(x) round(100 * x, 2))) |>
        pivot_wider(names_from = state_name, values_from = c(even_age_minus_odd, even_MY_minus_odd)) |>
        select(y1, starts_with("even_age")), n = 12)
print(saw_par |> mutate(across(c(even_age_minus_odd, even_MY_minus_odd), \(x) round(100 * x, 2))) |>
        pivot_wider(names_from = state_name, values_from = c(even_age_minus_odd, even_MY_minus_odd)) |>
        select(y1, starts_with("even_MY")), n = 12)
write_csv(saw_par, "sawtooth_parity_by_pair.csv")

# Missouri by owner type: sawtooth amplitude individual vs org
mo <- pair_rates(st_my |> filter(year != 2024.1, state_name == "Missouri"), c("regtype")) |>
  filter(between(Age1, 1, 32)) |> arrange(regtype, y1, Age1) |>
  mutate(s = CY2 / CY1, d2 = s - (lag(s) + lead(s)) / 2, .by = c(regtype, y1)) |>
  filter(between(Age1, 3, 30)) |>
  summarise(even_MY_minus_odd = mean(d2[vehicle_model_year %% 2 == 0]) - mean(d2[vehicle_model_year %% 2 == 1]), .by = c(regtype, y1))
cat("\n==== Missouri sawtooth by owner type (even MY minus odd MY, points)\n")
print(mo |> mutate(even_MY_minus_odd = round(100 * even_MY_minus_odd, 2)) |> pivot_wider(names_from = regtype, values_from = even_MY_minus_odd))
