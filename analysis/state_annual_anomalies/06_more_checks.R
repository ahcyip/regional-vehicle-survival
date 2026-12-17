# 06_more_checks.R
# NY young-age dip by county and class; young-age org (fleet) hubs by county;
# California flat curve (owner, class, county, old-MY share); Mississippi ages 10-20 per pair;
# county splits of the old-age file jumps (CO 2020, WV 2023-24, ID 2017, OR 2025, WY 2018/2020);
# Oregon/Alaska/Indiana/Illinois sawtooth phase.
suppressPackageStartupMessages(library(tidyverse))
setwd("C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/state_annual_anomalies")
options(width = 230, pillar.width = 230)
cty <- readRDS("cache_county.rds") |> filter(year != 2024.1)
st_my <- readRDS("cache_state_my.rds") |> filter(year != 2024.1)
pair_rates <- function(d, by, years = 2014:2024) {
  map(years, function(y1) {
    d1 <- d |> filter(year == y1) |> summarise(CY1 = sum(stock), .by = all_of(c(by, "vehicle_model_year")))
    d2 <- d |> filter(year == y1 + 1) |> summarise(CY2 = sum(stock), .by = all_of(c(by, "vehicle_model_year")))
    full_join(d1, d2, by = c(by, "vehicle_model_year")) |> mutate(y1 = y1, Age1 = y1 - vehicle_model_year)
  }) |> list_rbind() |> mutate(across(c(CY1, CY2), \(x) replace_na(x, 0)))
}
natA <- pair_rates(st_my, character()) |> transmute(y1, Age1, s_nat = CY2 / CY1)
natR <- pair_rates(st_my, "regtype") |> summarise(s_natR = sum(CY2) / sum(CY1), .by = c(regtype, Age1))

# ---- 1. New York / New Jersey / Michigan young ages: county and class (individual owners)
for (stn in c("New York", "New Jersey", "Michigan")) {
  cat("\n==", stn, "age-2 annual rate (individual owners) by county, pooled over pairs; counties >= 2% of state ==\n")
  x <- pair_rates(cty |> filter(state_name == stn, regtype == "indivnonflt"), "county_name") |>
    filter(Age1 %in% c(1, 2, 3)) |>
    summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(county_name, Age1)) |>
    mutate(s = round(100 * CY2 / CY1, 1), sh = CY1 / sum(CY1), .by = Age1)
  print(x |> select(county_name, Age1, s, sh) |> pivot_wider(names_from = Age1, values_from = c(s, sh)) |>
          filter(sh_2 >= 0.02) |> arrange(s_2) |> mutate(across(starts_with("sh"), \(v) round(100 * v, 1))), n = 30)
  cat(stn, "by class, individual owners, ages 1-4 (pooled):\n")
  print(pair_rates(st_my |> filter(state_name == stn, regtype == "indivnonflt"), "VehicleClass") |> filter(between(Age1, 1, 4)) |>
          summarise(s = round(100 * sum(CY2) / sum(CY1), 1), .by = c(VehicleClass, Age1)) |>
          pivot_wider(names_from = VehicleClass, values_from = s))
  cat(stn, "age-2 rate by pair (all owners):\n")
  print(pair_rates(st_my |> filter(state_name == stn), character()) |> filter(Age1 == 2) |>
          left_join(natA, by = join_by(y1, Age1)) |> transmute(y1, s = round(100 * CY2 / CY1, 1), s_nat = round(100 * s_nat, 1)) |>
          pivot_wider(names_from = y1, values_from = c(s, s_nat)))
}

# ---- 2. org/fleet hubs at ages 0-2: counties holding the most org registrations at age 0
cat("\n== Counties with the largest org/fleet stock at age 0 (pooled over snapshots 2014-2024), and that stock's rate at ages 0 and 1 ==\n")
org <- pair_rates(cty |> filter(regtype == "orgorflt"), c("state_name", "county_name")) |> filter(Age1 %in% 0:1) |>
  summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(state_name, county_name, Age1)) |>
  mutate(s = round(100 * CY2 / CY1, 1)) |> select(-CY2) |> pivot_wider(names_from = Age1, values_from = c(CY1, s)) |>
  mutate(share_nat_age0 = round(100 * CY1_0 / sum(CY1_0, na.rm = TRUE), 2)) |> arrange(desc(CY1_0))
print(org |> slice_head(n = 15))

# ---- 3. California
cat("\n== California vs national, ages 15-25 and 26-40 (pooled), by owner type and class ==\n")
ca <- pair_rates(st_my |> filter(state_name == "California"), c("regtype", "VehicleClass")) |>
  mutate(band = case_when(between(Age1, 15, 25) ~ "15-25", between(Age1, 26, 40) ~ "26-40", between(Age1, 2, 8) ~ "2-8")) |> filter(!is.na(band))
na <- pair_rates(st_my |> filter(state_name != "California"), c("regtype", "VehicleClass")) |>
  mutate(band = case_when(between(Age1, 15, 25) ~ "15-25", between(Age1, 26, 40) ~ "26-40", between(Age1, 2, 8) ~ "2-8")) |> filter(!is.na(band))
print(ca |> summarise(CA = sum(CY2) / sum(CY1), .by = c(regtype, VehicleClass, band)) |>
        left_join(na |> summarise(rest = sum(CY2) / sum(CY1), .by = c(regtype, VehicleClass, band)), by = join_by(regtype, VehicleClass, band)) |>
        mutate(across(c(CA, rest), \(x) round(100 * x, 1))) |> arrange(band, regtype, VehicleClass), n = 30)
cat("\n== California ages 15-25 rate by pair ==\n")
print(ca |> filter(band == "15-25") |> summarise(CA = round(100 * sum(CY2) / sum(CY1), 1), .by = y1) |>
        left_join(na |> filter(band == "15-25") |> summarise(rest = round(100 * sum(CY2) / sum(CY1), 1), .by = y1), by = join_by(y1)))
cat("\n== California counties, ages 15-25 rate pooled (counties >= 1% of CA CY1) ==\n")
cac <- pair_rates(cty |> filter(state_name == "California"), "county_name") |> filter(between(Age1, 15, 25)) |>
  summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = county_name) |>
  mutate(s = round(100 * CY2 / CY1, 1), sh = round(100 * CY1 / sum(CY1), 1)) |> filter(sh >= 1) |> arrange(s)
print(cac |> select(county_name, s, sh), n = 40)
cat("\n== Share of national stock in California by age at the snapshot (2015, 2020, 2025) ==\n")
shr <- st_my |> filter(year %in% c(2015, 2020, 2025)) |> mutate(age = year - vehicle_model_year) |>
  mutate(ab = cut(age, c(-2, 0, 5, 10, 15, 20, 25, 30, 40, 60), labels = c("<=0", "1-5", "6-10", "11-15", "16-20", "21-25", "26-30", "31-40", "41+"))) |>
  summarise(CA = sum(stock[state_name == "California"]), tot = sum(stock), .by = c(year, ab)) |>
  mutate(share = round(100 * CA / tot, 1)) |> select(year, ab, share) |> pivot_wider(names_from = year, values_from = share)
print(shr)
cat("\n== California MY 1983-1987 counts by snapshot (fixed-MY feature MY1985) ==\n")
print(st_my |> filter(state_name == "California", between(vehicle_model_year, 1982, 1988)) |>
        summarise(stock = sum(stock), .by = c(year, vehicle_model_year)) |> pivot_wider(names_from = vehicle_model_year, values_from = stock) |> arrange(year))
cat("\n== National MY 1982-1988 counts by snapshot ==\n")
print(st_my |> filter(between(vehicle_model_year, 1982, 1988)) |>
        summarise(stock = sum(stock), .by = c(year, vehicle_model_year)) |> pivot_wider(names_from = vehicle_model_year, values_from = stock) |> arrange(year))

# ---- 4. Mississippi ages 10-30 by pair
cat("\n== Mississippi annual rate by pair, ages 10-30 (%) ==\n")
print(pair_rates(st_my |> filter(state_name == "Mississippi"), character()) |> filter(between(Age1, 10, 30)) |>
        transmute(y1, Age1, s = round(100 * CY2 / CY1)) |> pivot_wider(names_from = y1, values_from = s), n = 25)

# ---- 5. county splits of old-age file jumps (MY <= 1990)
jump <- function(stn, years) {
  x <- cty |> filter(state_name == stn, vehicle_model_year <= 1990, year %in% years) |>
    summarise(stock = sum(stock), .by = c(year, county_name)) |>
    pivot_wider(names_from = year, values_from = stock, values_fill = 0)
  ys <- as.character(years)
  x |> mutate(chg_mid = .data[[ys[2]]] - .data[[ys[1]]], chg_next = .data[[ys[3]]] - .data[[ys[2]]]) |>
    mutate(share_of_jump = round(chg_mid / sum(chg_mid), 3)) |> arrange(desc(abs(chg_mid))) |> slice_head(n = 6)
}
for (a in list(list("Colorado", c(2019, 2020, 2021)), list("West Virginia", c(2022, 2023, 2025)), list("Idaho", c(2016, 2017, 2018)),
               list("Idaho", c(2020, 2021, 2022)), list("Oregon", c(2023, 2024, 2025)), list("Wyoming", c(2017, 2018, 2020)),
               list("Illinois", c(2023, 2024, 2025)), list("Washington", c(2021, 2022, 2023)))) {
  cat("\n== MY<=1990 count change by county:", a[[1]], paste(a[[2]], collapse = " -> "), "==\n"); print(jump(a[[1]], a[[2]]))
}
cat("\n== MY<=1990 count change by class and owner, same cases ==\n")
for (a in list(list("Colorado", 2019:2021), list("West Virginia", 2022:2025), list("Idaho", 2016:2018), list("Oregon", 2023:2025))) {
  cat("--", a[[1]], "\n")
  print(st_my |> filter(state_name == a[[1]], vehicle_model_year <= 1990, year %in% a[[2]]) |>
          summarise(stock = sum(stock), .by = c(year, VehicleClass, regtype)) |>
          pivot_wider(names_from = year, values_from = stock))
}
cat("\n== Colorado MY counts 1967-1995 by snapshot 2018-2022 (is a model-year block added?) ==\n")
print(st_my |> filter(state_name == "Colorado", between(vehicle_model_year, 1967, 1995), between(year, 2018, 2022)) |>
        summarise(stock = sum(stock), .by = c(year, vehicle_model_year)) |>
        pivot_wider(names_from = year, values_from = stock) |> mutate(r2020 = round(`2020` / `2019`, 3), r2021 = round(`2021` / `2020`, 3)) |>
        arrange(vehicle_model_year), n = 30)

# ---- 6. sawtooth phase in other states
saw <- read_csv("sawtooth_parity_by_pair.csv", show_col_types = FALSE)
cat("\n== even-age minus odd-age second difference (points), states with biennial options, by pair ==\n")
print(saw |> filter(state_name %in% c("Oregon", "Alaska", "Indiana", "Illinois", "Missouri", "Louisiana", "Maryland", "Arizona", "Wisconsin", "Texas")) |>
        mutate(v = round(100 * even_age_minus_odd, 2)) |> select(state_name, y1, v) |> pivot_wider(names_from = state_name, values_from = v))
