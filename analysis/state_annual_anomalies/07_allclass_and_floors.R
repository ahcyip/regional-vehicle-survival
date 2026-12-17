# 07_allclass_and_floors.R
# (a) are the Colorado 2020 and West Virginia 2023-24 old-car jumps class re-coding? (all classes incl. CLT_2b, exclude, NA)
# (b) California's model-year floor: counts of MY <= 1984 by class (incl. non-LDV), and which other states show a floor
suppressPackageStartupMessages(library(tidyverse))
setwd("C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/state_annual_anomalies")
options(width = 230, pillar.width = 230)
sall <- readRDS("cache_state_allclass.rds")

cat("== MY<=1990 counts by yip_tempo_class (all classes), Colorado 2018-2022 ==\n")
print(sall |> filter(state_name == "Colorado", vehicle_model_year <= 1990, between(year, 2018, 2022)) |>
        summarise(stock = sum(stock), .by = c(year, yip_tempo_class)) |> pivot_wider(names_from = year, values_from = stock))
cat("\n== MY<=1990 counts by yip_tempo_class, West Virginia 2021-2025 ==\n")
print(sall |> filter(state_name == "West Virginia", vehicle_model_year <= 1990, year %in% c(2021, 2022, 2023, 2024, 2025)) |>
        summarise(stock = sum(stock), .by = c(year, yip_tempo_class)) |> pivot_wider(names_from = year, values_from = stock))
cat("\n== West Virginia MY counts 1967-1995 (LDV) 2021-2025 ==\n")
print(sall |> filter(state_name == "West Virginia", between(vehicle_model_year, 1967, 1995), year %in% c(2021, 2022, 2023, 2024, 2025),
                     yip_tempo_class %in% c("Compact", "Midsize", "SUV", "Pickup")) |>
        summarise(stock = sum(stock), .by = c(year, vehicle_model_year)) |> pivot_wider(names_from = year, values_from = stock) |>
        arrange(vehicle_model_year) |> mutate(r23 = round(`2023` / `2022`, 2), r25 = round(`2025` / `2024`, 2)), n = 30)

cat("\n== California, all classes: MY 1975-1990 counts, selected snapshots ==\n")
print(sall |> filter(state_name == "California", between(vehicle_model_year, 1975, 1990), year %in% c(2014, 2019, 2024, 2025)) |>
        summarise(stock = sum(stock), .by = c(year, vehicle_model_year)) |> pivot_wider(names_from = year, values_from = stock) |>
        arrange(vehicle_model_year), n = 20)

cat("\n== Model-year floor screen: state share of national, MY1978-1983 vs MY1987-1992 (2019 snapshot, LDV) ==\n")
fl <- sall |> filter(year == 2019, yip_tempo_class %in% c("Compact", "Midsize", "SUV", "Pickup")) |>
  mutate(b = case_when(between(vehicle_model_year, 1978, 1983) ~ "old", between(vehicle_model_year, 1987, 1992) ~ "newer")) |>
  filter(!is.na(b)) |> summarise(stock = sum(stock), .by = c(state_name, b)) |>
  mutate(share = stock / sum(stock), .by = b) |> select(-stock) |> pivot_wider(names_from = b, values_from = share) |>
  mutate(ratio = round(old / newer, 3)) |> arrange(ratio)
print(fl |> slice_head(n = 8)); print(fl |> slice_tail(n = 5))

cat("\n== California share of national by model year, 2019 snapshot (LDV) ==\n")
print(sall |> filter(year == 2019, yip_tempo_class %in% c("Compact", "Midsize", "SUV", "Pickup"), between(vehicle_model_year, 1980, 2000)) |>
        summarise(CA = sum(stock[state_name == "California"]), nat = sum(stock), .by = vehicle_model_year) |>
        mutate(share = round(100 * CA / nat, 1)) |> arrange(vehicle_model_year), n = 25)
