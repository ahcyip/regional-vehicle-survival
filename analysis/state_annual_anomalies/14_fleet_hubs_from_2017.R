# Fleet-hub screen (as 11_fleet_hubs.R, Age1 1-3) split by owner-type coding period: pairs starting 2014-2015 (old coding in both files),
# and pairs starting 2017-2024 (new coding in both files). The 2016/17 pair straddles the step and is left out.
suppressPackageStartupMessages(library(tidyverse)); options(width = 220, pillar.sigfig = 3)
x <- readRDS("cache_county.rds") |> filter(year != 2024.1)
cnt <- x |> summarise(n = sum(stock), .by = c(state_name, regtype, year, vehicle_model_year))
pr <- cnt |> inner_join(cnt |> mutate(year = year - 1) |> rename(n2 = n), join_by(state_name, regtype, year, vehicle_model_year)) |>
  mutate(Age1 = year - vehicle_model_year, period = case_when(year <= 2015 ~ "2014/15-2015/16", year >= 2017 ~ "2017/18-2024/25")) |> filter(between(Age1, 1, 3), !is.na(period))
np <- pr |> distinct(period, year) |> count(period, name = "pairs")
d <- pr |> summarise(CY1 = sum(n), CY2 = sum(n2), .by = c(period, state_name, regtype)) |> pivot_wider(names_from = regtype, values_from = c(CY1, CY2)) |> left_join(np, join_by(period)) |>
  mutate(org_share = 100 * CY1_orgorflt / (CY1_orgorflt + CY1_indivnonflt), org_rate = 100 * CY2_orgorflt / CY1_orgorflt, ind_rate = 100 * CY2_indivnonflt / CY1_indivnonflt,
         all_rate = 100 * (CY2_orgorflt + CY2_indivnonflt) / (CY1_orgorflt + CY1_indivnonflt), all_minus_ind = all_rate - ind_rate,
         veh_per_pair_k = (CY1_orgorflt + CY1_indivnonflt) * all_minus_ind / 100 / pairs / 1e3) |>
  select(period, state_name, org_share, org_rate, ind_rate, all_rate, all_minus_ind, veh_per_pair_k)
for (p in unique(d$period)) { cat("\n==", p, ": Age1 1-3, states where the all-owner rate is furthest below the individual-only rate\n")
  d |> filter(period == p) |> arrange(all_minus_ind) |> head(12) |> select(-period) |> mutate(across(where(is.numeric), \(v) round(v, 1))) |> print(n = 12) }
write_csv(d, "fleet_hubs_by_state_by_coding_period.csv")
