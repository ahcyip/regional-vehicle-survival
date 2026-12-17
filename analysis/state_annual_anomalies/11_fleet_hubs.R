# Organization/fleet registrations at young ages: which states and counties look like Oklahoma?
# Measures, pooled over the 11 year-pairs: organization share of the state's stock, the state's share of national organization stock
# relative to its share of individual stock (concentration), organization and individual annual rates, and how far the all-owner rate
# sits from the individual-only rate (the distortion in the all-owner state curve).
suppressPackageStartupMessages(library(tidyverse)); options(width = 220, pillar.sigfig = 3)
x <- readRDS("cache_county.rds") |> filter(year != 2024.1)
cnt <- x |> summarise(n = sum(stock), .by = c(state_name, county_name, regtype, year, vehicle_model_year))
pr <- cnt |> inner_join(cnt |> mutate(year = year - 1) |> rename(n2 = n), join_by(state_name, county_name, regtype, year, vehicle_model_year)) |>
  mutate(Age1 = year - vehicle_model_year) |> filter(between(Age1, 0, 6))
st <- pr |> summarise(CY1 = sum(n), CY2 = sum(n2), .by = c(state_name, regtype, Age1))
scr <- function(ages, lab) {
  d <- st |> filter(Age1 %in% ages) |> summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(state_name, regtype)) |>
    pivot_wider(names_from = regtype, values_from = c(CY1, CY2))
  d |> mutate(org_share_of_state = 100 * CY1_orgorflt / (CY1_orgorflt + CY1_indivnonflt),
              share_nat_org = 100 * CY1_orgorflt / sum(CY1_orgorflt), share_nat_ind = 100 * CY1_indivnonflt / sum(CY1_indivnonflt),
              concentration = share_nat_org / share_nat_ind,
              org_rate = 100 * CY2_orgorflt / CY1_orgorflt, ind_rate = 100 * CY2_indivnonflt / CY1_indivnonflt,
              all_rate = 100 * (CY2_orgorflt + CY2_indivnonflt) / (CY1_orgorflt + CY1_indivnonflt), all_minus_ind = all_rate - ind_rate,
              veh_per_pair_k = (CY1_orgorflt + CY1_indivnonflt) * all_minus_ind / 100 / 11 / 1e3) |>
    select(state_name, org_share_of_state, share_nat_org, concentration, org_rate, ind_rate, all_rate, all_minus_ind, veh_per_pair_k) |> mutate(ages = lab)
}
a01 <- scr(0:1, "Age1 0-1"); a13 <- scr(1:3, "Age1 1-3"); a46 <- scr(4:6, "Age1 4-6")
cat("== national org share of stock: ages 0-1, 1-3, 4-6\n")
st |> mutate(b = case_when(Age1 <= 1 ~ "0-1", Age1 <= 3 ~ "2-3", TRUE ~ "4-6")) |> summarise(n = sum(CY1), .by = c(b, regtype)) |> mutate(sh = round(100 * n / sum(n), 1), .by = b) |> filter(regtype == "orgorflt") |> print()
cat("\n== Age1 0-1: states ranked by concentration of organization stock (state share of national org / share of national individual)\n")
a01 |> arrange(desc(concentration)) |> head(14) |> mutate(across(where(is.numeric), \(v) round(v, 1))) |> print(n = 14)
cat("\n== Age1 1-3 (ages shown in the figure): states where the all-owner rate differs most from the individual-only rate\n")
a13 |> arrange(all_minus_ind) |> head(12) |> mutate(across(where(is.numeric), \(v) round(v, 1))) |> print(n = 12)
cat("\n== Age1 4-6: same\n"); a46 |> arrange(desc(abs(all_minus_ind))) |> head(6) |> mutate(across(where(is.numeric), \(v) round(v, 1))) |> print()
cat("\n== counties: share of national organization stock at Age1 0-1, with county's org share and org rate\n")
cy <- pr |> filter(Age1 <= 1) |> summarise(CY1 = sum(n), CY2 = sum(n2), .by = c(state_name, county_name, regtype)) |> pivot_wider(names_from = regtype, values_from = c(CY1, CY2), values_fill = 0)
cy |> mutate(share_nat_org = 100 * CY1_orgorflt / sum(CY1_orgorflt), share_nat_ind = 100 * CY1_indivnonflt / sum(CY1_indivnonflt), concentration = share_nat_org / share_nat_ind,
             org_share_of_county = 100 * CY1_orgorflt / (CY1_orgorflt + CY1_indivnonflt), org_rate = 100 * CY2_orgorflt / CY1_orgorflt) |>
  select(state_name, county_name, share_nat_org, share_nat_ind, concentration, org_share_of_county, org_rate) |> arrange(desc(share_nat_org)) |> head(20) |>
  mutate(across(where(is.numeric), \(v) round(v, 1))) |> print(n = 20)
cat("\n== is the hub stable over time? state share of national org stock at Age1 0-1 by first-file year (top states)\n")
pr |> filter(Age1 <= 1, regtype == "orgorflt") |> summarise(n = sum(n), .by = c(state_name, year)) |> mutate(sh = round(100 * n / sum(n), 1), .by = year) |>
  filter(state_name %in% c("Oklahoma", "Missouri", "Florida", "Maryland", "Michigan", "New Jersey", "California", "Texas", "Arizona", "Indiana")) |> select(-n) |> pivot_wider(names_from = year, values_from = sh) |> print()
write_csv(bind_rows(a01, a13, a46), "fleet_hubs_by_state.csv")
