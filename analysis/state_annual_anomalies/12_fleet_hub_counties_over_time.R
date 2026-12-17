# Organization-registered vehicles aged 1 or younger, by county and snapshot year: where do the state-level steps sit?
suppressPackageStartupMessages(library(tidyverse)); options(width = 230, pillar.sigfig = 3)
x <- readRDS("cache_county.rds") |> filter(year != 2024.1, regtype == "orgorflt", year - vehicle_model_year <= 1)
cy <- x |> summarise(k = sum(stock) / 1e3, .by = c(state_name, county_name, year))
nat <- cy |> summarise(nat = sum(k), .by = year)
show <- function(st, n = 7) { cat("\n==", st, ": organization vehicles aged <=1, thousands, top counties\n")
  top <- cy |> filter(state_name == st) |> summarise(m = max(k), .by = county_name) |> slice_max(m, n = n) |> pull(county_name)
  cy |> filter(state_name == st, county_name %in% top) |> mutate(k = round(k, 1)) |> arrange(year) |> pivot_wider(names_from = year, values_from = k, values_fill = 0) |> select(-state_name) |> print() }
walk(c("New Jersey", "Indiana", "Michigan", "Oklahoma", "Missouri", "Maryland", "Florida", "Virginia", "Georgia"), show)
cat("\n== national, thousands\n"); print(nat |> mutate(nat = round(nat)) |> pivot_wider(names_from = year, values_from = nat))
cat("\n== counties whose share of national young organization stock is at least 4x their share of individual stock (2025 file), and >= 0.3% of national org\n")
y <- readRDS("cache_county.rds") |> filter(year == 2025, year - vehicle_model_year <= 1) |> summarise(n = sum(stock), .by = c(state_name, county_name, regtype)) |>
  pivot_wider(names_from = regtype, values_from = n, values_fill = 0) |> mutate(org_sh = 100 * orgorflt / sum(orgorflt), ind_sh = 100 * indivnonflt / sum(indivnonflt), ratio = org_sh / ind_sh)
y |> filter(ratio >= 4, org_sh >= 0.3) |> arrange(desc(org_sh)) |> mutate(across(c(org_sh, ind_sh, ratio), \(v) round(v, 2)), org_k = round(orgorflt / 1e3, 1)) |> select(state_name, county_name, org_k, org_sh, ind_sh, ratio) |> print(n = 30)
