# Owner-type estimate: share of organisation-coded vehicles re-coded as individual, by state, file and age band.
suppressPackageStartupMessages(library(tidyverse)); options(width = 200)
t <- read_csv("analysis/pt_owner_fix/owner_targets_by_county_cohort.csv", show_col_types = FALSE) |>
  mutate(age = year - my, band = cut(age, c(-Inf, 1, 4, 8, 15, Inf), labels = c("<=1", "2-4", "5-8", "9-15", "16+")))
cat("== percent of organisation vehicles re-coded, by state and age band (2016 file)\n")
t |> filter(year == 2016) |> summarise(pct = round(100 * sum(org * frac) / sum(org), 1), .by = c(state_name, band)) |>
  pivot_wider(names_from = band, values_from = pct, names_sort = TRUE) |> print()
cat("\n== thousands re-coded, by file and age band, nine states together\n")
t |> summarise(k = round(sum(org * frac) / 1e3, 1), org_k = round(sum(org) / 1e3, 1), .by = c(year, band)) |> arrange(year, band) |> print(n = 20)
cat("\n== cohorts left as they are because the 2017 file or the reference ratio could not anchor them (vehicles)\n")
t |> summarise(no_anchor_org = sum(org[is.na(p_fix)]), org = sum(org), .by = year) |> print()
