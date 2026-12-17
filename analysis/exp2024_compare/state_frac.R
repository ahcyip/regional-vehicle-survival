suppressPackageStartupMessages(library(tidyverse))
a <- read_csv("analysis/exp2024_compare/all_sources_state_cls_my.csv", show_col_types = FALSE, num_threads = 1, lazy = FALSE) |>
  mutate(key = paste(source, snapshot), grp = case_when(model_year >= 2024 ~ "new", model_year >= 1985 & model_year <= 2013 ~ "old", TRUE ~ "mid")) |>
  summarise(v = sum(vehicles), .by = c(key, state_name, grp)) |> pivot_wider(names_from = key, values_from = v)
f <- a |> transmute(state_name, grp,
  frac = (`delivered 2024Q4` - `delivered 2024Q2`) / (`Velocity 2024Q4` - `Velocity 2024Q2`),
  vel_change_pct = 100 * (`Velocity 2024Q4` / `Velocity 2024Q2` - 1), del_change_pct = 100 * (`delivered 2024Q4` / `delivered 2024Q2` - 1))
cat("== share of the Velocity Q2->Q4 change already in the delivered 2024Q4 file, by state ==\n")
f |> filter(grp != "mid") |> summarise(p10 = quantile(frac, .1), median = median(frac), p90 = quantile(frac, .9), min = min(frac), max = max(frac), .by = grp) |>
  mutate(across(-grp, \(x) round(x, 2))) |> print()
cat("\nstates furthest from the median, old vehicles (MY 1985-2013):\n")
f |> filter(grp == "old") |> arrange(frac) |> mutate(across(-c(state_name, grp), \(x) round(x, 2))) |> slice(c(1:6, (n() - 5):n())) |> print(n = 12)
cat("\nnew vehicles (MY 2024+):\n")
f |> filter(grp == "new") |> arrange(frac) |> mutate(across(-c(state_name, grp), \(x) round(x, 2))) |> slice(c(1:5, (n() - 4):n())) |> print(n = 10)
