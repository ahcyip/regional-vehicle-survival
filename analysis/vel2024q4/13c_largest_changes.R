# Which model curves move most when the estimated December 2024 snapshot is replaced by the alternative 2024 Q4 file.
suppressPackageStartupMessages(library(tidyverse)); options(width = 220)
old <- "analysis/vel2024q4/reports_with_velocity_estimate/makemodel"; new <- "docs/figures/makemodel"
m <- bind_rows(estimate = read_csv(file.path(old, "mm_survival_all_models.csv"), show_col_types = FALSE, guess_max = 1e5),
               newfile = read_csv(file.path(new, "mm_survival_all_models.csv"), show_col_types = FALSE, guess_max = 1e5), .id = "src") |>
  select(src, make, model, powertrain, age_reached, cum_survival, vehicle_years_at_risk) |>
  pivot_wider(names_from = src, values_from = c(cum_survival, vehicle_years_at_risk))
cat("== curves in one version only\n")
m |> summarise(est = any(!is.na(cum_survival_estimate)), new = any(!is.na(cum_survival_newfile)), .by = c(make, model, powertrain)) |> filter(!est | !new) |> print()
cat("\n== largest change in the cumulative share left at any age reached, curves with 100,000+ vehicle-years at that age (points)\n")
m |> filter(vehicle_years_at_risk_estimate >= 1e5, !is.na(cum_survival_newfile)) |> mutate(d = 100 * (cum_survival_newfile - cum_survival_estimate)) |>
  slice_max(abs(d), n = 1, with_ties = FALSE, by = c(make, model, powertrain)) |> slice_max(abs(d), n = 15) |>
  transmute(make, model, powertrain, age_reached, estimate = round(100 * cum_survival_estimate, 1), newfile = round(100 * cum_survival_newfile, 1), d = round(d, 2)) |> print(n = 15)
cat("\n== distribution of the largest change per curve (points), all curves\n")
m |> filter(!is.na(cum_survival_newfile), !is.na(cum_survival_estimate)) |> mutate(d = abs(100 * (cum_survival_newfile - cum_survival_estimate))) |>
  summarise(d = max(d), .by = c(make, model, powertrain)) |>
  summarise(curves = n(), median = round(median(d), 2), p90 = round(quantile(d, .9), 2), p99 = round(quantile(d, .99), 2), max = round(max(d), 2),
            over_half_point = sum(d > 0.5), over_1_point = sum(d > 1)) |> print()
