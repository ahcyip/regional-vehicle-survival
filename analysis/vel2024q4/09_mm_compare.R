# Make/model report outputs: delivered 2024Q4 file (backup) vs estimated December 2024 snapshot (current).
suppressPackageStartupMessages(library(tidyverse)); options(width = 240)
old <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/vel2024q4/reports_with_delivered_2024/makemodel"
new <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/docs/figures/makemodel"
rd2 <- \(f) bind_rows(delivered = read_csv(file.path(old, f), show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e5),
                      estimate = read_csv(file.path(new, f), show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e5), .id = "src")
b <- rd2("benchmark_survival.csv")
cat("== benchmarks: cumulative share left at ages reached 5, 10, 15, 20 (%)\n")
b |> filter(age_reached %in% c(5, 10, 12, 15, 20)) |> transmute(src, series, age_reached, cum = round(100 * cum_survival, 1)) |>
  pivot_wider(names_from = c(src), values_from = cum) |> mutate(diff = estimate - delivered) |> arrange(series, age_reached) |> print(n = 40)
e <- rd2("example_models_summary.csv")
cat("\n== example models: cumulative to age 5 and 10, oldest age (%)\n")
e |> transmute(src, m = paste(make, model, powertrain), to5 = round(100 * cum_to_age5, 1), to10 = round(100 * cum_to_age10, 1), oldest = oldest_age_reached, at_oldest = round(100 * cum_at_oldest, 1)) |>
  pivot_wider(names_from = src, values_from = c(to5, to10, oldest, at_oldest)) |> print(n = 30, width = 240)
m <- rd2("mm_survival_all_models.csv")
cat("\n== all models: change in annual survival by age cell (estimate - delivered), points; vehicle-weighted\n")
mm <- m |> select(src, make, model, powertrain, age, annual_survival, cum_survival, vehicle_years_at_risk) |>
  pivot_wider(names_from = src, values_from = c(annual_survival, cum_survival, vehicle_years_at_risk))
cat("curve points: only delivered", sum(is.na(mm$annual_survival_estimate) & !is.na(mm$annual_survival_delivered)), " only estimate", sum(!is.na(mm$annual_survival_estimate) & is.na(mm$annual_survival_delivered)),
    " both", sum(!is.na(mm$annual_survival_estimate) & !is.na(mm$annual_survival_delivered)), "\n")
mm |> filter(!is.na(annual_survival_estimate), !is.na(annual_survival_delivered)) |>
  mutate(d = 100 * (annual_survival_estimate - annual_survival_delivered), g = cut(age, c(0, 1, 5, 10, 15, 20, 30), labels = c("1", "2-5", "6-10", "11-15", "16-20", "21-30"))) |>
  summarise(points = n(), mean_d = round(weighted.mean(d, vehicle_years_at_risk_delivered), 2), p05 = round(quantile(d, .05), 2), p50 = round(median(d), 2), p95 = round(quantile(d, .95), 2), .by = g) |> arrange(g) |> print()
cat("\n== cumulative at age reached 10 by model (curves of 100,000+ vehicle-years at that age): change in points\n")
mm |> filter(age == 9, vehicle_years_at_risk_delivered >= 1e5, !is.na(cum_survival_estimate)) |> mutate(d = 100 * (cum_survival_estimate - cum_survival_delivered)) |>
  summarise(models = n(), mean = round(mean(d), 2), min = round(min(d), 2), p10 = round(quantile(d, .1), 2), median = round(median(d), 2), p90 = round(quantile(d, .9), 2), max = round(max(d), 2)) |> print()
g <- rd2("generation_summary.csv")
cat("\n== generations: share left at ages 3, 5, 8, 10 (%)\n")
g |> transmute(src, set = str_trunc(set, 28), gen = str_trunc(gen, 40), l3 = round(100 * left_at_3, 1), l5 = round(100 * left_at_5, 1), l8 = round(100 * left_at_8, 1), l10 = round(100 * left_at_10, 1)) |>
  pivot_wider(names_from = src, values_from = c(l3, l5, l8, l10)) |> print(n = 40, width = 240)
s <- rd2("screening_summary.csv"); cat("\n== screening summary\n"); print(s, n = 30, width = 240)
