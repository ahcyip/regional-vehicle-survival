# Effect of the consistency repair on the pipeline's powertrain-split and owner-split outputs (ages 2-8, pooled).
suppressPackageStartupMessages(library(tidyverse)); options(width = 230, pillar.sigfig = 4)
B <- "analysis/pt_owner_fix/data_before"; A <- "data"
rd <- \(d, f) read_csv(file.path(d, f), show_col_types = FALSE, guess_max = 1e6)
both <- \(f) bind_rows(rd(B, f) |> mutate(v = "before"), rd(A, f) |> mutate(v = "after"))
cat("== national annual survival, ages 2-8, by powertrain and year-pair (percent)\n")
both("pipeline_national_survival_tech_14to25.csv") |> filter(between(Age1, 2, 8), !is.na(VehicleClass)) |>
  summarise(s = round(100 * sum(CY2, na.rm = TRUE) / sum(CY1, na.rm = TRUE), 1), .by = c(v, Tech, year_pair)) |>
  pivot_wider(names_from = year_pair, values_from = s) |> arrange(Tech, desc(v)) |> print(width = 230)
cat("\n== national annual survival, ages 1-3 and 2-8, by owner type and year-pair (percent)\n")
fs <- both("pipeline_national_survival_fleetsep_14to25.csv"); print(count(fs, regtype))
fs |> filter(!is.na(VehicleClass)) |> mutate(band = case_when(between(Age1, 1, 3) ~ "ages 1-3", between(Age1, 4, 8) ~ "ages 4-8")) |> filter(!is.na(band)) |>
  summarise(s = round(100 * sum(CY2, na.rm = TRUE) / sum(CY1, na.rm = TRUE), 1), .by = c(v, regtype, band, year_pair)) |>
  pivot_wider(names_from = year_pair, values_from = s) |> arrange(regtype, band, desc(v)) |> print(width = 230)
