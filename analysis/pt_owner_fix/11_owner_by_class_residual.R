# After the owner-type estimate: is the 2016/17 owner split right by vehicle class in the nine states?
# Pooled survival at ages 2-8 by owner type and class, 2016/17 against 2017/18 (the first pair with consistent coding).
# Run from the repo root: Rscript analysis/pt_owner_fix/11_owner_by_class_residual.R
suppressPackageStartupMessages(library(tidyverse))
options(width = 220)
fixed_states <- c("Connecticut", "Indiana", "Massachusetts", "Minnesota", "New Jersey", "New Mexico",
                  "Rhode Island", "South Dakota", "Wyoming")
rd <- function(f) read_csv(f, show_col_types = FALSE) |>
  filter(!is.na(VehicleClass), !is.na(regtype), Age1 >= 2, Age1 <= 8, year_pair %in% c(20142015, 20152016, 20162017, 20172018)) |>
  summarise(CY1 = sum(CY1, na.rm = TRUE), CY2 = sum(CY2, na.rm = TRUE), .by = c(year_pair, state_name, regtype, VehicleClass))
d <- bind_rows(before = rd("analysis/pt_owner_fix/data_before/pipeline_state_survival_fleetsep_14to25.csv"),
               after = rd("data/pipeline_state_survival_fleetsep_14to25.csv"), .id = "version") |>
  mutate(s = 100 * CY2 / CY1)
cat("== pooled survival, ages 2-8 (percent): nine states, by owner type and class\n")
d |> filter(state_name %in% fixed_states) |>
  transmute(version, state_name, regtype, VehicleClass, yp = str_sub(year_pair, 3, 4), s = round(s, 1)) |>
  pivot_wider(names_from = c(version, yp), values_from = s) |>
  select(state_name, regtype, VehicleClass, before_14, after_14, before_15, after_15, before_16, after_16, ref_17 = after_17) |>
  arrange(regtype, state_name, VehicleClass) |> print(n = 60)
cat("\n== same, the nine states pooled and all other states pooled\n")
d |> mutate(grp = if_else(state_name %in% fixed_states, "nine states", "other states")) |>
  summarise(s = round(100 * sum(CY2) / sum(CY1), 1), .by = c(version, grp, regtype, VehicleClass, year_pair)) |>
  mutate(yp = str_sub(year_pair, 3, 4)) |> select(-year_pair) |>
  pivot_wider(names_from = c(version, yp), values_from = s) |>
  select(grp, regtype, VehicleClass, before_14, after_14, before_15, after_15, before_16, after_16, ref_17 = after_17) |>
  arrange(regtype, grp, VehicleClass) |> print(n = 20)
