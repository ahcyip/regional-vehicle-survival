# How much do single-state coverage breaks move national survival? (repaired data)
# Run from the repo root: Rscript "analysis/anomaly_check/04_national_effects.R"
suppressPackageStartupMessages(library(tidyverse))
st <- read_csv("data/pipeline_state_survival_14to25.csv", show_col_types = FALSE) |>
  filter(!is.na(VehicleClass), !is.na(Age1), Age1 >= 1, Age1 <= 30)
band <- \(a) cut(a, c(1, 5, 8, 14, 21, 30), labels = c("2-5", "6-8", "9-14", "15-21", "22-30"))
nat_s <- function(d) d |> mutate(band = band(Age1)) |> filter(!is.na(band)) |>
  summarise(s = sum(CY2) / sum(CY1), .by = c(year_pair, band))
breaks <- tribble(~year_pair, ~state_name,
  20142015, "Tennessee", 20152016, "New Mexico", 20162017, "New Mexico", 20162017, "Hawaii",
  20222023, "Alaska", 20232024, "Mississippi", 20232024, "South Dakota", 20242025, "Rhode Island",
  20242025, "South Dakota", 20242025, "Oklahoma")
full <- nat_s(st)
excl <- nat_s(st |> anti_join(breaks, by = join_by(year_pair, state_name)))
cat("--- national annual survival (%), all states vs without the state-year coverage breaks\n")
full |> left_join(excl, by = join_by(year_pair, band), suffix = c("_all", "_excl")) |>
  filter(year_pair %in% unique(breaks$year_pair)) |>
  mutate(diff_pts = round(100 * (s_all - s_excl), 2), across(c(s_all, s_excl), \(x) round(100 * x, 2))) |>
  select(year_pair, band, s_all, s_excl, diff_pts) |>
  pivot_wider(names_from = band, values_from = c(diff_pts)) |>
  summarise(across(-c(s_all, s_excl), \(x) max(x, na.rm = TRUE)), .by = year_pair) |> print()
