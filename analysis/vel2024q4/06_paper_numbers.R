suppressPackageStartupMessages(library(tidyverse)); options(width = 230)
new_dir <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/data"
old_dir <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/vel2024q4/data_with_delivered_2024"
rd2 <- \(f) bind_rows(delivered = read_csv(file.path(old_dir, f), show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e6),
                      velocity = read_csv(file.path(new_dir, f), show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e6), .id = "src")
nat <- rd2("pipeline_national_survival_14to25.csv") |> filter(!is.na(VehicleClass)) |>
  mutate(year = as.integer(str_sub(year_pair, 1, 4)), paper_year = year + 1L, CY1 = coalesce(CY1, 0), CY2 = coalesce(CY2, 0))
cat("== new-vehicle additions by pair (millions): sum of CY2 - CY1 over Age1 <= 0\n")
nat |> filter(Age1 <= 0) |> summarise(entrants = round(sum(CY2 - CY1) / 1e6, 1), .by = c(src, paper_year)) |> pivot_wider(names_from = src, values_from = entrants) |> arrange(paper_year) |> print(n = 12)
band <- \(a) cut(a, c(1, 8, 15, 22, 35), labels = c("2-8", "9-15", "16-22", "23-35"))
nb <- nat |> filter(Age1 >= 2, Age1 <= 35) |> mutate(b = band(Age1 - 0.5)) |> summarise(loss = 1 - sum(CY2) / sum(CY1), .by = c(src, paper_year, b)) |>
  mutate(ratio = loss / mean(loss[paper_year %in% 2016:2019]), .by = c(src, b))
cat("\n== national loss rate (%) by paper year (second year of the pair) and age band\n")
nb |> filter(src == "velocity" | paper_year >= 2024) |> transmute(src, paper_year, b, loss = round(100 * loss, 2)) |> pivot_wider(names_from = b, values_from = loss) |> arrange(paper_year, src) |> print(n = 20)
cat("\n== loss relative to the 2016-2019 mean\n")
nb |> filter(src == "velocity" | paper_year >= 2024) |> transmute(src, paper_year, b, ratio = round(ratio, 2)) |> pivot_wider(names_from = b, values_from = ratio) |> arrange(paper_year, src) |> print(n = 20)
cat("\n== by class, ages 2-22: loss relative to 2016-2019\n")
nat |> filter(Age1 >= 2, Age1 <= 22) |> summarise(loss = 1 - sum(CY2) / sum(CY1), .by = c(src, paper_year, VehicleClass)) |>
  mutate(ratio = round(loss / mean(loss[paper_year %in% 2016:2019]), 2), .by = c(src, VehicleClass)) |> filter(paper_year >= 2020) |>
  select(-loss) |> pivot_wider(names_from = c(VehicleClass, src), values_from = ratio) |> arrange(paper_year) |> print()
st <- rd2("pipeline_state_survival_14to25.csv") |> filter(!is.na(VehicleClass), Age1 >= 2, Age1 <= 30) |> mutate(paper_year = as.integer(str_sub(year_pair, 1, 4)) + 1L)
cat("\n== share of states with lower loss than their own 2016-2019 mean, ages 2-30, all classes\n")
st |> summarise(loss = 1 - sum(CY2, na.rm = TRUE) / sum(CY1, na.rm = TRUE), .by = c(src, state_name, paper_year)) |>
  mutate(ratio = loss / mean(loss[paper_year %in% 2016:2019]), .by = c(src, state_name)) |> filter(paper_year >= 2022) |>
  summarise(median_ratio = round(median(ratio), 2), p10 = round(quantile(ratio, .1), 2), p90 = round(quantile(ratio, .9), 2), states_below_0.9 = sum(ratio < 0.9), .by = c(src, paper_year)) |> arrange(paper_year, src) |> print()
