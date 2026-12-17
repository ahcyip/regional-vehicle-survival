suppressPackageStartupMessages(library(tidyverse)); options(width = 200)
dirs <- c(delivered = "analysis/vel2024q4/data_with_delivered_2024", velocity = "analysis/vel2024q4/data_with_velocity_2024", alt = "data")
x <- imap(dirs, \(d, s) read_csv(file.path(d, "pipeline_national_survival_14to25.csv"), show_col_types = FALSE, guess_max = 1e6)) |> list_rbind(names_to = "src") |>
  mutate(paper_year = as.integer(str_sub(year_pair, 1, 4)) + 1L, CY1 = coalesce(CY1, 0), CY2 = coalesce(CY2, 0))
f <- \(d, lab) d |> summarise(e = round(sum(CY2 - CY1) / 1e6, 1), .by = c(src, paper_year)) |> pivot_wider(names_from = src, values_from = e) |> arrange(paper_year) |> mutate(def = lab)
bind_rows(f(x |> filter(Age1 <= 0), "all classes incl. NA, Age1<=0"),
          f(x |> filter(Age1 <= 0, !is.na(VehicleClass)), "LDV classes, Age1<=0"),
          f(x |> filter(Age1 <= 1, !is.na(VehicleClass)), "LDV classes, Age1<=1"),
          x |> filter(Age1 <= 0, !is.na(VehicleClass)) |> summarise(e = round(sum(CY2) / 1e6, 1), .by = c(src, paper_year)) |> pivot_wider(names_from = src, values_from = e) |> arrange(paper_year) |> mutate(def = "LDV classes, CY2 stock at Age1<=0")) |>
  filter(paper_year %in% c(2016, 2019, 2021, 2022, 2023, 2024, 2025)) |> print(n = 60)
print(count(x, src, VehicleClass))
