suppressPackageStartupMessages(library(tidyverse)); options(width = 250)
C <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/viod/class_fix"
x <- readRDS(file.path(C, "reclass_all_names.rds")) |>
  mutate(final = coalesce(case_when(status %in% c("move", "no class -> target") ~ target, TRUE ~ cur), "(none)"))
cat("== Chevrolet and GMC 3/4-ton and 1-ton names, all model years: vehicles by file year (thousands)\n")
x |> filter(make %in% c("CHEVROLET", "GMC"), model %in% c("C/K 20", "C/K 30", "C/K 10") | model_raw %in% c("20/2500", "30/3500", "10/1500", "C/K20", "C/K30", "C/K10", "2500", "3500", "1500")) |>
  summarise(k = round(sum(vehicles) / 1e3, 1), .by = c(make, model, model_raw, final, year)) |> pivot_wider(names_from = year, values_from = k, values_fill = 0, names_sort = TRUE) |>
  arrange(make, model, model_raw) |> print(n = 40)
cat("\n== raw name 20/2500 (Chevrolet) by model year: 2016 file, 2017 file\n")
x |> filter(make_raw == "CHEVROLET", model_raw %in% c("20/2500", "C/K20"), year %in% c(2016, 2017)) |> summarise(n = sum(vehicles), .by = c(model_raw, model_year, year)) |>
  pivot_wider(names_from = c(model_raw, year), values_from = n, values_fill = 0, names_sort = TRUE) |> arrange(model_year) |> print(n = 40)
cat("\n== 2020 -> 2021, model year 1981, SUV class: families with the largest change\n")
d <- x |> filter(model_year %in% 1980:1982, year %in% 2019:2022)
d |> summarise(k = round(sum(vehicles) / 1e3, 2), .by = c(final, model_year, year)) |> filter(final %in% c("SUV", "CLT_2b", "Pickup")) |> pivot_wider(names_from = year, values_from = k) |> arrange(final, model_year) |> print()
d |> filter(model_year == 1981) |> summarise(n = sum(vehicles), .by = c(make, model, final, year)) |> pivot_wider(names_from = year, values_from = n, values_fill = 0, names_prefix = "y") |>
  mutate(chg = y2021 - y2020) |> filter(final %in% c("SUV", "CLT_2b", "Pickup", "exclude")) |> arrange(desc(abs(chg))) |> head(10) |> print()
d |> filter(model_year == 1981, make == "JEEP" | model %in% c("C/K 20")) |> summarise(n = sum(vehicles), .by = c(make, model, make_raw, model_raw, final, basis, year)) |>
  pivot_wider(names_from = year, values_from = n, values_fill = 0, names_prefix = "y") |> arrange(desc(abs(y2021 - y2020))) |> head(12) |> print()
