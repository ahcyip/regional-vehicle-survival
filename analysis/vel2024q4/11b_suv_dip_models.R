suppressPackageStartupMessages(library(tidyverse)); options(width = 250)
C <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/viod/class_fix"
x <- readRDS(file.path(C, "reclass_all_names.rds"))
cat(names(x), "\n")
x <- x |> mutate(final = case_when(status %in% c("move", "no class -> target") ~ target, TRUE ~ cur), final = coalesce(final, "(none)"))
d <- x |> filter(model_year %in% 1981:1984, year %in% 2015:2018)
cat("== check: class totals rebuilt from the panel, MY 1981-84 (thousands)\n")
d |> summarise(k = round(sum(vehicles) / 1e3, 1), .by = c(final, year)) |> pivot_wider(names_from = year, values_from = k) |> print()
cat("\n== model families (crosswalked names), MY 1981-84: vehicles by final class and file year; largest 2016->2017 changes in SUV or CLT_2b\n")
f <- d |> summarise(n = sum(vehicles), .by = c(make, model, final, year)) |> pivot_wider(names_from = year, values_from = n, values_fill = 0, names_prefix = "y") |>
  mutate(chg = y2017 - y2016, expected = -0.09 * y2016, excess = chg - expected)
f |> filter(final %in% c("SUV", "CLT_2b", "exclude", "Pickup")) |> arrange(desc(abs(excess))) |> head(24) |> mutate(across(c(expected, excess), round)) |> print(n = 24)
cat("\n== the same by raw names for the families with the largest shifts\n")
top <- f |> filter(final %in% c("SUV", "CLT_2b")) |> slice_max(abs(excess), n = 6) |> distinct(make, model)
d |> semi_join(top, by = join_by(make, model)) |> summarise(n = sum(vehicles), .by = c(make, model, make_raw, model_raw, cur, target, final, basis, year)) |>
  pivot_wider(names_from = year, values_from = n, values_fill = 0, names_prefix = "y") |> arrange(make, model, desc(y2016 + y2017)) |> print(n = 60)
