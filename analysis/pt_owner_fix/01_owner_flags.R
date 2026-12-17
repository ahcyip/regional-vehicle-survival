# How do the two raw owner flags (fleet flag, individual/organisation flag) change across the year-end files?
# Input: owner_<year>.csv from kestrel/pt_owner_cells.R (state x county x fleet x indorg x model year, every vehicle).
# The interim files call a vehicle "indivnonflt" when fleet == "R" and indorg == "I", and "orgorflt" otherwise.
suppressPackageStartupMessages(library(tidyverse)); options(width = 230, pillar.sigfig = 4)
W <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/pt_owner_fix"
o <- map(2014:2025, \(y) read_csv(file.path(W, "cells", sprintf("owner_%d.csv", y)), show_col_types = FALSE,
                                  col_types = cols(.default = "c", vehicles = "d")) |> mutate(year = y)) |> list_rbind() |>
  mutate(my = suppressWarnings(as.integer(model_year)), age = year - my, combo = paste0(coalesce(fleet, "_"), "/", coalesce(indorg, "_")),
         ageg = case_when(is.na(age) ~ "no my", age <= 1 ~ "a<=1", age <= 4 ~ "a2-4", age <= 10 ~ "a5-10", TRUE ~ "a11+"))
saveRDS(o, file.path(W, "owner_flags_all_years.rds"))
cat("== national, all ages, millions by flag combination (fleet/indorg)\n")
o |> summarise(m = round(sum(vehicles) / 1e6, 2), .by = c(combo, year)) |> pivot_wider(names_from = year, values_from = m) |> arrange(combo) |> print(n = 40)
cat("\n== national, aged <=1, thousands by flag combination\n")
o |> filter(ageg == "a<=1") |> summarise(k = round(sum(vehicles) / 1e3), .by = c(combo, year)) |> pivot_wider(names_from = year, values_from = k) |> arrange(combo) |> print(n = 40)
for (s in c("New Jersey", "Massachusetts", "Indiana", "Oklahoma", "California", "New Mexico")) {
  cat("\n==", s, ", aged <=1, thousands by flag combination\n")
  o |> filter(state_name == s, ageg == "a<=1") |> summarise(k = round(sum(vehicles) / 1e3, 1), .by = c(combo, year)) |>
    pivot_wider(names_from = year, values_from = k) |> arrange(combo) |> print(n = 40)
}
cat("\n== share of vehicles aged <=1 that are NOT fleet R + individual I, by state, files 2014-2019 (percent)\n")
o |> filter(ageg == "a<=1", year <= 2020) |> summarise(org = 100 * sum(vehicles[combo != "R/I"]) / sum(vehicles), .by = c(state_name, year)) |>
  pivot_wider(names_from = year, values_from = org) |> mutate(step = `2017` - `2016`) |> arrange(step) |> mutate(across(where(is.numeric), \(v) round(v, 1))) |> print(n = 60)
