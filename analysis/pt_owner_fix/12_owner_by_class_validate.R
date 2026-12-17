# Owner-type estimate by vehicle class: check of the staged files against the first version of the estimate.
#   before  the files as they stood before the repair (*_before_ptownerfix.csv)
#   v1      owner estimate with one share for all classes (installed 2026-12-11; snapshot in owner_v1_summary.rds)
#   v2      owner estimate within each class (analysis/pt_owner_fix/corrected/)
# Pooled cohort survival between consecutive files by owner type and class, nine re-coded states against the others.
# Run from the repo root: Rscript analysis/pt_owner_fix/12_owner_by_class_validate.R
suppressPackageStartupMessages({library(tidyverse); library(data.table)}); options(width = 220)
W <- "analysis/pt_owner_fix"; I <- "C:/Users/ayip/OneDrive - NREL (1)/from eagle/experian/"
nine <- c("Connecticut", "Indiana", "Massachusetts", "Minnesota", "New Jersey", "New Mexico", "Rhode Island", "South Dakota", "Wyoming")
rd <- function(path, y) {
  code <- intersect(c("Region", "FIPS_5"), names(fread(path, nrows = 0)))
  fread(path, colClasses = list(character = code), na.strings = c("NA", "")) |> as_tibble() |>
    filter(!is.na(vehicle_model_year)) |>
    mutate(cls = case_when(yip_tempo_class %in% c("Compact", "Midsize") ~ "Car", yip_tempo_class == "SUV" ~ "SUV", yip_tempo_class == "Pickup" ~ "Pickup")) |>
    summarise(n = sum(stock), .by = c(state_name, regtype, vehicle_model_year, cls, yip_tempo_class)) |> rename(my = vehicle_model_year) |> mutate(year = y)
}
v1_cache <- file.path(W, "owner_v1_summary.rds")   # made while v1 was the installed version
if (!file.exists(v1_cache)) saveRDS(map(2014:2018, \(y) rd(paste0(I, "exp_", y, "_stock_interim.csv"), y)) |> list_rbind(), v1_cache)
d <- bind_rows(before = map(2014:2018, \(y) rd(paste0(I, "exp_", y, "_stock_interim_before_ptownerfix.csv"), y)) |> list_rbind(),
               v1 = readRDS(v1_cache),
               v2 = map(2014:2018, \(y) rd(file.path(W, "corrected", paste0("exp_", y, "_stock_interim.csv")), y)) |> list_rbind(), .id = "v") |>
  mutate(grp = if_else(state_name %in% nine, "nine states", "other states"))
pair <- function(z, keys) z |> summarise(n = sum(n), .by = all_of(c("v", keys, "my", "year"))) |>
  (\(s) inner_join(s, s |> mutate(year = year - 1L) |> rename(n2 = n), by = c("v", keys, "my", "year")))() |> mutate(age = year - my)
show <- function(z, keys, ages) pair(z, keys) |> filter(between(age, ages[1], ages[2]), year <= 2017) |>
  summarise(s = round(100 * sum(n2) / sum(n), 1), .by = all_of(c("v", keys, "year"))) |>
  mutate(col = paste0(v, "_", year %% 100)) |> select(-v, -year) |> pivot_wider(names_from = col, values_from = s)
ord <- c("before_14", "v1_14", "v2_14", "before_15", "v1_15", "v2_15", "before_16", "v1_16", "v2_16", "v2_17")

cat("== totals: v2 against v1 and before, by state x model year x class x file (owner type aside): max absolute difference\n")
d |> summarise(n = sum(n), .by = c(v, state_name, my, yip_tempo_class, year)) |> pivot_wider(names_from = v, values_from = n, values_fill = 0) |>
  summarise(v2_vs_v1 = max(abs(v2 - v1)), .by = year) |> print()
cat("\n== vehicles coded organisation (thousands), nine states, by class and file\n")
d |> filter(grp == "nine states", regtype == "orgorflt", year <= 2017, !is.na(cls)) |> summarise(k = round(sum(n) / 1e3, 1), .by = c(v, cls, year)) |>
  pivot_wider(names_from = year, values_from = k) |> arrange(cls, v) |> print()

for (ages in list(c(2, 8), c(1, 3), c(9, 20))) {
  cat(sprintf("\n== pooled survival, ages %d-%d (percent), by owner type and class; columns = version_first year of the pair\n", ages[1], ages[2]))
  show(d |> filter(!is.na(cls)), c("grp", "regtype", "cls"), ages) |> select(grp, regtype, cls, any_of(ord)) |> arrange(regtype, cls, grp) |> print(n = 20)
}
cat("\n== organisation, ages 2-8, each of the nine states by class\n")
show(d |> filter(!is.na(cls), grp == "nine states", regtype == "orgorflt"), c("state_name", "cls"), c(2, 8)) |>
  select(state_name, cls, any_of(ord)) |> arrange(state_name, cls) |> print(n = 30)
cat("\n== individual, ages 2-8, each of the nine states by class\n")
show(d |> filter(!is.na(cls), grp == "nine states", regtype == "indivnonflt"), c("state_name", "cls"), c(2, 8)) |>
  select(state_name, cls, any_of(ord)) |> arrange(state_name, cls) |> print(n = 30)
cat("\n== all classes together (the check of the first version): ages 1-3 by owner type, nine states and others\n")
show(d, c("grp", "regtype"), c(1, 3)) |> select(grp, regtype, any_of(ord)) |> arrange(regtype, grp) |> print()
cat("\n== share of vehicles aged <= 1 coded organisation (percent), by class, nine states and others\n")
d |> filter(year - my <= 1, !is.na(cls)) |> summarise(p = round(100 * sum(n[regtype == "orgorflt"]) / sum(n), 1), .by = c(v, grp, cls, year)) |>
  pivot_wider(names_from = year, values_from = p) |> arrange(cls, grp, v) |> print(n = 20)
