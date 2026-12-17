# Extra numbers quoted on the data-update decks and the ASTR deck that deck_numbers.R does not print.
# Run from the repo root: Rscript "analysis/rename_fix/deck_numbers_extra.R" > "analysis/rename_fix/deck_numbers_extra.log"
suppressPackageStartupMessages(library(tidyverse))
options(width = 220, pillar.sigfig = 5)
rf <- "analysis/rename_fix"
dirs <- c(orig = file.path(rf, "data_original"), rep = file.path(rf, "data_repaired_delivered"), vel = "data")
rd <- function(f, where = dirs) imap(where, \(d, nm) read_csv(file.path(d, f), show_col_types = FALSE) |> mutate(set = nm)) |> list_rbind()

cat("== gross flow (sum of positive age-mix counts, production method) by window and version\n")
sm <- rd("net_imports_summary.csv") |> filter(method == "old")
sm |> summarise(gross = round(sum(pmax(Average_agemix, 0), na.rm = TRUE), -2), .by = c(set, year_set)) |>
  pivot_wider(names_from = set, values_from = gross) |> mutate(vel_vs_rep_pct = round(100 * (vel / rep - 1), 1)) |> as.data.frame() |> print()

cat("\n== sign changes of the window average, repaired (delivered 2024) vs original, window yrs_no2324 and yrs1519\n")
w <- sm |> select(set, year_set, VehicleClass, statename, Average) |> pivot_wider(names_from = set, values_from = Average)
w |> filter(year_set %in% c("yrs_no2324", "yrs1519"), sign(orig) != sign(rep)) |> mutate(across(c(orig, rep, vel), \(x) round(100 * x, 2))) |> as.data.frame() |> print()
cat("largest change repaired vs original:\n")
w |> filter(year_set %in% c("yrs_no2324", "yrs1519")) |> mutate(d = round(100 * (rep - orig), 2)) |> slice_max(abs(d), n = 2, by = year_set) |> as.data.frame() |> print()

cat("\n== 2022/23 net import rate (production method): Maryland, Missouri, Virginia; median of the other states\n")
ni <- rd("net_imports_long.csv") |> filter(method == "old", year == 2022)
cat("columns:", names(ni), "\n")
val <- intersect(c("net_import_rate", "rate", "NetImportRate", "value", "net_imports_rate"), names(ni))[1]
if (is.na(val)) val <- names(ni)[map_lgl(ni, is.double)][1]
cat("value column used:", val, "\n")
three <- c("Maryland", "Missouri", "Virginia")
ni |> filter(statename %in% three) |> summarise(lo = round(100 * min(.data[[val]]), 1), hi = round(100 * max(.data[[val]]), 1), .by = set) |> as.data.frame() |> print()
ni |> filter(!statename %in% three) |> summarise(median = round(100 * median(.data[[val]], na.rm = TRUE), 2), .by = set) |> as.data.frame() |> print()

cat("\n== loss rates (%) by age band, and 2024/25 as a share of the mean of earlier year-pairs\n")
an <- imap(c(orig = "v3_original", rep = "v3_repaired_delivered", vel = "v3_repaired_velocity"),
           \(d, nm) read_csv(file.path("analysis/figure_regen", d, "national_annual_rates_all_ldv.csv"), show_col_types = FALSE) |> mutate(set = nm)) |> list_rbind()
bands <- tribble(~band, ~lo, ~hi, "9-15", 9, 15, "16-22", 16, 22, "23-35", 23, 35, "9+", 9, 47)
loss <- bands |> pmap(\(band, lo, hi) an |> filter(Age1 >= lo, Age1 <= hi) |>
                        summarise(loss = 100 * (1 - sum(CY2) / sum(CY1)), .by = c(set, year_pair)) |> mutate(band = band)) |> list_rbind()
loss |> filter(set == "vel", year_pair %in% c("2022/23", "2023/24", "2024/25")) |> mutate(loss = round(loss, 3)) |>
  pivot_wider(names_from = year_pair, values_from = loss) |> as.data.frame() |> print()
ref <- list(`2016/17-2019/20` = c("2016/17", "2017/18", "2018/19", "2019/20"), `2015/16-2018/19` = c("2015/16", "2016/17", "2017/18", "2018/19"),
            `2015/16-2019/20` = c("2015/16", "2016/17", "2017/18", "2018/19", "2019/20"))
imap(ref, \(yp, nm) loss |> filter(set == "vel") |>
       summarise(ratio_2425 = round(loss[year_pair == "2024/25"] / mean(loss[year_pair %in% yp]), 3),
                 ratio_2223 = round(loss[year_pair == "2022/23"] / mean(loss[year_pair %in% yp]), 3),
                 ratio_2324_to_2425 = round(loss[year_pair == "2023/24"] / loss[year_pair == "2024/25"], 3), .by = band) |> mutate(reference = nm)) |>
  list_rbind() |> as.data.frame() |> print()

cat("\n== stability by class (netimports_by_year.qmd outputs)\n")
stab <- read_csv("est net flows/by_year/netimports_stability_by_state_old.csv", show_col_types = FALSE)
stab |> count(VehicleClass, verdict) |> pivot_wider(names_from = verdict, values_from = n, values_fill = 0) |> as.data.frame() |> print()
stab |> summarise(sign_share = round(weighted.mean(sign_share, n_years), 4), n_state_years = sum(n_years), .by = VehicleClass) |> as.data.frame() |> print()
cat("top-15 overlap with the next/previous year-pair:\n")
tk <- read_csv("est net flows/by_year/top_k_overlap_by_yearpair.csv", show_col_types = FALSE)
tk |> count(reference) |> as.data.frame() |> print()
tk |> summarise(exporters = round(mean(exporters), 2), importers = round(mean(importers), 2), .by = c(reference, VehicleClass)) |> as.data.frame() |> print()

cat("\n== population adjustment: A estimates\n")
read_csv("est net flows/population/A_estimates.csv", show_col_types = FALSE) |> filter(str_detect(spec, "through origin|structural")) |>
  mutate(A = round(A, 3)) |> as.data.frame() |> print()

cat("\n== renamed-model repair: net change in each class by file year (thousand vehicles)\n")
read_csv(file.path(rf, "rename_fix_log.csv"), show_col_types = FALSE) |>
  transmute(year, to_move = round(to_move / 1e3), Pickup = round(Pickup / 1e3), SUV = round(SUV / 1e3), cars = round((Compact + Midsize) / 1e3),
            heavy_duty = round(CLT_2b / 1e3), excluded = round(exclude / 1e3)) |> as.data.frame() |> print()

cat("\n== Sankey counts (age-mix, 2015-2019 window): largest changes from the original data, by class and all LDV\n")
am <- sm |> filter(year_set == "yrs1519") |> select(set, VehicleClass, statename, Average_agemix) |> pivot_wider(names_from = set, values_from = Average_agemix)
am |> mutate(d = vel - orig) |> slice_max(abs(d), n = 3, by = VehicleClass) |> as.data.frame() |> print()
am |> summarise(across(c(orig, rep, vel), sum), .by = statename) |> mutate(d = vel - orig) |> slice_max(abs(d), n = 4) |> as.data.frame() |> print()

cat("\n== pickup median lifetime and national annual rates by class, before the renamed-model repair vs now\n")
cat("(see deck_charts_v3.log and effect_of_rename_fix.log)\nDONE\n")
