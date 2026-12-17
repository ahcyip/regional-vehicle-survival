# Effect of the 2026-12-07 additions to class_name_overrides.csv (renames that cross model families and four
# class corrections): pipeline outputs before and after, both with the Velocity-based 2024 file. Run from the repo root.
suppressMessages(library(tidyverse)); options(width = 250)
dirs <- c(before = "analysis/rename_fix/data_before_round2", after = "data")
rd <- function(f) imap(dirs, \(d, nm) read_csv(file.path(d, f), show_col_types = FALSE) |> mutate(set = nm)) |> list_rbind()
yp <- function(x) paste0(str_sub(x, 1, 4), "/", str_sub(x, 7, 8))
nat <- rd("pipeline_national_survival_14to25.csv") |> filter(!is.na(VehicleClass), Age1 >= 1, CY1 > 0) |> mutate(yp = yp(year_pair))
cat("== national annual net survival: largest changes by class, year-pair and age\n")
w <- nat |> transmute(set, VehicleClass, yp, Age1, s = CY2 / CY1) |> pivot_wider(names_from = set, values_from = s) |> mutate(d = after - before)
w |> slice_max(abs(d), n = 16) |> mutate(across(c(before, after, d), \(v) round(v, 3))) |> as.data.frame() |> print()
cat("\n== values moving by more than 0.5 point, by class and age band\n")
w |> mutate(band = cut(Age1, c(0, 8, 15, 22, 30, 60), labels = c("1-8", "9-15", "16-22", "23-30", "31+"))) |>
  summarise(n = n(), moved = sum(abs(d) > 0.005, na.rm = TRUE), max_pt = round(100 * max(abs(d), na.rm = TRUE), 2), .by = c(VehicleClass, band)) |> arrange(VehicleClass, band) |> as.data.frame() |> print()
cat("\n== 2016/17 SUVs ages 30-36, and 2020/21 SUVs ages 37-41; pickups 2014/15 ages 2-20 mean\n")
w |> filter((VehicleClass == "SUV" & yp == "2016/17" & Age1 %in% 30:36) | (VehicleClass == "SUV" & yp == "2020/21" & Age1 %in% 37:41)) |>
  mutate(across(c(before, after, d), \(v) round(v, 3))) |> as.data.frame() |> print()
nat |> filter(VehicleClass == "Pickup", Age1 >= 2, Age1 <= 20) |> summarise(s = round(sum(CY2) / sum(CY1), 4), .by = c(set, yp)) |> pivot_wider(names_from = set, values_from = s) |>
  mutate(d_pt = round(100 * (after - before), 2)) |> as.data.frame() |> print()
cat("\n== all light-duty, ages 22-41: range of the national annual rate\n")
nat |> filter(Age1 >= 22, Age1 <= 41) |> summarise(s = sum(CY2) / sum(CY1), .by = c(set, yp, Age1)) |>
  summarise(lo = round(min(s), 3), hi = round(max(s), 3), lo_at = paste(yp[which.min(s)], Age1[which.min(s)]), hi_at = paste(yp[which.max(s)], Age1[which.max(s)]), .by = set) |> print()
cat("\n== stock ages 2-8 by class, national (millions): change\n")
rd("state_vehtype_stock_by_year.csv") |> summarise(m = sum(stock) / 1e6, .by = c(set, year, VehicleClass)) |> pivot_wider(names_from = set, values_from = m) |>
  mutate(chg_k = round(1e3 * (after - before), 1)) |> select(year, VehicleClass, chg_k) |> pivot_wider(names_from = year, values_from = chg_k) |> as.data.frame() |> print()
cat("\n== state net-import rates (production method) by year: values moving by more than 0.1 point; largest move\n")
ni <- rd("net_imports_long.csv") |> filter(method == "old") |> select(set, year, VehicleClass, statename, value) |> pivot_wider(names_from = set, values_from = value) |> mutate(d = after - before)
ni |> summarise(n = n(), moved = sum(abs(d) > 0.001, na.rm = TRUE), max_pt = round(100 * max(abs(d), na.rm = TRUE), 2),
                at = paste(statename[which.max(abs(d))], VehicleClass[which.max(abs(d))]), .by = year) |> as.data.frame() |> print()
cat("\n== window averages: mean and largest change (points), sign and significance changes\n")
sm <- rd("net_imports_summary.csv") |> filter(method == "old") |> select(set, year_set, VehicleClass, statename, Average, significant, Average_agemix) |>
  pivot_wider(names_from = set, values_from = c(Average, significant, Average_agemix))
sm |> summarise(mean_abs = round(100 * mean(abs(Average_after - Average_before), na.rm = TRUE), 3), max_pt = round(100 * max(abs(Average_after - Average_before), na.rm = TRUE), 2),
                at = paste(statename[which.max(abs(Average_after - Average_before))], VehicleClass[which.max(abs(Average_after - Average_before))]),
                sign_flips = sum(sign(Average_after) != sign(Average_before), na.rm = TRUE), signif_changes = sum(significant_after != significant_before, na.rm = TRUE),
                gross_before = round(sum(pmax(Average_agemix_before, 0), na.rm = TRUE), -2), gross_after = round(sum(pmax(Average_agemix_after, 0), na.rm = TRUE), -2), .by = year_set) |> as.data.frame() |> print()
cat("\n== sign or significance changes, window yrs_no2324\n")
sm |> filter(year_set == "yrs_no2324", sign(Average_after) != sign(Average_before) | significant_after != significant_before) |>
  mutate(across(starts_with("Average_a") | starts_with("Average_b"), \(v) round(v, 4))) |> as.data.frame() |> print()

cat("\n== national annual net survival by class and age band, mean over year-pairs: before, after (ratio of sums)\n")
nat |> mutate(band = cut(Age1, c(0, 8, 15, 22, 30, 60), labels = c("1-8", "9-15", "16-22", "23-30", "31+"))) |>
  summarise(s = sum(CY2) / sum(CY1), .by = c(set, VehicleClass, band)) |> pivot_wider(names_from = set, values_from = s) |>
  mutate(d_pt = round(100 * (after - before), 2), across(c(before, after), \(v) round(v, 4))) |> arrange(VehicleClass, band) |> as.data.frame() |> print()
cat("\n== pickups, ages 23+ by year-pair: before, after\n")
nat |> filter(VehicleClass == "Pickup", Age1 >= 23) |> mutate(band = if_else(Age1 <= 30, "23-30", "31+")) |>
  summarise(s = sum(CY2) / sum(CY1), .by = c(set, yp, band)) |> pivot_wider(names_from = c(band, set), values_from = s) |>
  mutate(across(where(is.double), \(v) round(v, 4))) |> as.data.frame() |> print()
cat("\n== state stock ages 2-8: largest relative changes by state, class and year (%)\n")
rd("state_vehtype_stock_by_year.csv") |> pivot_wider(names_from = set, values_from = stock) |> mutate(pct = round(100 * (after / before - 1), 2)) |>
  slice_max(abs(pct), n = 12) |> as.data.frame() |> print()
cat("\n== window averages, production window yrs_no2324 and yrs1519: ten largest changes (points)\n")
sm |> filter(year_set %in% c("yrs_no2324", "yrs1519")) |> mutate(d_pt = round(100 * (Average_after - Average_before), 3)) |> slice_max(abs(d_pt), n = 10) |>
  select(year_set, VehicleClass, statename, Average_before, Average_after, d_pt) |> mutate(across(starts_with("Average"), \(v) round(100 * v, 2))) |> as.data.frame() |> print()
cat("\n== age-mix counts, window yrs1519, all classes summed: ten largest states before and after\n")
sm |> filter(year_set == "yrs1519") |> summarise(before = round(sum(Average_agemix_before, na.rm = TRUE)), after = round(sum(Average_agemix_after, na.rm = TRUE)), .by = statename) |>
  mutate(chg = after - before) |> slice_max(abs(before), n = 10) |> as.data.frame() |> print()
