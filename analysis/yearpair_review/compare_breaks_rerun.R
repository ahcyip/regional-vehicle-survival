# Before/after the coverage-break rule: national survival, state rates by pair, and window averages.
# Run from the repo root: Rscript "analysis/yearpair_review/compare_breaks_rerun.R"
suppressPackageStartupMessages(library(tidyverse))
before_dir <- "C:/Users/ayip/AppData/Local/Temp/claude/8ef86cb7ded986c2/6ac933b5-4e1c-401d-923b-24c03eb17887/scratchpad/baseline_before_breaks/data"
rd <- function(f) bind_rows(before = read_csv(file.path(before_dir, f), show_col_types = FALSE),
                            after = read_csv(file.path("data", f), show_col_types = FALSE), .id = "data")

cat("--- national annual survival, all LDV, change by pair and age band (points)\n")
rd("pipeline_national_survival_14to25.csv") |> filter(!is.na(VehicleClass), !is.na(Age1), Age1 >= 2, Age1 <= 30) |>
  mutate(band = cut(Age1, c(1, 8, 14, 21, 30), labels = c("2-8", "9-14", "15-21", "22-30"))) |>
  summarise(s = sum(CY2) / sum(CY1), .by = c(data, year_pair, band)) |>
  pivot_wider(names_from = data, values_from = s) |> mutate(d = round(100 * (after - before), 2)) |>
  select(year_pair, band, d) |> pivot_wider(names_from = band, values_from = d) |> print(n = 20)

cat("--- state rates (old method): pairs where any rate moved, max and mean abs change (points)\n")
rd("net_imports_long.csv") |> filter(method == "old") |> select(data, VehicleClass, statename, year, value) |>
  pivot_wider(names_from = data, values_from = value) |>
  summarise(max_abs = round(100 * max(abs(after - before), na.rm = TRUE), 3),
            mean_abs = round(100 * mean(abs(after - before), na.rm = TRUE), 3), .by = year) |> print(n = 20)

cat("--- window averages (old method): Spearman, max abs change, sign flips, by window and class\n")
s <- rd("net_imports_summary.csv") |> filter(method == "old") |>
  select(data, year_set, VehicleClass, statename, Average, Average_agemix)
w <- s |> pivot_wider(names_from = data, values_from = c(Average, Average_agemix))
w |> filter(!is.na(Average_before)) |>
  summarise(spearman = round(cor(Average_before, Average_after, method = "spearman", use = "complete.obs"), 3),
            max_abs_pts = round(100 * max(abs(Average_after - Average_before), na.rm = TRUE), 2),
            flips = sum(sign(Average_after) != sign(Average_before), na.rm = TRUE),
            .by = c(year_set, VehicleClass)) |> print(n = 20)
cat("--- sign flips, all windows\n")
w |> filter(!is.na(Average_before), sign(Average_after) != sign(Average_before)) |>
  mutate(across(starts_with("Average_"), \(x) if_else(abs(x) < 1, round(100 * x, 2), round(x)))) |>
  select(year_set, VehicleClass, statename, Average_before, Average_after, Average_agemix_before, Average_agemix_after) |> print(n = 30)
cat("--- new window yrs_no2324 vs yrs_all and yrs_excl (after): Spearman and max abs difference\n")
a <- s |> filter(data == "after") |> select(year_set, VehicleClass, statename, Average) |> pivot_wider(names_from = year_set, values_from = Average)
a |> summarise(sp_all = round(cor(yrs_no2324, yrs_all, method = "spearman"), 3), max_all = round(100 * max(abs(yrs_no2324 - yrs_all)), 2),
               sp_excl = round(cor(yrs_no2324, yrs_excl, method = "spearman"), 3), max_excl = round(100 * max(abs(yrs_no2324 - yrs_excl)), 2),
               .by = VehicleClass) |> print()
cat("--- top exporters and importers in yrs_no2324 (age-mix counts per year, rate %)\n")
s |> filter(data == "after", year_set == "yrs_no2324") |>
  mutate(rate = round(100 * Average, 1)) |> arrange(Average_agemix) |>
  reframe(bind_rows(slice_head(pick(everything()), n = 5), slice_tail(pick(everything()), n = 5)), .by = VehicleClass) |>
  select(VehicleClass, statename, Average_agemix, rate) |> print(n = 30)
cat("--- national balance in each window (gross imports as % of gross exports), after\n")
s |> filter(data == "after") |> summarise(balance = round(100 * sum(pmax(Average_agemix, 0)) / sum(pmax(-Average_agemix, 0)), 1),
                                          .by = c(year_set, VehicleClass)) |> pivot_wider(names_from = VehicleClass, values_from = balance) |> print()
