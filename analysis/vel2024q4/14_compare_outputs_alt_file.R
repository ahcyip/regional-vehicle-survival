# Pipeline outputs with the Velocity-based 2024 file (backup) and with the 2024 file built from the alternative
# 2024 Q4 file (current data/). Run from the repo root.
suppressPackageStartupMessages(library(tidyverse)); options(width = 230)
new_dir <- "data"; old_dir <- "analysis/vel2024q4/data_with_velocity_2024"
rd2 <- \(f) bind_rows(velocity = read_csv(file.path(old_dir, f), show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e6),
                      alt = read_csv(file.path(new_dir, f), show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e6), .id = "src")
pr <- \(yp) paste0(str_sub(yp, 1, 4), "/", str_sub(yp, 7, 8))
band <- \(a) cut(a, c(0, 1, 5, 10, 15, 20, 30, Inf), labels = c("1", "2-5", "6-10", "11-15", "16-20", "21-30", "31+"))

nat <- rd2("pipeline_national_survival_14to25.csv") |> filter(!is.na(VehicleClass), Age1 >= 1) |> mutate(pair = pr(year_pair), CY1 = coalesce(CY1, 0), CY2 = coalesce(CY2, 0))
cat("== national loss rate (%), all classes, by pair and age band\n")
nat |> filter(year_pair >= 20222023) |> mutate(b = band(Age1)) |> summarise(loss = round(100 * (1 - sum(CY2) / sum(CY1)), 2), .by = c(src, pair, b)) |>
  pivot_wider(names_from = b, values_from = loss) |> arrange(pair, src) |> print()
cat("\n== national loss rate (%), by class, pair and age band\n")
nat |> filter(year_pair >= 20232024) |> mutate(b = band(Age1)) |> summarise(loss = round(100 * (1 - sum(CY2) / sum(CY1)), 2), .by = c(src, pair, VehicleClass, b)) |>
  pivot_wider(names_from = b, values_from = loss) |> arrange(pair, VehicleClass, src) |> print(n = 20)
cat("\n== pairs before 2023/24 unchanged? max abs difference in national survival:\n")
nat |> filter(year_pair < 20232024) |> select(src, year_pair, Age1, VehicleClass, survival) |> pivot_wider(names_from = src, values_from = survival) |>
  summarise(max_diff = max(abs(velocity - alt), na.rm = TRUE)) |> print()
cat("\n== national survival by age (the Greene national file), 2023/24 and 2024/25: change in points, ages 1-40\n")
n2 <- rd2("national_14to25_survival.csv") |> filter(yearpair >= 20232024, Age1 >= 1, Age1 <= 40) |> pivot_wider(names_from = src, values_from = survival) |> mutate(d = 100 * (alt - velocity))
n2 |> summarise(n = n(), mean_d = round(mean(d, na.rm = TRUE), 3), mean_abs = round(mean(abs(d), na.rm = TRUE), 3), max_abs = round(max(abs(d), na.rm = TRUE), 2),
                age_of_max = Age1[which.max(abs(d))], .by = c(yearpair, VehicleClass)) |> arrange(yearpair, VehicleClass) |> print()
cat("\n   selected ages (survival %, Velocity-based -> new file)\n")
n2 |> filter(Age1 %in% c(2, 5, 10, 15, 20, 25, 30)) |> transmute(pair = pr(yearpair), VehicleClass, Age1, v = sprintf("%.2f -> %.2f", 100 * velocity, 100 * alt)) |>
  pivot_wider(names_from = Age1, values_from = v, names_prefix = "age ") |> arrange(pair, VehicleClass) |> print()

cat("\n== state survival by age (the Greene state file), ages 2-25, cells with 1,000+ vehicles: change in points\n")
stp <- rd2("pipeline_state_survival_14to25.csv") |> filter(regtype == "ALL_OWNERS", Tech == "ALL_TECHS", !is.na(VehicleClass), year_pair >= 20232024, Age1 >= 2, Age1 <= 25) |>
  select(src, year_pair, state_name, Age1, VehicleClass, CY1, CY2, survival) |> pivot_wider(names_from = src, values_from = c(CY1, CY2, survival)) |>
  mutate(d = 100 * (survival_alt - survival_velocity))
stp |> filter(pmin(CY1_alt, CY1_velocity, CY2_alt, CY2_velocity) >= 1000) |>
  summarise(cells = n(), mean_d = round(mean(d), 3), sd_d = round(sd(d), 3), mean_abs = round(mean(abs(d)), 3), p01 = round(quantile(d, .01), 2), p99 = round(quantile(d, .99), 2),
            share_over_1pt = round(mean(abs(d) > 1), 4), .by = c(year_pair, VehicleClass)) |> arrange(year_pair, VehicleClass) |> print()
cat("\n   state x class, ages 2-25 pooled: largest changes in survival (points)\n")
stp |> summarise(across(c(CY1_alt, CY1_velocity, CY2_alt, CY2_velocity), \(x) sum(x, na.rm = TRUE)), .by = c(year_pair, state_name, VehicleClass)) |>
  mutate(pair = pr(year_pair), surv_velocity = round(100 * CY2_velocity / CY1_velocity, 2), surv_alt = round(100 * CY2_alt / CY1_alt, 2), d = round(surv_alt - surv_velocity, 2)) |>
  arrange(desc(abs(d))) |> select(pair, state_name, VehicleClass, surv_velocity, surv_alt, d) |> head(16) |> print()

long <- rd2("net_imports_long.csv") |> filter(method == "old")
cat("\n== state net-import rates (production method), by year-pair\n")
long |> filter(year >= 2021) |> select(src, VehicleClass, statename, year, value) |> pivot_wider(names_from = src, values_from = value) |>
  summarise(n = sum(!is.na(velocity) & !is.na(alt)), only_one = sum(is.na(velocity) != is.na(alt)),
            sd_velocity_pts = 100 * sd(velocity, na.rm = TRUE), sd_alt_pts = 100 * sd(alt, na.rm = TRUE),
            cor = cor(velocity, alt, use = "complete.obs"), mean_abs_change_pts = 100 * mean(abs(alt - velocity), na.rm = TRUE),
            max_abs_change_pts = 100 * max(abs(alt - velocity), na.rm = TRUE), .by = year) |>
  mutate(across(where(is.double), \(x) round(x, 3))) |> arrange(year) |> print()
cat("\n   largest changes in a single year-pair (points)\n")
long |> filter(year >= 2023) |> select(src, VehicleClass, statename, year, value) |> pivot_wider(names_from = src, values_from = value) |>
  mutate(d = round(100 * (alt - velocity), 2), velocity = round(100 * velocity, 2), alt = round(100 * alt, 2)) |> arrange(desc(abs(d))) |> head(14) |> print()
cat("\n== 2023/24 against 2024/25 across states (correlation of rates), by source\n")
long |> filter(year %in% c(2022, 2023, 2024)) |> select(src, VehicleClass, statename, year, value) |> pivot_wider(names_from = year, values_from = value, names_prefix = "y") |>
  summarise(cor_2223_2324 = round(cor(y2022, y2023, use = "complete.obs"), 3), cor_2324_2425 = round(cor(y2023, y2024, use = "complete.obs"), 3), .by = src) |> print()

sm <- rd2("net_imports_summary.csv") |> filter(method == "old")
cat("\n== window averages (production method): change in rate and in count, new file minus Velocity-based\n")
sm |> select(src, year_set, VehicleClass, statename, Average, Average_agemix, significant) |> pivot_wider(names_from = src, values_from = c(Average, Average_agemix, significant)) |>
  summarise(n = n(), mean_abs_rate_change_pts = round(100 * mean(abs(Average_alt - Average_velocity), na.rm = TRUE), 3),
            max_abs_rate_change_pts = round(100 * max(abs(Average_alt - Average_velocity), na.rm = TRUE), 2),
            cor_rate = round(cor(Average_alt, Average_velocity, use = "complete.obs"), 5),
            sign_flips = sum(sign(Average_alt) != sign(Average_velocity), na.rm = TRUE),
            significance_changes = sum(significant_alt != significant_velocity, na.rm = TRUE),
            gross_count_velocity = round(sum(pmax(Average_agemix_velocity, 0), na.rm = TRUE), -2), gross_count_alt = round(sum(pmax(Average_agemix_alt, 0), na.rm = TRUE), -2), .by = year_set) |> print()
cat("\n   largest changes, windows that contain 2023/24 or 2024/25 (rate, points; count, vehicles a year)\n")
sm |> select(src, year_set, VehicleClass, statename, Average, Average_agemix, significant) |> pivot_wider(names_from = src, values_from = c(Average, Average_agemix, significant)) |>
  mutate(d_rate_pts = round(100 * (Average_alt - Average_velocity), 2), rate_velocity = round(100 * Average_velocity, 2), rate_alt = round(100 * Average_alt, 2),
         count_velocity = round(Average_agemix_velocity, -1), count_alt = round(Average_agemix_alt, -1)) |>
  arrange(desc(abs(d_rate_pts))) |> select(year_set, VehicleClass, statename, rate_velocity, rate_alt, d_rate_pts, count_velocity, count_alt, significant_velocity, significant_alt) |> head(14) |> print()
cat("\n   sign or significance changes\n")
sm |> select(src, year_set, VehicleClass, statename, Average, significant) |> pivot_wider(names_from = src, values_from = c(Average, significant)) |>
  filter(sign(Average_alt) != sign(Average_velocity) | significant_alt != significant_velocity) |>
  mutate(across(starts_with("Average"), \(x) round(100 * x, 2))) |> print(n = 30)

g <- rd2("greene_intermediate.csv")
cat("\n== greene_intermediate.csv (2014-2021 windows): max abs difference over all numeric columns\n")
g |> pivot_longer(where(is.numeric)) |> pivot_wider(names_from = src, values_from = value) |> summarise(max_abs = max(abs(alt - velocity), na.rm = TRUE)) |> print()
stk <- rd2("state_vehtype_stock_by_year.csv") |> filter(year == 2024) |> pivot_wider(names_from = src, values_from = stock) |> mutate(pct = round(100 * (alt / velocity - 1), 2))
cat("\n== year-end 2024 stock by state and class: new file against Velocity-based (%)\n")
stk |> summarise(velocity = sum(velocity), alt = sum(alt), .by = VehicleClass) |> mutate(pct = round(100 * (alt / velocity - 1), 3)) |> print()
stk |> arrange(desc(abs(pct))) |> head(12) |> print()
cat("DONE\n")
