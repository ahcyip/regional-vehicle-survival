# Pipeline outputs with the delivered 2024 file (backup) and with the Velocity-based file (current data/).
suppressPackageStartupMessages(library(tidyverse)); options(width = 230)
new_dir <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/data"
old_dir <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/vel2024q4/data_with_delivered_2024"
rd2 <- \(f) bind_rows(delivered = read_csv(file.path(old_dir, f), show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e6),
                      velocity = read_csv(file.path(new_dir, f), show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e6), .id = "src")
nat <- rd2("pipeline_national_survival_14to25.csv") |> filter(!is.na(VehicleClass), Age1 >= 1) |>
  mutate(pair = paste0(str_sub(year_pair, 1, 4), "/", str_sub(year_pair, 7, 8)), CY1 = coalesce(CY1, 0), CY2 = coalesce(CY2, 0))
band <- \(a) cut(a, c(0, 1, 5, 10, 15, 20, 30, Inf), labels = c("1", "2-5", "6-10", "11-15", "16-20", "21-30", "31+"))
cat("== national loss rate (%), all classes, by pair and age band\n")
nat |> filter(year_pair >= 20212022) |> mutate(b = band(Age1)) |> summarise(loss = round(100 * (1 - sum(CY2) / sum(CY1)), 2), .by = c(src, pair, b)) |>
  pivot_wider(names_from = b, values_from = loss) |> arrange(pair, src) |> print()
cat("\n== pairs before 2023/24 unchanged? max abs difference in survival:\n")
nat |> filter(year_pair < 20232024) |> select(src, year_pair, Age1, VehicleClass, survival) |> pivot_wider(names_from = src, values_from = survival) |>
  summarise(max_diff = max(abs(delivered - velocity), na.rm = TRUE)) |> print()
long <- rd2("net_imports_long.csv") |> filter(method == "old")
cat("\n== state net-import rates (production method), by year-pair: size and agreement\n")
long |> filter(year >= 2021) |> select(src, VehicleClass, statename, year, value) |> pivot_wider(names_from = src, values_from = value) |>
  summarise(n = sum(!is.na(delivered) & !is.na(velocity)), n_velocity_only = sum(is.na(delivered) & !is.na(velocity)),
            sd_delivered_pts = 100 * sd(delivered, na.rm = TRUE), sd_velocity_pts = 100 * sd(velocity, na.rm = TRUE),
            cor = cor(delivered, velocity, use = "complete.obs"), mean_abs_change_pts = 100 * mean(abs(velocity - delivered), na.rm = TRUE), .by = year) |>
  mutate(across(where(is.double), \(x) round(x, 3))) |> arrange(year) |> print()
cat("\n== 2023/24 against 2024/25 across states (correlation of rates), by source\n")
long |> filter(year %in% c(2022, 2023, 2024)) |> select(src, VehicleClass, statename, year, value) |> pivot_wider(names_from = year, values_from = value, names_prefix = "y") |>
  summarise(cor_2223_2324 = round(cor(y2022, y2023, use = "complete.obs"), 3), cor_2324_2425 = round(cor(y2023, y2024, use = "complete.obs"), 3),
            slope_2324_on_2425 = round(coef(lm(y2023 ~ y2024))[2], 2), .by = src) |> print()
sm <- rd2("net_imports_summary.csv") |> filter(method == "old")
cat("\n== window averages (production method): change in rate and in count, velocity minus delivered\n")
sm |> select(src, year_set, VehicleClass, statename, Average, Average_agemix, significant) |> pivot_wider(names_from = src, values_from = c(Average, Average_agemix, significant)) |>
  summarise(n = n(), mean_abs_rate_change_pts = round(100 * mean(abs(Average_velocity - Average_delivered), na.rm = TRUE), 3),
            max_abs_rate_change_pts = round(100 * max(abs(Average_velocity - Average_delivered), na.rm = TRUE), 2),
            cor_rate = round(cor(Average_velocity, Average_delivered, use = "complete.obs"), 4),
            sign_flips = sum(sign(Average_velocity) != sign(Average_delivered), na.rm = TRUE),
            significance_changes = sum(significant_velocity != significant_delivered, na.rm = TRUE),
            gross_count_delivered = round(sum(pmax(Average_agemix_delivered, 0), na.rm = TRUE), -2), gross_count_velocity = round(sum(pmax(Average_agemix_velocity, 0), na.rm = TRUE), -2), .by = year_set) |> print()
cat("\n== largest changes in the all-years-except-2023/24 window (rate, points; count, vehicles a year)\n")
sm |> filter(year_set == "yrs_no2324") |> select(src, VehicleClass, statename, Average, Average_agemix) |> pivot_wider(names_from = src, values_from = c(Average, Average_agemix)) |>
  mutate(d_rate_pts = round(100 * (Average_velocity - Average_delivered), 2), rate_delivered = round(100 * Average_delivered, 2), rate_velocity = round(100 * Average_velocity, 2),
         count_delivered = round(Average_agemix_delivered, -1), count_velocity = round(Average_agemix_velocity, -1)) |>
  arrange(desc(abs(d_rate_pts))) |> select(VehicleClass, statename, rate_delivered, rate_velocity, d_rate_pts, count_delivered, count_velocity) |> head(12) |> print()
cat("\n== California, Florida, Texas, New York: yrs_no2324 window\n")
sm |> filter(year_set == "yrs_no2324", statename %in% c("California", "Florida", "Texas", "New York", "Mississippi")) |>
  transmute(src, VehicleClass, statename, rate = round(100 * Average, 2), count = round(Average_agemix, -1)) |> pivot_wider(names_from = src, values_from = c(rate, count)) |> arrange(statename, VehicleClass) |> print(n = 20)
