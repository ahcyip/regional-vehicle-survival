suppressPackageStartupMessages(library(tidyverse)); options(width = 230)
new_dir <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/data"
old_dir <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/vel2024q4/data_with_delivered_2024"
rd2 <- \(f) bind_rows(delivered = read_csv(file.path(old_dir, f), show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e6),
                      velocity = read_csv(file.path(new_dir, f), show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e6), .id = "src")
sm <- rd2("net_imports_summary.csv") |> filter(method == "old")
cat("== Oklahoma, production method, by window: rate % and count\n")
sm |> filter(statename == "Oklahoma") |> transmute(src, year_set, VehicleClass, rate = round(100 * Average, 2)) |> pivot_wider(names_from = c(VehicleClass, src), values_from = rate) |> print()
cat("\n== largest net exporters by count (age-mix), window excluding 2023/24, by class\n")
sm |> filter(year_set == "yrs_no2324") |> slice_min(Average_agemix, n = 6, by = c(src, VehicleClass)) |>
  summarise(top = paste0(statename, " ", round(Average_agemix / 1e3), "k", collapse = "; "), .by = c(VehicleClass, src)) |> arrange(VehicleClass, src) |> print(width = 300)
cat("\n== share of gross exports from the top 5 exporters\n")
sm |> filter(year_set == "yrs_no2324", Average_agemix < 0) |> arrange(Average_agemix) |>
  summarise(top5_share = round(sum(head(Average_agemix, 5)) / sum(Average_agemix), 2), gross_k = round(-sum(Average_agemix) / 1e3), .by = c(src, VehicleClass)) |> arrange(VehicleClass, src) |> print()
