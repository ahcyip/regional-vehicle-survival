suppressPackageStartupMessages(library(tidyverse))
s <- read_csv("data/net_imports_summary.csv", show_col_types = FALSE) |> filter(method == "old")
cat("--- top 6 exporters and importers by class, yrs_no2324 and yrs_all (age-mix counts/yr)\n")
s |> filter(year_set %in% c("yrs_no2324", "yrs_all")) |> arrange(Average_agemix) |>
  reframe(ex = paste(head(paste0(statename, " ", round(Average_agemix, -2)), 6), collapse = "; "),
          im = paste(head(paste0(statename, " ", round(Average_agemix, -2)), 6)[0], collapse = ""),
          imp = paste(rev(tail(paste0(statename, " ", round(Average_agemix, -2)), 6)), collapse = "; "),
          .by = c(year_set, VehicleClass)) |> select(-im) |> print(width = 300)
cat("--- Texas and Virginia by class\n")
s |> filter(statename %in% c("Texas", "Virginia", "Missouri", "Maryland"), year_set %in% c("yrs_no2324", "yrs_all")) |>
  mutate(rate = round(100 * Average, 2)) |> select(year_set, VehicleClass, statename, Average_agemix, rate) |> arrange(statename, VehicleClass) |> print(n = 30)
cat("--- national annual survival, all LDV, old ages, 2020/21 and 2022/23 repaired vs 2017/18-2019/20 mean\n")
n <- read_csv("data/pipeline_national_survival_14to25.csv", show_col_types = FALSE) |> filter(!is.na(VehicleClass), Age1 >= 22, Age1 <= 35)
n |> summarise(s = sum(CY2) / sum(CY1), .by = c(year_pair)) |> mutate(s = round(s, 3)) |> print()
cat("--- pickups ages 23-35: by pair, repaired\n")
n |> filter(VehicleClass == "Pickup") |> summarise(s = round(sum(CY2) / sum(CY1), 3), .by = year_pair) |> print()
