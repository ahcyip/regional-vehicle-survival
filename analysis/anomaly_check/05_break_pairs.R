suppressPackageStartupMessages(library(tidyverse))
long <- read_csv("data/net_imports_long.csv", show_col_types = FALSE) |> filter(method == "old")
s <- c("Tennessee", "New Mexico", "Alaska", "South Dakota", "Mississippi", "Rhode Island", "Hawaii", "Oklahoma")
long |> filter(statename %in% s) |> mutate(value = round(100 * value, 1)) |>
  select(statename, VehicleClass, year, value) |> pivot_wider(names_from = year, values_from = value) |>
  arrange(statename, VehicleClass) |> print(n = 30, width = 200)
