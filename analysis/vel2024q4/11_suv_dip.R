# The 2016/17 dip in SUV-and-van survival at ages 32-34 (model years 1982-1984): which class and models?
suppressPackageStartupMessages(library(tidyverse)); options(width = 240)
I <- "c:/users/ayip/OneDrive - NREL (1)/from eagle/experian/"
rd <- function(y, suffix = "") read_csv(paste0(I, "exp_", y, "_stock_interim", suffix, ".csv"), show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 2e5,
                                        col_select = c(vehicle_model_year, yip_tempo_class, stock)) |>
  filter(vehicle_model_year >= 1978, vehicle_model_year <= 1988) |>
  summarise(n = sum(stock, na.rm = TRUE), .by = c(vehicle_model_year, yip_tempo_class)) |> mutate(year = y)
cur <- map(2014:2019, rd) |> list_rbind() |> mutate(cls = coalesce(yip_tempo_class, "(none)"))
cat("== current interim files: SUV count by model year and file year (thousands)\n")
cur |> filter(cls == "SUV") |> transmute(my = vehicle_model_year, year, k = round(n / 1e3, 1)) |> pivot_wider(names_from = year, values_from = k) |> arrange(my) |> print(n = 20)
cat("== all classes, model years 1982-1984 together (thousands)\n")
cur |> filter(vehicle_model_year %in% 1982:1984) |> summarise(k = round(sum(n) / 1e3, 1), .by = c(cls, year)) |> pivot_wider(names_from = year, values_from = k) |> arrange(desc(`2016`)) |> print()
cat("== total of all classes by model year (thousands)\n")
cur |> summarise(k = round(sum(n) / 1e3, 1), .by = c(vehicle_model_year, year)) |> pivot_wider(names_from = year, values_from = k) |> arrange(vehicle_model_year) |> print(n = 20)
old <- map(2014:2019, \(y) rd(y, "_before_classfix")) |> list_rbind() |> mutate(cls = coalesce(yip_tempo_class, "(none)"))
cat("== BEFORE the class repair: model years 1982-1984 by class (thousands)\n")
old |> filter(vehicle_model_year %in% 1982:1984) |> summarise(k = round(sum(n) / 1e3, 1), .by = c(cls, year)) |> pivot_wider(names_from = year, values_from = k) |> arrange(desc(`2016`)) |> print()
saveRDS(list(cur = cur, old = old), "suv_dip_interim.rds")
