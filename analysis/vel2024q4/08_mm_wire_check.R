suppressPackageStartupMessages(library(tidyverse)); options(width = 230)
P <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/viod/mm_panel"
ct <- cols(snapshot = "c", snap_time = "d", make = "c", model = "c", make_raw = "c", model_raw = "c", model_year = "i", fuel_type_group = "c", fuel_type = "c", powertrain = "c", powertrain_fixed = "c", vehicles = "d")
panel <- read_csv(file.path(P, "national_mm_panel.csv"), col_types = ct, num_threads = 1, lazy = FALSE)
est <- read_csv(file.path(P, "national_mm_panel_2024Q4_velocity_est.csv"), col_types = ct, num_threads = 1, lazy = FALSE)
cat("estimate rows", nrow(est), "delivered 2024Q4 rows", sum(panel$snapshot == "2024Q4"), " totals", sum(est$vehicles), sum(panel$vehicles[panel$snapshot == "2024Q4"]), "\n")
diag <- function(pn, label) {
  yr <- pn |> filter(str_ends(snapshot, "Q4")) |> mutate(year = as.integer(str_sub(snapshot, 1, 4)))
  n <- yr |> summarise(n = sum(vehicles), .by = c(year, model_year))
  cells <- full_join(rename(n, n_t = n), n |> mutate(year = year - 1L) |> rename(n_t1 = n), by = c("year", "model_year")) |>
    filter(year %in% 2014:2024) |> mutate(across(c(n_t, n_t1), \(x) coalesce(x, 0)), age = year - model_year) |> filter(age >= 1, age <= 30, n_t > 0)
  w <- cells |> filter(age >= 2, age <= 25) |> summarise(w = sum(n_t), .by = age) |> mutate(w = w / sum(w))
  cells |> inner_join(w, by = join_by(age)) |> summarise(std = sum(w * n_t1 / n_t), .by = year) |> mutate(dev = std - median(std), src = label)
}
new_panel <- bind_rows(panel |> filter(snapshot != "2024Q4"), est |> mutate(snapshot = "2024Q4"))
bind_rows(diag(panel, "delivered"), diag(new_panel, "velocity_est")) |> mutate(std = round(100 * std, 2), dev = round(100 * dev, 2)) |>
  pivot_wider(names_from = src, values_from = c(std, dev)) |> arrange(year) |> print(n = 12)

tr <- readRDS("mm_triples.rds")
kk <- 50
pred <- function(w, theta) w |> mutate(r = (n1 + kk) / (n0 + kk), M0 = sum(n0), M1 = sum(n1), M2 = sum(n2), .by = c(triple, cell)) |>
  mutate(rbar = (M1 + kk) / (M0 + kk), raw = n1 * (r / rbar)^theta, pred = raw * M2 / sum(raw), .by = c(triple, cell)) |> mutate(pred = if_else(is.finite(pred), pred, n1))
cat("\n== quarter-ahead error by exact age (age = calendar year of the target - model year), cells of 2,000+ vehicles: mean abs error in % of the count\n")
map(c(margin = 0, t25 = 0.25, t50 = 0.5, t100 = 1), \(th) pred(tr, th) |> filter(n1 >= 2000, n2 > 0, age >= -1, age <= 4) |>
      summarise(mae = round(100 * sum(abs(pred - n2)) / sum(n1), 2), cells = n(), .by = c(triple, age))) |> list_rbind(names_to = "method") |>
  pivot_wider(names_from = method, values_from = mae) |> arrange(triple, age) |> print(n = 20)
