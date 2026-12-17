# Check of the override list: apply data/raw/class_name_overrides.csv to the name-level class table and
# repeat the scan for class-mix jumps between consecutive files (groups: Car, SUV, Pickup, outside).
# Run from the repo root.
suppressMessages(library(tidyverse)); options(width = 250)
grp <- function(x) case_when(x %in% c("Compact", "Midsize") ~ "Car", x %in% c("SUV", "Pickup") ~ x, TRUE ~ "outside")
ov <- read_csv("data/raw/class_name_overrides.csv", show_col_types = FALSE) |>
  transmute(mk = make_raw, md = model_raw, to = class, f = coalesce(model_year_from, -Inf), t = coalesce(model_year_to, Inf))
n0 <- readRDS("analysis/vel2024q4/names_class_all_years.rds") |> filter(!is.na(model_year), model_year >= 1967) |>
  mutate(mk = str_to_upper(make_raw), md = str_to_upper(model_raw))
n1 <- n0 |> left_join(ov, by = join_by(mk, md)) |> mutate(final = if_else(!is.na(to) & model_year >= f & model_year <= t, to, final))
scan <- function(n) {
  n <- n |> mutate(g = grp(final))
  mix <- n |> summarise(v = sum(vehicles), .by = c(make, model, model_year, year, g))
  tot <- mix |> summarise(tot = sum(v), .by = c(make, model, model_year, year))
  full <- tot |> cross_join(tibble(g = c("Car", "SUV", "Pickup", "outside"))) |> left_join(mix, by = join_by(make, model, model_year, year, g)) |> mutate(v = coalesce(v, 0), share = v / tot)
  full |> inner_join(full |> transmute(make, model, model_year, g, year = year - 1, tot2 = tot, share2 = share), by = join_by(make, model, model_year, year, g)) |>
    filter(year + 1 - model_year >= 2) |> mutate(d = share2 - share) |>
    summarise(moved = sum(pmax(d, 0)) * first(pmin(tot, tot2)), share_moved = sum(pmax(d, 0)),
              from = paste(g[d < -0.005], collapse = "+"), to = paste(g[d > 0.005], collapse = "+"), .by = c(make, model, model_year, year))
}
s0 <- scan(n0); s1 <- scan(n1)
cat("vehicles changing group between consecutive files (thousands, all file-pairs): before", round(sum(s0$moved) / 1e3, 1), " after", round(sum(s1$moved) / 1e3, 1), "\n")
cat("\n== by file-pair (thousands)\n")
full_join(s0 |> summarise(before = round(sum(moved) / 1e3, 1), .by = year), s1 |> summarise(after = round(sum(moved) / 1e3, 1), .by = year), by = "year") |> arrange(year) |>
  mutate(pair = paste0(year, "/", (year + 1) %% 100)) |> print()
cat("\n== largest families left (1+ point and 30+ vehicles in a model year)\n")
s1 |> filter(share_moved >= 0.01, moved >= 30) |> summarise(k = round(sum(moved) / 1e3, 2), my_lo = min(model_year), my_hi = max(model_year),
  pairs = paste(sort(unique(paste0(year, "/", (year + 1) %% 100))), collapse = " "), .by = c(make, model, from, to)) |> arrange(desc(k)) |> print(n = 30)
cat("\n== vehicles whose class the overrides change, by file year (thousands), old group -> new group\n")
n1 |> mutate(old = n0$final) |> filter(old != final) |> summarise(k = round(sum(vehicles) / 1e3, 1), .by = c(year, old, final)) |> arrange(year) |>
  pivot_wider(names_from = year, values_from = k, values_fill = 0) |> arrange(old, final) |> as.data.frame() |> print()
cat("\n== net change by analysis group and file year (thousands)\n")
n1 |> mutate(old = n0$final) |> filter(old != final) |> select(year, vehicles, old, final) |>
  pivot_longer(c(old, final), names_to = "side", values_to = "cls") |> mutate(g = grp(cls), v = if_else(side == "old", -vehicles, vehicles)) |>
  summarise(k = round(sum(v) / 1e3, 1), .by = c(year, g)) |> arrange(year) |> pivot_wider(names_from = year, values_from = k, values_fill = 0) |> as.data.frame() |> print()
