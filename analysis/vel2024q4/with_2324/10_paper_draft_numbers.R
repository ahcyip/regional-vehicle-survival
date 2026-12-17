# Numbers quoted in the make/model paper draft, from the previous outputs and the current ones.
suppressPackageStartupMessages(library(tidyverse)); options(width = 250)
old <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/vel2024q4/outputs_without_2023_24_2026-12-08"
new <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/est net flows"
# Since 2026-12-09 the current report outputs are split: net-flow outputs in est net flows/, the others
# (makemodel/, cohort/, survival by powertrain in ev/) in docs/figures/. cur() finds a file in either place.
FIG <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/docs/figures"
cur <- function(...) { a <- file.path(new, ...); b <- file.path(FIG, ...); if (!file.exists(a) && file.exists(b)) b else a }
ls_cur <- function(d, ...) union(list.files(file.path(new, d), ...), list.files(file.path(FIG, d), ...))
rd2 <- \(sub, f) bind_rows(old = read_csv(file.path(old, sub, f), show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e5),
                           new = read_csv(cur(sub, f), show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e5), .id = "src")
m <- rd2("makemodel", "mm_survival_all_models.csv")
cat("== combinations\n"); m |> distinct(src, make, model, powertrain) |> count(src) |> print()
b <- rd2("makemodel", "benchmark_survival.csv")
cat("== benchmarks: cum at ages, median life (first age reached with cum < 50%), last age\n")
b |> summarise(a5 = round(100 * cum_survival[age_reached == 5], 1), a10 = round(100 * cum_survival[age_reached == 10], 1), a12 = round(100 * cum_survival[age_reached == 12], 1),
               a13 = round(100 * cum_survival[age_reached == 13][1], 1), a15 = round(100 * cum_survival[age_reached == 15][1], 1),
               median_life = min(age_reached[cum_survival < 0.5]), last_age = max(age_reached), at_last = round(100 * cum_survival[which.max(age_reached)], 1), .by = c(src, series)) |> arrange(series, src) |> print()
cat("== HEV minus ICE by age reached 5..15 (points)\n")
b |> filter(series %in% c("HEV", "ICE"), age_reached %in% 5:15) |> select(src, series, age_reached, cum_survival) |> pivot_wider(names_from = series, values_from = cum_survival) |>
  mutate(d = round(100 * (HEV - ICE), 1)) |> select(src, age_reached, d) |> pivot_wider(names_from = age_reached, values_from = d) |> print()
cat("== ICE at age 12 and 13\n"); b |> filter(series == "ICE", age_reached %in% 12:13) |> transmute(src, age_reached, cum = round(100 * cum_survival, 1)) |> print()
p <- rd2("makemodel", "age2to8_survival_by_pair.csv"); cat("== age 2-8 by pair\n"); print(p, n = 30, width = 250)
# 100 largest gasoline nameplates
curve <- m |> filter(powertrain == "ICE")
top <- curve |> summarise(vy = sum(vehicle_years_at_risk), from = min(cum_from_age), .by = c(src, make, model)) |> slice_max(vy, n = 100, by = src)
st <- curve |> semi_join(top, by = join_by(src, make, model)) |>
  summarise(from = min(cum_from_age), a10 = if (any(age_reached == 10)) cum_survival[age_reached == 10] else NA_real_,
            median_life = if (any(cum_survival < 0.5)) min(age_reached[cum_survival < 0.5]) else NA_real_, max_age = max(age_reached), .by = c(src, make, model))
cat("== top-100 ICE: curves starting at age 1 with age 10\n")
st |> filter(from == 1, !is.na(a10)) |> summarise(n = n(), over100 = sum(a10 > 1), min = round(100 * min(a10), 1), max_le100 = round(100 * max(a10[a10 <= 1]), 1), median_le100 = round(100 * median(a10[a10 <= 1]), 1),
                                                   med_min = min(median_life, na.rm = TRUE), med_max = max(median_life, na.rm = TRUE), med_median = median(median_life, na.rm = TRUE), n_med = sum(!is.na(median_life)), .by = src) |> print()
cat("lowest and highest at age 10:\n")
st |> filter(from == 1, !is.na(a10)) |> mutate(a10 = round(100 * a10, 1)) |> arrange(src, a10) |> slice(c(1:6, (n() - 8):n()), .by = src) |> select(src, make, model, a10, median_life) |> print(n = 40)
named <- tribble(~make, ~model, ~powertrain, "TOYOTA","TACOMA","ICE", "CHEVROLET","SILVERADO 1500","ICE", "FORD","F-150","ICE", "KIA","FORTE","ICE", "HYUNDAI","ACCENT","ICE", "VOLKSWAGEN","JETTA","ICE", "NISSAN","VERSA","ICE",
                 "TESLA","MODEL S","BEV", "TOYOTA","PRIUS","PHEV", "NISSAN","LEAF","BEV", "FIAT","500","BEV", "FIAT","500E","BEV", "TOYOTA","PRIUS","HEV", "HONDA","CIVIC","ICE", "TOYOTA","CAMRY","ICE", "TOYOTA","AVALON","ICE",
                 "RAM","1500","ICE", "GMC","SIERRA 1500","ICE", "TOYOTA","TUNDRA","ICE", "TESLA","MODEL 3","BEV", "TESLA","MODEL Y","BEV", "FORD","MUSTANG MACH-E","BEV", "VOLKSWAGEN","ID.4","BEV")
cat("== named models\n")
m |> inner_join(named, by = join_by(make, model, powertrain)) |>
  summarise(a10 = round(100 * cum_survival[age_reached == 10][1], 1), median_life = if (any(cum_survival < 0.5)) min(age_reached[cum_survival < 0.5]) else NA_real_, max_age = max(age_reached), .by = c(src, make, model, powertrain)) |>
  pivot_wider(names_from = src, values_from = c(a10, median_life, max_age)) |> print(n = 40)
g <- rd2("makemodel", "generation_summary.csv")
cat("== generations\n")
g |> transmute(src, set = str_trunc(set, 30), gen = str_trunc(gen, 42), l5 = round(100 * left_at_5, 1), low = round(100 * lowest_annual, 1), age_low = age_of_lowest) |>
  pivot_wider(names_from = src, values_from = c(l5, low, age_low)) |> print(n = 40, width = 250)
s <- rd2("makemodel", "screening_summary.csv"); cat("== screening\n"); s |> transmute(src, status = str_trunc(status, 45), share = round(100 * share_of_vehicles, 2)) |> print(n = 20)
w <- rd2("ev", "state_net_flows_by_powertrain_window.csv"); cat("== EV window flows columns:", names(w), "\n")
print(w |> filter(statename %in% c("California", "New York", "New Jersey", "Utah", "Washington", "Texas", "Georgia", "Nevada", "Maryland", "Florida", "Arizona")) |> arrange(statename, src), n = 80, width = 250)
