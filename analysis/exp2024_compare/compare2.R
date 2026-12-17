suppressPackageStartupMessages(library(tidyverse))
d <- commandArgs(trailingOnly = TRUE)[1]
rd <- \(f) read_csv(file.path(d, f), show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e6)
fips <- tibble(state_fips = c(1,2,4,5,6,8,9,10,11,12,13,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39,40,41,42,44,45,46,47,48,49,50,51,53,54,55,56),
               state_name = c("Alabama","Alaska","Arizona","Arkansas","California","Colorado","Connecticut","Delaware","District of Columbia","Florida","Georgia","Hawaii","Idaho","Illinois","Indiana","Iowa","Kansas","Kentucky","Louisiana","Maine","Maryland","Massachusetts","Michigan","Minnesota","Mississippi","Missouri","Montana","Nebraska","Nevada","New Hampshire","New Jersey","New Mexico","New York","North Carolina","North Dakota","Ohio","Oklahoma","Oregon","Pennsylvania","Rhode Island","South Carolina","South Dakota","Tennessee","Texas","Utah","Vermont","Virginia","Washington","West Virginia","Wisconsin","Wyoming"))
vel <- bind_rows(rd("velocity_2024Q2_agg.csv"), rd("velocity_2024Q4_agg.csv")) |> inner_join(fips, by = join_by(state_fips)) |>
  mutate(source = "Velocity", cls = if_else(vehicle_type == "Car", "Car", "Light truck"))
del <- bind_rows(rd("viod_agg.csv"), rd("evd_2023Q4_agg.csv")) |>
  mutate(state_name = str_replace(state_name, "(District|Dist[.]) Of Columbia", "District of Columbia")) |>
  filter(state_name %in% fips$state_name) |>
  mutate(source = "delivered", cls = if_else(category == "Passenger Car", "Car", "Light truck"))
all <- bind_rows(vel |> select(source, snapshot, state_name, cls, model_year, vehicles),
                 del |> select(source, snapshot, state_name, cls, model_year, vehicles)) |>
  mutate(key = paste(source, snapshot))
write_csv(all |> summarise(vehicles = sum(vehicles), .by = c(source, snapshot, state_name, cls, model_year)), file.path(d, "all_sources_state_cls_my.csv"))

cat("== totals, 50 states + DC, by source and snapshot (millions) ==\n")
all |> summarise(v = sum(vehicles) / 1e6, .by = c(key, cls)) |> pivot_wider(names_from = cls, values_from = v) |>
  mutate(total = Car + `Light truck`, across(-key, \(x) round(x, 3))) |> arrange(key) |> print()

my <- all |> summarise(v = sum(vehicles), .by = c(key, model_year)) |> pivot_wider(names_from = key, values_from = v, values_fill = 0) |> arrange(desc(model_year))
cat("\n== national counts by model year (thousands), newest first ==\n")
my |> filter(model_year >= 2005 | model_year %in% c(0, 1990, 1995, 2000)) |> mutate(across(-model_year, \(x) round(x / 1e3))) |> print(n = 40, width = 250)

cat("\n== same-date ratio Velocity / delivered by model year ==\n")
my |> transmute(model_year, q2 = `Velocity 2024Q2` / `delivered 2024Q2`, q4 = `Velocity 2024Q4` / `delivered 2024Q4`) |>
  filter(model_year >= 1985) |> mutate(across(-model_year, \(x) round(x, 4))) |> print(n = 45)

band <- \(my) case_when(my >= 2024 ~ "MY 2024+", my >= 2019 ~ "MY 2019-23", my >= 2014 ~ "MY 2014-18", my >= 2009 ~ "MY 2009-13", my >= 2004 ~ "MY 2004-08", my >= 1994 ~ "MY 1994-2003", TRUE ~ "older/unknown")
bd <- all |> mutate(band = band(model_year)) |> summarise(v = sum(vehicles), .by = c(key, band)) |> pivot_wider(names_from = key, values_from = v)
cat("\n== by model-year band (millions) ==\n")
bd |> mutate(across(-band, \(x) round(x / 1e6, 3))) |> print(width = 250)
cat("\n== half-year and one-year change by band, % ==\n")
bd |> transmute(band,
   `delivered 23Q4->24Q2` = `delivered 2024Q2` / `delivered 2023Q4` - 1,
   `delivered 24Q2->24Q4` = `delivered 2024Q4` / `delivered 2024Q2` - 1,
   `Velocity 24Q2->24Q4` = `Velocity 2024Q4` / `Velocity 2024Q2` - 1,
   `delivered 23Q4->24Q4` = `delivered 2024Q4` / `delivered 2023Q4` - 1,
   `23Q4 -> Velocity 24Q4` = `Velocity 2024Q4` / `delivered 2023Q4` - 1,
   `delivered 24Q4->25Q4` = `delivered 2025Q4` / `delivered 2024Q4` - 1,
   `Velocity 24Q4 -> 25Q4` = `delivered 2025Q4` / `Velocity 2024Q4` - 1) |>
  mutate(across(-band, \(x) round(100 * x, 2))) |> print(width = 250)

cat("\n== same-date state totals: Velocity / delivered - 1, % (largest gaps) ==\n")
stt <- all |> summarise(v = sum(vehicles), .by = c(key, state_name)) |> pivot_wider(names_from = key, values_from = v) |>
  transmute(state_name, q2_pct = 100 * (`Velocity 2024Q2` / `delivered 2024Q2` - 1), q4_pct = 100 * (`Velocity 2024Q4` / `delivered 2024Q4` - 1),
            q4_diff = `Velocity 2024Q4` - `delivered 2024Q4`)
stt |> arrange(desc(abs(q4_pct))) |> mutate(across(c(q2_pct, q4_pct), \(x) round(x, 2))) |> print(n = 15)
cat("quantiles of q4_pct:\n"); print(round(quantile(stt$q4_pct, c(0, .1, .5, .9, 1)), 2))
cat("quantiles of q2_pct:\n"); print(round(quantile(stt$q2_pct, c(0, .1, .5, .9, 1)), 2))
