# Does "dictionary + renamed-model list applied by name" (the class rule of velocity_2024q4_6_interim_from_alt_file.R)
# give the same class counts as the delivered interim files (dictionary at build time, renamed-model list applied
# afterwards as a repair within state x county x owner x model year x fuel)? Test on the delivered 2023Q4, 2024Q4 and
# 2025Q4 snapshots, where the national make/model panel and the interim file describe the same vehicles.
# Run from the repo root.
suppressPackageStartupMessages(library(tidyverse)); options(width = 220)
P <- "analysis/viod/mm_panel"; T <- "c:/users/ayip/documents/github/tempo-data/preprocessing/ldv-experian"
I <- "C:/Users/ayip/OneDrive - NREL (1)/from eagle/experian/"
rd <- \(f, ...) read_csv(f, show_col_types = FALSE, guess_max = 2e6, ...)
panel <- rd(file.path(P, "national_mm_panel.csv"),
            col_types = cols(snapshot = "c", snap_time = "d", make = "c", model = "c", make_raw = "c", model_raw = "c", model_year = "i",
                             fuel_type_group = "c", fuel_type = "c", powertrain = "c", powertrain_fixed = "c", vehicles = "d")) |>
  filter(snapshot %in% c("2023Q4", "2024Q4", "2025Q4"))
dict <- rd(file.path(T, "segment_make_model_full_dictionary_2026.csv")) |> filter(!is.na(IHS2018MODEL))
over <- rd("data/raw/class_name_overrides.csv") |>
  transmute(make_u = make_raw, model_u = model_raw, to = class, my_from = coalesce(model_year_from, -Inf), my_to = coalesce(model_year_to, Inf))
cls3 <- \(x) case_when(x %in% c("Compact", "Midsize") ~ "Car", x %in% c("SUV", "Pickup") ~ x, .default = "other")
ageg <- \(a) case_when(a < 2 ~ "a: under 2", a <= 8 ~ "b: 2-8", a <= 20 ~ "c: 9-20", .default = "d: over 20")
by_name <- panel |> mutate(year = as.integer(str_sub(snapshot, 1, 4)), make_u = str_to_upper(make_raw), model_u = str_to_upper(model_raw)) |>
  left_join(dict, by = join_by(make_u == IHS2018MAKE, model_u == IHS2018MODEL)) |>
  left_join(over, by = join_by(make_u, model_u, model_year >= my_from, model_year <= my_to)) |>
  mutate(class = coalesce(to, YipTEMPOClass)) |> filter(model_year >= 1967)
doubled <- tribble(~county_name, ~Region, "Baltimore", "24510", "Baltimore City", "24005", "Saint Louis", "29510", "Saint Louis City", "29189",
                   "Bedford", "51515", "Fairfax", "51600", "Fairfax City", "51059", "Franklin", "51620", "Franklin City", "51067",
                   "Richmond", "51760", "Richmond City", "51159", "Roanoke", "51770", "Roanoke City", "51161")
interim <- map(c(`2023` = 2023, `2024` = 2024, `2025` = 2025), \(y) rd(paste0(I, "exp_", y, "_stock_interim.csv"), col_types = cols(Region = "c")) |>
                 anti_join(doubled, by = join_by(county_name, Region)) |> filter(!is.na(state_name), !str_detect(state_name, "rows[)]")) |>
                 summarise(interim = sum(stock), .by = c(yip_tempo_class, vehicle_model_year))) |> list_rbind(names_to = "year") |> mutate(year = as.integer(year))
cmp <- full_join(by_name |> summarise(by_name = sum(vehicles), .by = c(year, class, model_year)),
                 interim, by = join_by(year, class == yip_tempo_class, model_year == vehicle_model_year)) |>
  mutate(across(c(by_name, interim), \(x) coalesce(x, 0)), cls = cls3(class), g = ageg(year - model_year))
cat("== totals (the panel includes vehicles in unassigned counties, the interim files do not)\n")
cmp |> summarise(by_name = sum(by_name), interim = sum(interim), pct = round(100 * (sum(by_name) / sum(interim) - 1), 3), .by = year) |> print()
cat("\n== by detailed class: by-name rule against the interim file (%)\n")
cmp |> summarise(by_name = sum(by_name), interim = sum(interim), .by = c(year, class)) |> mutate(pct = round(100 * (by_name / interim - 1), 3)) |>
  select(year, class, pct) |> pivot_wider(names_from = year, values_from = pct) |> arrange(class) |> print()
cat("\n== by class and age group (%)\n")
cmp |> summarise(by_name = sum(by_name), interim = sum(interim), .by = c(year, cls, g)) |> mutate(pct = round(100 * (by_name / interim - 1), 3)) |>
  select(year, cls, g, pct) |> pivot_wider(names_from = year, values_from = pct) |> arrange(cls, g) |> print(n = 20)
cat("\n== class x model year cells of 20,000+ vehicles: by-name rule against the interim file (%)\n")
cmp |> filter(cls != "other") |> summarise(by_name = sum(by_name), interim = sum(interim), .by = c(year, cls, model_year)) |> filter(interim >= 20000) |>
  mutate(pct = 100 * (by_name / interim - 1)) |>
  summarise(cells = n(), median = round(median(pct), 3), p05 = round(quantile(pct, .05), 3), p95 = round(quantile(pct, .95), 3), min = round(min(pct), 2), max = round(max(pct), 2), .by = c(year, cls)) |>
  arrange(cls, year) |> print()
cat("\n   largest\n")
cmp |> filter(cls != "other") |> summarise(by_name = sum(by_name), interim = sum(interim), .by = c(year, cls, model_year)) |> filter(interim >= 20000) |>
  mutate(pct = round(100 * (by_name / interim - 1), 2)) |> arrange(desc(abs(pct))) |> head(12) |> print()
cat("DONE\n")
