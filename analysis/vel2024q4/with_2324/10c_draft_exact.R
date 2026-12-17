suppressPackageStartupMessages(library(tidyverse)); options(width = 250)
old <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/vel2024q4/outputs_without_2023_24_2026-12-08/makemodel"
new <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/docs/figures/makemodel"
rd2 <- \(f) bind_rows(old = read_csv(file.path(old, f), show_col_types = FALSE, guess_max = 1e5), new = read_csv(file.path(new, f), show_col_types = FALSE, guess_max = 1e5), .id = "src")
m <- rd2("mm_survival_all_models.csv")
chart <- tribble(~name, ~make, ~model, ~pt, ~old_c10,
 "Ford F-150","FORD","F-150","ICE",0.993, "Chevrolet Silverado 1500","CHEVROLET","SILVERADO 1500","ICE",0.942, "Toyota Tacoma","TOYOTA","TACOMA","ICE",0.923, "Toyota Prius plug-in","TOYOTA","PRIUS","PHEV",0.892,
 "Honda CR-V","HONDA","CR-V","ICE",0.889, "Ford Explorer","FORD","EXPLORER","ICE",0.87, "Honda Accord","HONDA","ACCORD","ICE",0.865, "Toyota RAV4","TOYOTA","RAV4","ICE",0.862, "Toyota Prius hybrid","TOYOTA","PRIUS","HEV",0.856,
 "Ford Escape","FORD","ESCAPE","ICE",0.847, "Honda Civic","HONDA","CIVIC","ICE",0.839, "Tesla Model S","TESLA","MODEL S","BEV",0.833, "Toyota Camry","TOYOTA","CAMRY","ICE",0.811, "Ford C-Max Energi","FORD","C-MAX","PHEV",0.802,
 "Chevrolet Volt","CHEVROLET","VOLT","PHEV",0.778, "Chevrolet Malibu","CHEVROLET","MALIBU","ICE",0.771, "Toyota Corolla","TOYOTA","COROLLA","ICE",0.766, "Nissan Altima","NISSAN","ALTIMA","ICE",0.759, "Ford Focus","FORD","FOCUS","ICE",0.759,
 "BMW i3","BMW","I3","BEV",0.748, "VW e-Golf","VOLKSWAGEN","E-GOLF","BEV",0.736, "Ford Fusion Energi","FORD","FUSION","PHEV",0.71, "Nissan Versa","NISSAN","VERSA","ICE",0.675, "VW Jetta","VOLKSWAGEN","JETTA","ICE",0.672,
 "Kia Forte","KIA","FORTE","ICE",0.671, "Fiat 500e","FIAT","500E","BEV",0.644, "Nissan Leaf","NISSAN","LEAF","BEV",0.641)
c10 <- m |> filter(age_reached == 10) |> select(src, make, model, pt = powertrain, cum_survival) |> pivot_wider(names_from = src, values_from = cum_survival)
ch <- chart |> left_join(c10, by = join_by(make, model, pt))
cat("chart rows matched to old values (max abs diff):", max(abs(ch$old - ch$old_c10), na.rm = TRUE), " unmatched:", sum(is.na(ch$old)), "\n")
ch |> filter(is.na(old) | abs(old - old_c10) > 0.0006) |> print()
ch |> transmute(name, pt, old = round(old, 4), new = round(new, 4)) |> print(n = 30)
write_csv(ch |> transmute(name, pt, c10 = round(new, 3)), "draft_chart2_rows.csv")
m |> filter(str_detect(model, "GOLF") & powertrain == "BEV" | make == "FIAT" & powertrain == "BEV") |> distinct(make, model, powertrain) |> print()
b <- rd2("benchmark_survival.csv")
cat("all vehicles and ICE at 10, exact:\n"); b |> filter(series %in% c("All vehicles", "ICE"), age_reached %in% c(5, 10)) |> select(src, series, age_reached, cum_survival) |> print()
write_csv(b |> filter(src == "new", series %in% c("BEV", "HEV", "ICE", "PHEV"), age_reached <= 25) |> transmute(pt = series, age = age_reached, cum = round(cum_survival, 4)), "draft_chart1_rows.csv")
cat("old chart1 check: ICE age 25 old =", b$cum_survival[b$src == "old" & b$series == "ICE" & b$age_reached == 25], " HEV 22 old =", b$cum_survival[b$src == "old" & b$series == "HEV" & b$age_reached == 22], "\n")
g <- rd2("generation_summary.csv"); g |> filter(src == "new") |> transmute(set = str_trunc(set, 26), gen = str_trunc(gen, 40), left5 = round(left_at_5, 4)) |> print(n = 30)
cat("Tacoma, Tundra, F-150, Sierra, Forte exact / tails:\n")
m |> filter(powertrain == "ICE", make == "TOYOTA" & model == "TACOMA" | make == "FORD" & model == "F-150" | make == "GMC" & model == "SIERRA 1500" | make == "KIA" & model == "FORTE", age_reached %in% c(10, 28, 29, 30, 31)) |>
  transmute(src, make, model, age_reached, cum = round(100 * cum_survival, 2)) |> pivot_wider(names_from = src, values_from = cum) |> print(n = 30)
# top-100 variants to reproduce "three curves above 100%"
curve <- m |> filter(powertrain == "ICE")
for (v in c("vy", "n10")) {
  top <- curve |> summarise(vy = sum(vehicle_years_at_risk), n10 = sum(vehicle_years_at_risk[age_reached == 10]), .by = c(src, make, model)) |> slice_max(.data[[v]], n = 100, by = src)
  st <- curve |> semi_join(top, by = join_by(src, make, model)) |> summarise(a10 = cum_survival[age_reached == 10][1], med = if (any(cum_survival < 0.5)) min(age_reached[cum_survival < 0.5]) else NA_real_, .by = c(src, make, model)) |> filter(!is.na(a10))
  cat("\nrank by", v, "\n"); st |> summarise(n = n(), over100 = sum(a10 > 1), min = round(100 * min(a10), 1), max = round(100 * max(a10[a10 <= 1]), 1), med10 = round(100 * median(a10[a10 <= 1]), 1),
                                              medmin = min(med, na.rm = TRUE), medmax = max(med, na.rm = TRUE), medmed = median(med, na.rm = TRUE), .by = src) |> print()
  st |> filter(a10 > 1 | med >= 27) |> arrange(src, desc(a10)) |> mutate(a10 = round(100 * a10, 1)) |> print(n = 20)
}
s <- rd2("screening_summary.csv"); s |> filter(str_detect(status, "pair dropped|^kept")) |> select(src, status, share_of_vehicles) |> print()
