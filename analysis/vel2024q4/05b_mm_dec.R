# Estimated December 2024 national make/model snapshot.
#   June (delivered 2024Q2) and the delivered "2024Q4" file give counts by make x model x model year x fuel.
#   Velocity 2024Q4 gives December totals by vehicle type x size x model year x fuel only.
#   Each make/model cell continues its own change relative to its Velocity cell (theta = 1 for model years
#   up to 2022, 0.25 for newer ones: values chosen from the tests in 05a_mm_validate.R) and the cells are
#   then scaled to the Velocity December total of their Velocity cell.
suppressPackageStartupMessages(library(tidyverse)); options(width = 230)
W <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/vel2024q4"
V <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/exp2024_compare"
P <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/viod/mm_panel"
rd <- \(f) read_csv(f, show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 2e6)
vel_f5 <- function(f) case_when(
  f %in% c("Electric with Gas Generator", "Plug-in Gas/Electric Hybrid", "Plug-In Hybrid") ~ "PHEV",
  f %in% c("Electric~Gasoline Hybrid", "Gasoline Hybrid", "Gasoline Hybrid~Gasoline", "Gasoline Hybrid~Hybrid", "Gas/Electric Hybrid",
           "Gasoline Hybrid~Unleaded Gas", "CNG~Gasoline Hybrid~Unleaded Gas", "Diesel~Gasoline Hybrid", "Hybrid") ~ "HEV",
  f %in% c("Hydrogen Fuel Cell", "Electric~Hydrogen", "Hydrogen") ~ "FCEV",
  f == "Electric" | str_detect(coalesce(f, ""), "kw Electric~Electric$") ~ "BEV", .default = "ICE")
del_f5 <- function(f) case_when(f == "Electric Plug In/Gas" ~ "PHEV", f == "Gas/Electric Hybrid" ~ "HEV", f == "Hydrogen Fuel Cell" ~ "FCEV", f == "Electric" ~ "BEV", .default = "ICE")
seg_to_v <- function(seg, body) {
  seg <- coalesce(seg, ""); body <- coalesce(body, ""); car <- str_detect(seg, "^(Car|Sport Car)"); wagon <- car & str_detect(body, "Wagon")
  type <- case_when(wagon ~ "CUV/SUV/Wagon", car ~ "Car", str_detect(seg, "^(CUV|SUV)") ~ "CUV/SUV/Wagon", str_detect(seg, "^Pickup") ~ "Truck", str_detect(seg, "^Van") ~ "Van", TRUE ~ "Unspecified")
  size <- case_when(str_detect(seg, "^Sport Car") ~ "Sport", str_detect(seg, "Large|Fullsize") ~ "Full", str_detect(seg, "Midsize|Mini") ~ "Mid-Size",
                    str_detect(seg, "Subcompact|Compact|Micro") ~ "Small", TRUE ~ "Unspecified")
  paste(type, size, sep = " | ")
}
mm <- map(c(jun = "2024Q2", sep = "2024Q4", y25 = "2025Q4"), \(s) rd(file.path(W, "crosstab", paste0("crosstab_mm_", s, ".csv"))) |>
  mutate(v = seg_to_v(segmentation, body_style), f5 = del_f5(fuel_type_group), my = model_year, yip = coalesce(yip, "(none)"),
         make = str_to_upper(make), model = str_to_upper(model)) |>
  summarise(n = sum(vehicles), .by = c(make, model, yip, v, f5, fuel_type_group, my))) |> list_rbind(names_to = "k") |>
  pivot_wider(names_from = k, values_from = n, values_fill = 0)
vel <- map(c(vq2 = "velocity_2024Q2_agg.csv", vq4 = "velocity_2024Q4_agg.csv"), \(f) rd(file.path(V, f)) |> filter(state_fips <= 56) |>
  mutate(v = paste(vehicle_type, size_class, sep = " | "), f5 = vel_f5(fuel_type), my = model_year) |> summarise(n = sum(vehicles), .by = c(v, my, f5))) |>
  list_rbind(names_to = "k") |> pivot_wider(names_from = k, values_from = n, values_fill = 0)
cells <- mm |> summarise(jun = sum(jun), sep = sum(sep), .by = c(v, my, f5)) |> full_join(vel, by = join_by(v, my, f5)) |>
  mutate(across(c(jun, sep, vq2, vq4), \(x) coalesce(x, 0)),
         calib = if_else(vq2 >= 200 & jun > 0, jun / vq2, 1),          # June definition calibration (same snapshot in both sources)
         dec = vq4 * calib)
cat("totals (millions): June delivered", sum(cells$jun) / 1e6, " June Velocity", sum(cells$vq2) / 1e6, " delivered 'Q4'", sum(cells$sep) / 1e6,
    " Velocity Q4", sum(cells$vq4) / 1e6, " December target", sum(cells$dec) / 1e6, "\n")

ageb <- \(my) cut(2024 - my, c(-Inf, -1, 0, 1, 5, 10, 15, 20, 30, Inf), labels = c("MY2025+", "MY2024", "1", "2-5", "6-10", "11-15", "16-20", "21-30", "31+"))
cat("\n== How June, the delivered 'Q4' file and December differ, by Velocity vehicle type and age (millions; share of the June-December change already in the delivered file)\n")
cells |> mutate(type = str_remove(v, " [|] .*$"), age = ageb(my)) |> filter(type != "Unspecified", !is.na(age)) |>
  summarise(jun = sum(jun), sep = sum(sep), dec = sum(dec), .by = c(type, age)) |>
  mutate(jun_to_sep_pct = round(100 * (sep / jun - 1), 2), sep_to_dec_pct = round(100 * (dec / sep - 1), 2), share_by_delivered = round((sep - jun) / (dec - jun), 2),
         across(c(jun, sep, dec), \(x) round(x / 1e6, 3))) |> arrange(type, age) |> print(n = 40)
cat("\n== same by powertrain, ages 2-15\n")
cells |> filter(my >= 2009, my <= 2022) |> summarise(jun = sum(jun), sep = sum(sep), dec = sum(dec), .by = f5) |>
  mutate(jun_to_sep_pct = round(100 * (sep / jun - 1), 2), sep_to_dec_pct = round(100 * (dec / sep - 1), 2), share_by_delivered = round((sep - jun) / (dec - jun), 2)) |> print()

kk <- 50
est <- mm |> left_join(cells |> select(v, my, f5, cjun = jun, csep = sep, dec), by = join_by(v, my, f5)) |>
  mutate(theta = if_else(my <= 2022, 1, 0.25), r = (sep + kk) / (jun + kk), rbar = (csep + kk) / (cjun + kk), raw = sep * (r / rbar)^theta) |>
  mutate(tot = sum(raw), .by = c(v, my, f5)) |>
  mutate(dec_est = if_else(tot > 0, raw * dec / tot, 0), dec_margin_only = if_else(csep > 0, sep * dec / csep, 0)) |> select(-tot)
cat("\nDecember total allocated to make/model cells:", sum(est$dec_est) / 1e6, " not allocated (no make/model in the cell):",
    (sum(cells$dec) - sum(est$dec_est)) / 1e3, "thousand\n")
write_csv(est |> select(make, model, class = yip, velocity_cell = v, powertrain = f5, fuel_type_group, model_year = my, june = jun, delivered_q4 = sep, dec_est, dec_margin_only, y2025q4 = y25),
          file.path(W, "mm_dec2024_estimate.csv"))

cat("\n== consistency with the state-level file: class totals by age band, make/model estimate vs state file (%)\n")
g <- readRDS(file.path(W, "dec2024_est_state_cells.rds")) |> mutate(age = ageb(my)) |> summarise(state_file = sum(dec), .by = c(yip, age))
est |> mutate(age = ageb(my)) |> summarise(mm = sum(dec_est), .by = c(yip, age)) |> inner_join(g, by = join_by(yip, age)) |>
  filter(yip %in% c("Compact", "Midsize", "SUV", "Pickup"), !is.na(age)) |> mutate(diff_pct = round(100 * (mm / state_file - 1), 2)) |>
  select(yip, age, diff_pct) |> pivot_wider(names_from = yip, values_from = diff_pct) |> arrange(age) |> print()

cat("\n== 2024/25 one-year loss (%) by model, ages 5-15 at the first snapshot: delivered file, margin-only estimate, full estimate\n")
ex <- tribble(~make, ~model, "TOYOTA", "CAMRY", "HONDA", "CIVIC", "FORD", "F-150", "TOYOTA", "RAV4", "HONDA", "CR-V", "NISSAN", "ALTIMA", "CHEVROLET", "SILVERADO 1500",
              "TOYOTA", "PRIUS", "NISSAN", "LEAF", "TESLA", "MODEL S", "CHEVROLET", "VOLT", "JEEP", "WRANGLER", "DODGE", "GRAND CARAVAN")
est |> inner_join(ex, by = join_by(make, model)) |> filter(my >= 2009, my <= 2019) |>
  summarise(across(c(jun, sep, dec_margin_only, dec_est, y25), sum), .by = c(make, model)) |>
  transmute(make, model, veh_k = round(sep / 1e3), loss_delivered = round(100 * (1 - y25 / sep), 2), loss_margin_only = round(100 * (1 - y25 / dec_margin_only), 2),
            loss_full = round(100 * (1 - y25 / dec_est), 2), jun_to_sep_pct = round(100 * (sep / jun - 1), 2), sep_to_dec_pct = round(100 * (dec_est / sep - 1), 2)) |> print(n = 20)
cat("\n== model-year cohorts (5,000+ vehicles, model years 1995-2022) that grow from the 2024 snapshot to 2025Q4\n")
est |> summarise(across(c(sep, dec_est, y25), sum), .by = c(make, model, my)) |> filter(sep >= 5000, my >= 1995, my <= 2022) |>
  summarise(cohorts = n(), grow_with_delivered = sum(y25 > sep), grow_with_estimate = sum(y25 > dec_est), grow_over_1pct_delivered = sum(y25 > 1.01 * sep), grow_over_1pct_estimate = sum(y25 > 1.01 * dec_est)) |> print()

# panel-format snapshot: scale the panel's delivered 2024Q4 rows
panel <- rd(file.path(P, "national_mm_panel.csv")) |> filter(snapshot == "2024Q4")
fac <- est |> summarise(sep = sum(sep), dec = sum(dec_est), .by = c(make, model, my, fuel_type_group)) |> filter(sep > 0) |> mutate(factor = dec / sep)
fb <- est |> summarise(fb = sum(dec_est) / sum(sep), .by = my)
out <- panel |> mutate(mk = str_to_upper(make_raw), md = str_to_upper(model_raw)) |>
  left_join(fac |> select(mk = make, md = model, model_year = my, fuel_type_group, factor), by = join_by(mk, md, model_year, fuel_type_group)) |>
  left_join(fb, by = join_by(model_year == my))
cat("\npanel rows without a make/model factor:", sum(is.na(out$factor)), "vehicles", sum(out$vehicles[is.na(out$factor)]), "(given the model-year average change)\n")
out <- out |> mutate(vehicles = vehicles * coalesce(factor, fb, 1), snapshot = "2024Q4v") |> select(all_of(names(panel)))
write_csv(out, file.path(P, "national_mm_panel_2024Q4_velocity_est.csv"))
cat("panel-format snapshot written: delivered", sum(panel$vehicles), " estimate", sum(out$vehicles), "\n")
