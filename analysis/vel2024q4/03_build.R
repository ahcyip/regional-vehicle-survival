# Replacement year-end 2024 stock file from the Velocity 2024Q4 extract.
#   Velocity gives counts by state x vehicle type x size class x fuel x model year x owner (no make/model).
#   The pipeline's class is make/model based. The delivered files carry both the Experian segment/body
#   style (which reproduce the Velocity type/size) and make/model, so they give the share of each
#   pipeline class inside every Velocity cell. Shares are taken from the delivered "2024Q4" file.
#   Test: the same shares applied to the Velocity 2024Q2 extract, against the delivered 2024Q2 file.
# Usage: Rscript 03_build.R <crosstab_dir> [write]
suppressPackageStartupMessages(library(tidyverse))
options(width = 250)
args <- commandArgs(trailingOnly = TRUE)
X <- args[1]; do_write <- length(args) > 1 && args[2] == "write"
W <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/vel2024q4"
V <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/exp2024_compare"
I <- "c:/users/ayip/OneDrive - NREL (1)/from eagle/experian/"
rd <- \(f) read_csv(f, show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 2e6)
fips <- tibble(state_fips = c(1,2,4,5,6,8,9,10,11,12,13,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39,40,41,42,44,45,46,47,48,49,50,51,53,54,55,56),
               state_name = c("Alabama","Alaska","Arizona","Arkansas","California","Colorado","Connecticut","Delaware","District of Columbia","Florida","Georgia","Hawaii","Idaho","Illinois","Indiana","Iowa","Kansas","Kentucky","Louisiana","Maine","Maryland","Massachusetts","Michigan","Minnesota","Mississippi","Missouri","Montana","Nebraska","Nevada","New Hampshire","New Jersey","New Mexico","New York","North Carolina","North Dakota","Ohio","Oklahoma","Oregon","Pennsylvania","Rhode Island","South Carolina","South Dakota","Tennessee","Texas","Utah","Vermont","Virginia","Washington","West Virginia","Wisconsin","Wyoming"))

## ---- common categories -------------------------------------------------------------------------
vel_f5 <- function(f) case_when(
  f %in% c("Electric with Gas Generator", "Plug-in Gas/Electric Hybrid", "Plug-In Hybrid") ~ "PHEV",
  f %in% c("Electric~Gasoline Hybrid", "Gasoline Hybrid", "Gasoline Hybrid~Gasoline", "Gasoline Hybrid~Hybrid", "Gas/Electric Hybrid",
           "Gasoline Hybrid~Unleaded Gas", "CNG~Gasoline Hybrid~Unleaded Gas", "Diesel~Gasoline Hybrid", "Hybrid") ~ "HEV",
  f %in% c("Hydrogen Fuel Cell", "Electric~Hydrogen", "Hydrogen") ~ "FCEV",
  f == "Electric" | str_detect(coalesce(f, ""), "kw Electric~Electric$") ~ "BEV", .default = "ICE")
del_f5 <- function(f) case_when(f == "Electric Plug In/Gas" ~ "PHEV", f == "Gas/Electric Hybrid" ~ "HEV", f == "Hydrogen Fuel Cell" ~ "FCEV",
                                f == "Electric" ~ "BEV", .default = "ICE")
# delivered segment + body style -> Velocity vehicle type | size class
seg_to_v <- function(seg, body, category, gvw) {
  seg <- coalesce(seg, ""); body <- coalesce(body, ""); car <- str_detect(seg, "^(Car|Sport Car)"); wagon <- car & str_detect(body, "Wagon")
  type <- case_when(wagon ~ "CUV/SUV/Wagon", car ~ "Car", str_detect(seg, "^(CUV|SUV)") ~ "CUV/SUV/Wagon",
                    str_detect(seg, "^Pickup") ~ "Truck", str_detect(seg, "^Van") ~ "Van",
                    # segment "Other": cars stay cars; light trucks under 6,000 lb are what Velocity lists as vans of unspecified size
                    seg == "Other" & category == "Passenger Car" ~ "Car", seg == "Other" & category == "Light Truck" & gvw == "0" ~ "Van",
                    TRUE ~ "Unspecified")
  size <- case_when(str_detect(seg, "^Sport Car") ~ "Sport", str_detect(seg, "Large|Fullsize") ~ "Full",
                    str_detect(seg, "Midsize|Mini") ~ "Mid-Size", str_detect(seg, "Subcompact|Compact|Micro") ~ "Small", TRUE ~ "Unspecified")
  paste(type, size, sep = " | ")
}
prep_del <- function(file) rd(file) |>
  mutate(state_name = str_replace(state_name, "(District|Dist[.]) Of Columbia", "District of Columbia")) |>
  filter(state_name %in% fips$state_name) |>
  mutate(v = seg_to_v(segmentation, body_style, category, as.character(gvw_class)), f5 = del_f5(fuel_type_group),
         own = if_else(coalesce(ind_org_type, "") == "I" & coalesce(fleet_type, "") == "R", "indivnonflt", "orgorflt"),
         yip = coalesce(yip, "(none)"), my = model_year)
prep_vel <- function(file) rd(file) |> inner_join(fips, by = join_by(state_fips)) |>
  mutate(v = paste(vehicle_type, size_class, sep = " | "), f5 = vel_f5(fuel_type),
         own = if_else(io == "I" & fleet == "R", "indivnonflt", "orgorflt"), my = model_year) |>
  summarise(n = sum(vehicles), .by = c(state_name, v, my, f5, own))
sep <- prep_del(file.path(X, "crosstab_state_2024Q4.csv"))
q2  <- prep_del(file.path(X, "crosstab_state_2024Q2.csv"))
vq2 <- prep_vel(file.path(V, "velocity_2024Q2_agg.csv"))
vq4 <- prep_vel(file.path(V, "velocity_2024Q4_agg.csv"))
cat("totals (millions): delivered Q2", sum(q2$vehicles) / 1e6, " Velocity Q2", sum(vq2$n) / 1e6, " delivered 'Q4'", sum(sep$vehicles) / 1e6, " Velocity Q4", sum(vq4$n) / 1e6, "\n")

## ---- 1. does segment + body style reproduce the Velocity cells? (2024Q2, same snapshot) ---------
cat("\n== body styles inside car segments, delivered Q2 (millions)\n")
q2 |> filter(str_detect(coalesce(segmentation, ""), "^(Car|Sport Car)")) |> summarise(m = round(sum(vehicles) / 1e6, 3), .by = body_style) |> arrange(desc(m)) |> print(n = 20)
cmp <- full_join(vq2 |> summarise(vel = sum(n), .by = v), q2 |> summarise(del = sum(vehicles), .by = v), by = join_by(v)) |>
  mutate(across(c(vel, del), \(x) coalesce(x, 0)), diff_k = round((vel - del) / 1e3, 1), pct = round(100 * (vel / del - 1), 3)) |> arrange(v)
cat("\n== 2024Q2 national: Velocity cell vs delivered mapped by segment + body style\n"); print(cmp, n = 30)
cell <- c("state_name", "v", "my", "f5", "own")
k <- full_join(vq2 |> rename(vel = n), q2 |> summarise(del = sum(vehicles), .by = all_of(cell)), by = cell) |>
  mutate(across(c(vel, del), \(x) coalesce(x, 0)))
cat("\n== 2024Q2 at state x cell x model year x fuel x owner: share of vehicles in cells where the two differ by more than\n")
k |> summarise(cells = n(), veh_m = sum(vel) / 1e6, abs_diff_k = sum(abs(vel - del)) / 1e3,
               `>0.5%` = sum(vel[abs(vel - del) > 0.005 * pmax(vel, del)]) / sum(vel),
               `>2%` = sum(vel[abs(vel - del) > 0.02 * pmax(vel, del)]) / sum(vel)) |> print()
cat("largest absolute gaps by Velocity cell and state:\n")
k |> summarise(vel = sum(vel), del = sum(del), .by = c(state_name, v)) |> mutate(diff = vel - del, pct = round(100 * (vel / del - 1), 2)) |>
  arrange(desc(abs(diff))) |> head(12) |> print()

cls3 <- \(y) case_when(y %in% c("Compact", "Midsize") ~ "Car", y == "SUV" ~ "SUV", y == "Pickup" ~ "Pickup", TRUE ~ "not used")
ageb <- \(my) cut(2024 - my, c(-Inf, 1, 8, 15, 20, 30, Inf), labels = c("0-1", "2-8", "9-15", "16-20", "21-30", "31+"))

## ---- 2. shares of pipeline class inside each Velocity cell, with fallbacks ----------------------
levels_by <- list(cell, c("state_name", "v", "my", "f5"), c("v", "my", "f5", "own"), c("v", "my", "f5"), c("v", "my"), c("v", "f5"), "v", character())
allocate <- function(vel, src) {
  # vel: Velocity counts by cell; src: delivered counts by cell x yip. Returns counts by cell x yip.
  src <- src |> mutate(type = str_remove(v, " [|] .*$"))
  todo <- vel |> filter(n > 0) |> mutate(id = row_number()); parts <- list()
  for (i in seq_along(levels_by)) {
    by <- levels_by[[i]]
    sh <- src |> summarise(w = sum(vehicles), .by = all_of(c(by, "yip"))) |> filter(w > 0) |> mutate(share = w / sum(w), .by = all_of(by)) |> select(-w)
    hit <- if (length(by)) inner_join(todo, sh, by = by, relationship = "many-to-many") else cross_join(todo, sh)
    parts[[i]] <- hit |> mutate(level = i)
    todo <- todo |> filter(!id %in% hit$id)
    if (!nrow(todo)) break
  }
  out <- bind_rows(parts) |> mutate(est = n * share)
  stopifnot(abs(sum(out$est) - sum(vel$n)) < 1)
  out
}

## ---- 3. test on 2024Q2: shares from the delivered 'Q4' file applied to Velocity Q2 --------------
# Definition calibration at June, where both sources describe the same vehicles: delivered class count divided by
# the count obtained by splitting the Velocity June cells with the delivered June shares. It is 1 where segment and
# body style reproduce the Velocity cell exactly; it departs from 1 for (a) vehicles Velocity places in a state
# that the delivered files leave without one (Kentucky +0.6%), (b) old station wagons with no body style in the
# delivered file, which Velocity lists under CUV/SUV/Wagon. Applied to the December estimate.
truth <- q2 |> summarise(truth = sum(vehicles), .by = c(state_name, yip, my, f5, own))
e0 <- allocate(vq2, q2) |> summarise(est0 = sum(est), .by = c(state_name, yip, my)) |>
  full_join(truth |> summarise(truth = sum(truth), .by = c(state_name, yip, my)), by = join_by(state_name, yip, my)) |>
  mutate(across(c(est0, truth), \(x) coalesce(x, 0))) |>
  mutate(nat = sum(truth) / sum(est0), nat_n = sum(truth), .by = c(yip, my)) |>
  mutate(calib = case_when(truth >= 200 & est0 > 0 ~ truth / est0, nat_n >= 200 & is.finite(nat) ~ nat, .default = 1), calib = pmin(pmax(calib, 0.5), 2))
cat("
== definition calibration (June): vehicle-weighted distribution by class
")
e0 |> mutate(cls = cls3(yip)) |> summarise(mean = weighted.mean(calib, truth), p01 = quantile(calib, .01), p50 = median(calib), p99 = quantile(calib, .99),
                                          share_outside_1pct = sum(truth[abs(calib - 1) > 0.01]) / sum(truth), .by = cls) |> mutate(across(where(is.double), \(x) round(x, 4))) |> print()
cat("largest departures (cells of 5,000+ vehicles):
")
e0 |> filter(truth >= 5000) |> arrange(desc(abs(calib - 1))) |> head(8) |> select(state_name, yip, my, truth, calib) |> print()
calibrate <- function(d) d |> left_join(e0 |> select(state_name, yip, my, calib), by = join_by(state_name, yip, my)) |>
  left_join(e0 |> distinct(yip, my, nat, nat_n), by = join_by(yip, my)) |>
  mutate(est = est * coalesce(calib, if_else(coalesce(nat_n, 0) >= 200 & is.finite(nat), pmin(pmax(nat, 0.5), 2), 1), 1)) |> select(-calib, -nat, -nat_n)
est_q2 <- allocate(vq2, sep) |> calibrate()
cat("\n== test: fallback level used (share of vehicles)\n"); est_q2 |> summarise(share = round(sum(est) / sum(est_q2$est), 5), .by = level) |> arrange(level) |> print()
t1 <- est_q2 |> summarise(est = sum(est), .by = c(state_name, yip, my, f5, own)) |> full_join(truth, by = join_by(state_name, yip, my, f5, own)) |>
  mutate(across(c(est, truth), \(x) coalesce(x, 0)), cls = cls3(yip), age = ageb(my))
# vehicle type alone (the mapping of experian_from_velocity.qmd), for comparison
simple <- vq2 |> mutate(cls = case_when(str_detect(v, "^Car|^Unspecified") ~ "Car", str_detect(v, "^(CUV|Van)") ~ "SUV", str_detect(v, "^Truck") ~ "Pickup")) |>
  summarise(simple = sum(n), .by = c(state_name, cls, my))
cat("\n== test, national by class and age band: estimate vs delivered Q2 (thousands; % error)\n")
t1 |> summarise(est = sum(est), truth = sum(truth), .by = c(cls, age)) |>
  left_join(simple |> mutate(age = ageb(my)) |> summarise(simple = sum(simple), .by = c(cls, age)), by = join_by(cls, age)) |>
  transmute(cls, age, truth_k = round(truth / 1e3), err_pct = round(100 * (est / truth - 1), 3), type_only_err_pct = round(100 * (simple / truth - 1), 2)) |>
  arrange(cls, age) |> print(n = 30)
cat("\n== test, by state x class x single model year (ages 2-30), error in % of the count: distribution\n")
t1 |> filter(cls != "not used", my >= 1994, my <= 2022) |> summarise(est = sum(est), truth = sum(truth), .by = c(state_name, cls, my)) |> filter(truth >= 500) |>
  mutate(e = 100 * (est / truth - 1)) |>
  summarise(cells = n(), mean = mean(e), sd = sd(e), p05 = quantile(e, .05), p50 = median(e), p95 = quantile(e, .95), max_abs = max(abs(e)), .by = cls) |>
  mutate(across(where(is.double), \(x) round(x, 3))) |> print()
cat("\n== test, by powertrain (national, ages 2-8), % error\n")
t1 |> filter(cls != "not used", my >= 2016, my <= 2022) |> summarise(est = sum(est), truth = sum(truth), .by = c(cls, f5)) |>
  mutate(err_pct = round(100 * (est / truth - 1), 2), truth = round(truth)) |> select(-est) |> pivot_wider(names_from = cls, values_from = c(truth, err_pct)) |> print()
cat("\n== test, state x class totals ages 2-8: largest errors (%)\n")
t1 |> filter(cls != "not used", my >= 2016, my <= 2022) |> summarise(est = sum(est), truth = sum(truth), .by = c(state_name, cls)) |>
  mutate(e = round(100 * (est / truth - 1), 3)) |> arrange(desc(abs(e))) |> head(10) |> print()

## ---- 4. December 2024 estimate -------------------------------------------------------------------
est_q4 <- allocate(vq4, sep) |> calibrate()
cat("\n== December estimate: fallback level used (share of vehicles)\n"); est_q4 |> summarise(share = round(sum(est) / sum(est_q4$est), 5), .by = level) |> arrange(level) |> print()
dec <- est_q4 |> summarise(dec = sum(est), .by = c(state_name, yip, my, f5, own))
sepc <- sep |> summarise(sep = sum(vehicles), .by = c(state_name, yip, my, f5, own))
g <- full_join(dec, sepc, by = join_by(state_name, yip, my, f5, own)) |> mutate(across(c(dec, sep), \(x) coalesce(x, 0)))
saveRDS(g, file.path(W, "dec2024_est_state_cells.rds"))
cat("\n== national: delivered 'Q4' vs December estimate by class (millions)\n")
g |> summarise(sep = sum(sep) / 1e6, dec = sum(dec) / 1e6, .by = yip) |> mutate(chg_pct = round(100 * (dec / sep - 1), 2), across(c(sep, dec), \(x) round(x, 3))) |> print()
cat("\n== change from delivered 'Q4' to December estimate by class and age band (%)\n")
g |> mutate(cls = cls3(yip), age = ageb(my)) |> filter(cls != "not used") |> summarise(sep = sum(sep), dec = sum(dec), .by = c(cls, age)) |>
  mutate(chg = round(100 * (dec / sep - 1), 2)) |> select(-sep, -dec) |> pivot_wider(names_from = cls, values_from = chg) |> arrange(age) |> print()

## ---- 5. write the replacement file: scale the rows of the existing 2024 file ---------------------
if (do_write) {
  x <- read_csv(paste0(I, "exp_2024_stock_interim.csv"), show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 5e5, col_types = cols(Region = "c"))
  cols <- names(x)
  x <- x |> mutate(st = if_else(state_name %in% c("Dist. Of Columbia", "District Of Columbia"), "District of Columbia", state_name),
                   f5 = case_when(str_detect(tempo_fuel_type_with_range, "^PHEV") ~ "PHEV", str_detect(tempo_fuel_type_with_range, "^BEV") ~ "BEV",
                                  str_detect(tempo_fuel_type_with_range, "^HEV") ~ "HEV", tempo_fuel_type_with_range == "FCEV" ~ "FCEV", .default = "ICE"),
                   yip = coalesce(yip_tempo_class, "(none)"))
  fac <- g |> filter(sep > 0) |> transmute(st = state_name, yip, vehicle_model_year = my, f5, regtype = own, factor = dec / sep)
  y <- x |> left_join(fac, by = join_by(st, yip, vehicle_model_year, f5, regtype))
  cat("\nrows of the 2024 file without a factor:", sum(is.na(y$factor)), "vehicles", sum(y$stock[is.na(y$factor)], na.rm = TRUE), "(left unchanged)\n")
  y <- y |> mutate(stock = stock * coalesce(factor, 1))
  # cells present in December but absent from the delivered file: one state-level row each
  add <- g |> filter(sep == 0, dec > 0) |>
    transmute(state_name, county_name = "(not allocated)", Region = NA_character_, regtype = own, yip_tempo_class = na_if(yip, "(none)"), vehicle_model_year = my,
              tempo_fuel_type_with_range = c(ICE = "ICEV_Gasoline", HEV = "HEV_Gasoline", PHEV = "PHEV_25", BEV = "BEV_200", FCEV = "FCEV")[f5], stock = dec,
              Tech = case_when(f5 == "PHEV" ~ "PHEV", f5 == "BEV" ~ "BEV", f5 == "FCEV" ~ "FCEV", .default = "ICEV_Gasoline"),
              Tech2 = case_when(f5 %in% c("PHEV", "FCEV") ~ "PHEV", f5 == "BEV" ~ "BEV", .default = "ICEV"), Tech3 = if_else(f5 %in% c("PHEV", "BEV", "FCEV"), "ZEV", "CONV"))
  cat("cells added:", nrow(add), "vehicles", round(sum(add$stock)), "\n")
  out <- bind_rows(y |> select(all_of(cols)), add |> select(all_of(cols))) |> filter(stock > 0)
  write_csv(out, paste0(I, "exp_2024_stock_interim_velocity.csv"))
  cat("written:", paste0(I, "exp_2024_stock_interim_velocity.csv"), "rows", nrow(out), "stock", sum(out$stock), " (existing file:", sum(x$stock, na.rm = TRUE), ")\n")
}
