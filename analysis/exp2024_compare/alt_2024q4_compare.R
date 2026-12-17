# Compare the alternative 2024Q4 file (VIO only, received 2026-12-07) with the delivered VIO+D 2024Q4 file, the delivered 2024Q2 file
# and the Velocity 2024Q2 / 2024Q4 extracts. Run from the repo root after alt_2024q4_agg.R:
#   Rscript "analysis/exp2024_compare/alt_2024q4_compare.R" > "analysis/exp2024_compare/alt_2024q4_compare.log"
suppressPackageStartupMessages(library(tidyverse))
options(width = 220, pillar.sigfig = 6)
d <- "analysis/exp2024_compare"
rd <- \(f) read_csv(file.path(d, f), show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e6)
fips <- tibble(state_fips = c(1,2,4,5,6,8,9,10,11,12,13,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39,40,41,42,44,45,46,47,48,49,50,51,53,54,55,56),
               state_name = c("Alabama","Alaska","Arizona","Arkansas","California","Colorado","Connecticut","Delaware","District of Columbia","Florida","Georgia","Hawaii","Idaho","Illinois","Indiana","Iowa","Kansas","Kentucky","Louisiana","Maine","Maryland","Massachusetts","Michigan","Minnesota","Mississippi","Missouri","Montana","Nebraska","Nevada","New Hampshire","New Jersey","New Mexico","New York","North Carolina","North Dakota","Ohio","Oklahoma","Oregon","Pennsylvania","Rhode Island","South Carolina","South Dakota","Tennessee","Texas","Utah","Vermont","Virginia","Washington","West Virginia","Wisconsin","Wyoming"))
keys <- c("state_name", "category", "segmentation", "gvw_class", "fuel_type_group", "model_year", "ind_org_type", "fleet_type")
fix_state <- \(x) str_replace(x, "^(District Of Columbia|Dist\\. Of Columbia)$", "District of Columbia")
alt <- rd("evd_2024Q4alt_agg.csv") |> mutate(state_name = fix_state(state_name), gvw_class = as.character(gvw_class))
viod <- rd("viod_agg.csv") |> mutate(state_name = fix_state(state_name), gvw_class = as.character(gvw_class))
vel <- bind_rows(rd("velocity_2024Q2_agg.csv"), rd("velocity_2024Q4_agg.csv")) |> left_join(fips, by = join_by(state_fips))
del4 <- viod |> filter(snapshot == "2024Q4"); del2 <- viod |> filter(snapshot == "2024Q2")

cat("== 1. totals (all rows; and 50 states + DC)\n")
tot <- \(x, nm) tibble(source = nm, all_rows = sum(x$vehicles), states_dc = sum(x$vehicles[x$state_name %in% fips$state_name]))
bind_rows(tot(del2, "delivered VIO+D 2024Q2"), tot(del4, "delivered VIO+D 2024Q4"), tot(alt, "alternative 2024Q4 (VIO only)"),
          tot(vel |> filter(snapshot == "2024Q2"), "Velocity 2024Q2"), tot(vel |> filter(snapshot == "2024Q4"), "Velocity 2024Q4"),
          tot(viod |> filter(snapshot == "2025Q4"), "delivered VIO+D 2025Q4")) |> print()
cat("\nalternative file, state names outside the 50 states + DC:\n")
alt |> filter(!state_name %in% fips$state_name) |> summarise(vehicles = sum(vehicles), .by = state_name) |> arrange(desc(vehicles)) |> print(n = 20)
cat("delivered 2024Q4, same:\n")
del4 |> filter(!state_name %in% fips$state_name) |> summarise(vehicles = sum(vehicles), .by = state_name) |> arrange(desc(vehicles)) |> print(n = 20)

cat("\n== 2. cell-by-cell: alternative vs delivered 2024Q4 (state x category x segment x GVW x fuel group x model year x owner x fleet)\n")
j <- full_join(alt |> summarise(alt = sum(vehicles), .by = all_of(keys)), del4 |> summarise(del = sum(vehicles), .by = all_of(keys)), by = keys) |>
  mutate(across(c(alt, del), \(x) replace_na(x, 0)), diff = alt - del)
j |> summarise(cells = n(), identical = sum(diff == 0), only_alt = sum(del == 0), only_delivered = sum(alt == 0), sum_alt = sum(alt), sum_del = sum(del),
               net_diff = sum(diff), abs_diff = sum(abs(diff)), abs_diff_pct = round(100 * sum(abs(diff)) / sum(del), 4)) |> print()
cat("largest cell differences:\n")
j |> slice_max(abs(diff), n = 12) |> print(width = 220)
for (k in keys) {
  cat("\n-- difference by", k, "(largest 8 by absolute difference)\n")
  j |> summarise(alt = sum(alt), del = sum(del), .by = all_of(k)) |> mutate(diff = alt - del, pct = round(100 * diff / del, 3)) |>
    slice_max(abs(diff), n = 8) |> print()
}

cat("\n== 3. by model year: delivered 2024Q2, delivered 2024Q4, alternative 2024Q4, Velocity 2024Q2 and 2024Q4 (50 states + DC, thousands)\n")
st <- fips$state_name
my <- bind_rows(del2 |> mutate(src = "del_Q2"), del4 |> mutate(src = "del_Q4"), alt |> mutate(src = "alt_Q4"),
                vel |> filter(snapshot == "2024Q2") |> mutate(src = "vel_Q2"), vel |> filter(snapshot == "2024Q4") |> mutate(src = "vel_Q4")) |>
  filter(state_name %in% st) |> mutate(my = pmax(model_year, 2004)) |> summarise(v = sum(vehicles) / 1e3, .by = c(src, my)) |>
  pivot_wider(names_from = src, values_from = v) |> arrange(desc(my)) |>
  mutate(alt_minus_del = alt_Q4 - del_Q4, share_del = (del_Q4 - del_Q2) / (vel_Q4 - vel_Q2), share_alt = (alt_Q4 - del_Q2) / (vel_Q4 - vel_Q2),
         across(-my, \(x) round(x, 2)))
my |> mutate(my = if_else(my == 2004, "<=2004", as.character(my))) |> print(n = 30)

cat("\n== 4. share of the June-to-December change (Velocity) found in each 'Q4' file, by age group\n")
grp <- \(x) case_when(x >= 2024 ~ "MY2024+", x >= 2019 ~ "MY2019-23", x >= 2014 ~ "MY2014-18", x >= 1995 ~ "MY1995-2013", TRUE ~ "older")
all <- bind_rows(del2 |> mutate(src = "del_Q2"), del4 |> mutate(src = "del_Q4"), alt |> mutate(src = "alt_Q4"),
                 vel |> filter(snapshot == "2024Q2") |> mutate(src = "vel_Q2"), vel |> filter(snapshot == "2024Q4") |> mutate(src = "vel_Q4")) |>
  filter(state_name %in% st) |> mutate(g = grp(model_year))
all |> summarise(v = sum(vehicles), .by = c(src, g)) |> pivot_wider(names_from = src, values_from = v) |>
  transmute(g, vel_change_k = round((vel_Q4 - vel_Q2) / 1e3), del_change_k = round((del_Q4 - del_Q2) / 1e3), alt_change_k = round((alt_Q4 - del_Q2) / 1e3),
            share_delivered = round((del_Q4 - del_Q2) / (vel_Q4 - vel_Q2), 3), share_alternative = round((alt_Q4 - del_Q2) / (vel_Q4 - vel_Q2), 3)) |> print()
cat("\nby state, model years 1995-2013: share of the Velocity change found\n")
sf <- all |> filter(g == "MY1995-2013") |> summarise(v = sum(vehicles), .by = c(src, state_name)) |> pivot_wider(names_from = src, values_from = v) |>
  transmute(state_name, share_delivered = (del_Q4 - del_Q2) / (vel_Q4 - vel_Q2), share_alternative = (alt_Q4 - del_Q2) / (vel_Q4 - vel_Q2),
            alt_vs_del_pct = 100 * (alt_Q4 / del_Q4 - 1), alt_vs_vel_pct = 100 * (alt_Q4 / vel_Q4 - 1))
sf |> summarise(across(-state_name, list(p10 = \(x) quantile(x, .1, na.rm = TRUE), median = \(x) median(x, na.rm = TRUE), p90 = \(x) quantile(x, .9, na.rm = TRUE)))) |> mutate(across(everything(), \(x) round(x, 3))) |>
  pivot_longer(everything()) |> print(n = 20)

cat("\n== 5. state totals: alternative vs delivered 2024Q4 and vs Velocity 2024Q4 (%), largest differences\n")
stt <- all |> summarise(v = sum(vehicles), .by = c(src, state_name)) |> pivot_wider(names_from = src, values_from = v) |>
  transmute(state_name, del_Q4, alt_Q4, vel_Q4, alt_vs_del_pct = round(100 * (alt_Q4 / del_Q4 - 1), 3), alt_vs_vel_pct = round(100 * (alt_Q4 / vel_Q4 - 1), 3),
            del_vs_vel_pct = round(100 * (del_Q4 / vel_Q4 - 1), 3))
stt |> slice_max(abs(alt_vs_del_pct), n = 10) |> print()
cat("Mississippi, South Dakota, Rhode Island, Kentucky:\n")
stt |> filter(state_name %in% c("Mississippi", "South Dakota", "Rhode Island", "Kentucky")) |> print()
cat("distribution over states of alt vs delivered (%):\n"); print(round(quantile(stt$alt_vs_del_pct, c(0, .1, .5, .9, 1)), 3))

cat("\n== 6. national make x model x model year: alternative vs delivered 2024Q4 (make/model panel)\n")
mm_alt <- rd("evd_2024Q4alt_mm_national.csv") |> mutate(make = str_to_upper(make), model = str_to_upper(model)) |>
  summarise(alt = sum(vehicles), .by = c(make, model, model_year))
pan <- read_csv("analysis/viod/mm_panel/national_mm_panel.csv", show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e6)
cat("panel snapshots:", paste(sort(unique(pan$snapshot)), collapse = " "), "\n")
mm_del <- pan |> filter(snapshot == "2024Q4") |> mutate(make = str_to_upper(make_raw), model = str_to_upper(model_raw)) |>
  summarise(del = sum(vehicles), .by = c(make, model, model_year))
mm <- full_join(mm_alt, mm_del, by = c("make", "model", "model_year")) |> mutate(across(c(alt, del), \(x) replace_na(x, 0)), diff = alt - del)
mm |> summarise(cells = n(), identical = sum(diff == 0), only_alt = sum(del == 0), only_del = sum(alt == 0), sum_alt = sum(alt), sum_del = sum(del),
                abs_diff = sum(abs(diff)), abs_diff_pct = round(100 * sum(abs(diff)) / sum(del), 4)) |> print()
cat("largest differences by make/model (all model years):\n")
mm |> summarise(alt = sum(alt), del = sum(del), .by = c(make, model)) |> mutate(diff = alt - del, pct = round(100 * diff / pmax(del, 1), 2)) |>
  slice_max(abs(diff), n = 15) |> print()

cat("\n== 7. alternative file vs Velocity 2024Q4, cell by cell (state x model year x owner x fleet)\n")
k2 <- c("state_name", "model_year", "ind_org_type", "fleet_type")
av <- full_join(alt |> summarise(alt = sum(vehicles), .by = all_of(k2)),
                vel |> filter(snapshot == "2024Q4", !is.na(state_name)) |> rename(ind_org_type = io, fleet_type = fleet) |> summarise(vel = sum(vehicles), .by = all_of(k2)), by = k2) |>
  mutate(across(c(alt, vel), \(x) replace_na(x, 0)), diff = alt - vel)
av |> summarise(cells = n(), identical = sum(diff == 0), sum_alt = sum(alt), sum_vel = sum(vel), net = sum(diff), abs_diff = sum(abs(diff))) |> print()
cat("where they differ, by state:\n"); av |> summarise(alt = sum(alt), vel = sum(vel), diff = sum(diff), abs_diff = sum(abs(diff)), .by = state_name) |> filter(abs_diff > 0) |> arrange(desc(abs_diff)) |> print(n = 12)
cat("where they differ, by model year:\n"); av |> summarise(diff = sum(diff), abs_diff = sum(abs(diff)), .by = model_year) |> filter(abs_diff > 0) |> arrange(desc(abs_diff)) |> print(n = 12)
cat("by owner and fleet flag:\n"); av |> summarise(alt = sum(alt), vel = sum(vel), diff = sum(diff), .by = c(ind_org_type, fleet_type)) |> print()
cat("county totals, alternative file vs Velocity 2024Q4 (counties in the file, share identical):\n")
ct <- rd("evd_2024Q4alt_county_totals.csv"); cat("counties in the alternative file:", nrow(ct), " vehicles:", sum(ct$vehicles), " Velocity county rows:", nrow(rd("velocity_2024Q4_county_totals.csv")), "\n")

cat("\n== 8. pipeline class (make/model lookup + overrides) on the alternative file vs our Velocity-based December estimate\n")
dict <- read_csv("analysis/rename_fix/segment_make_model_full_dictionary_2026.csv", show_col_types = FALSE) |>
  filter(!is.na(IHS2018MAKE), !is.na(IHS2018MODEL)) |> distinct(IHS2018MAKE, IHS2018MODEL, .keep_all = TRUE) |>
  rename(make_u = IHS2018MAKE, model_u = IHS2018MODEL, yip = YipTEMPOClass)
ovr <- read_csv("data/raw/class_name_overrides.csv", show_col_types = FALSE) |> filter(!is.na(model_year_from) | !is.na(model_year_to)) |>
  transmute(make_u = make_raw, model_u = model_raw, cls_ovr = class, my_from = coalesce(model_year_from, 0), my_to = coalesce(model_year_to, 9999))
smm <- rd("evd_2024Q4alt_state_mm.csv") |> mutate(state_name = fix_state(state_name), make_u = str_to_upper(make), model_u = str_to_upper(model)) |>
  left_join(dict, by = c("make_u", "model_u")) |> left_join(ovr, by = c("make_u", "model_u")) |>
  mutate(yip = if_else(!is.na(cls_ovr) & model_year >= my_from & model_year <= my_to, cls_ovr, yip), yip = replace_na(yip, "(none)"))
cat("vehicles with no class in the lookup:", sum(smm$vehicles[smm$yip == "(none)"]), "\n")
smm |> filter(yip == "(none)") |> summarise(vehicles = sum(vehicles), .by = c(make, model)) |> slice_max(vehicles, n = 8) |> print()
est <- readRDS("analysis/vel2024q4/dec2024_est_state_cells.rds") |> mutate(state_name = fix_state(state_name), yip = replace_na(yip, "(none)")) |>
  summarise(est = sum(dec), sep = sum(sep), .by = c(state_name, yip, my))
cmp <- full_join(smm |> rename(my = model_year) |> summarise(alt = sum(vehicles), .by = c(state_name, yip, my)), est, by = c("state_name", "yip", "my")) |>
  mutate(across(c(alt, est, sep), \(x) replace_na(x, 0)), cls = case_when(yip %in% c("Compact", "Midsize") ~ "Car", yip %in% c("SUV", "Pickup") ~ yip, TRUE ~ "not used"),
         age = 2024 - my, band = cut(age, c(-Inf, 1, 8, 15, 20, 30, Inf), labels = c("0-1", "2-8", "9-15", "16-20", "21-30", "31+")))
cat("national by class: actual December (alternative file), our Velocity-based estimate, delivered 'Q4' (thousands; % error against the alternative file)\n")
cmp |> summarise(across(c(alt, est, sep), \(x) round(sum(x) / 1e3)), .by = yip) |> mutate(est_err_pct = round(100 * (est / alt - 1), 3), delivered_err_pct = round(100 * (sep / alt - 1), 3)) |> arrange(desc(alt)) |> print()
cat("national by class and age band:\n")
cmp |> summarise(across(c(alt, est, sep), sum), .by = c(cls, band)) |> arrange(cls, band) |>
  mutate(est_err_pct = round(100 * (est / alt - 1), 3), delivered_err_pct = round(100 * (sep / alt - 1), 3), across(c(alt, est, sep), \(x) round(x / 1e3))) |> print(n = 30)
cat("state x class x single model year (ages 2-30, cells of 500+ vehicles): error of the estimate and of the delivered file, % of the count\n")
cmp |> filter(age >= 2, age <= 30, cls != "not used") |> summarise(across(c(alt, est, sep), sum), .by = c(state_name, cls, my)) |> filter(alt >= 500) |>
  mutate(e = 100 * (est / alt - 1), d = 100 * (sep / alt - 1)) |>
  summarise(n = n(), est_mean = mean(e), est_sd = sd(e), est_p01 = quantile(e, .01), est_p99 = quantile(e, .99), del_mean = mean(d), del_sd = sd(d), .by = cls) |>
  mutate(across(where(is.double), \(x) round(x, 3))) |> print()
cat("state x class totals, ages 2-8: largest errors of the estimate (%)\n")
s28 <- cmp |> filter(age >= 2, age <= 8, cls != "not used") |> summarise(across(c(alt, est, sep), sum), .by = c(state_name, cls)) |>
  mutate(est_err_pct = round(100 * (est / alt - 1), 3), delivered_err_pct = round(100 * (sep / alt - 1), 3))
s28 |> slice_max(abs(est_err_pct), n = 12) |> print()
cat("distribution over the 153 state x class totals (ages 2-8), estimate error %:\n"); print(round(quantile(s28$est_err_pct, c(0, .05, .25, .5, .75, .95, 1)), 3))
cat("state totals, all classes and ages: estimate vs alternative (%), largest\n")
cmp |> summarise(across(c(alt, est), sum), .by = state_name) |> mutate(pct = round(100 * (est / alt - 1), 3)) |> slice_max(abs(pct), n = 8) |> print()

cat("\n== 9. make x model x model year x fuel: our estimated December snapshot vs the alternative file (national)\n")
me <- read_csv("analysis/vel2024q4/mm_dec2024_estimate.csv", show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e6)
ma <- rd("evd_2024Q4alt_mm_national.csv") |> mutate(make = str_to_upper(make), model = str_to_upper(model)) |> summarise(alt = sum(vehicles), .by = c(make, model, model_year, fuel_type_group))
mj <- full_join(me |> summarise(across(c(june, delivered_q4, dec_est, dec_margin_only), sum), .by = c(make, model, model_year, fuel_type_group)), ma,
                by = c("make", "model", "model_year", "fuel_type_group")) |> mutate(across(c(june, delivered_q4, dec_est, dec_margin_only, alt), \(x) replace_na(x, 0)))
cat("cells:", nrow(mj), " in both:", sum(mj$alt > 0 & mj$dec_est > 0), " vehicles only in the alternative file:", sum(mj$alt[mj$dec_est == 0]), " only in the estimate:", round(sum(mj$dec_est[mj$alt == 0])), "\n")
cat("fuel groups in each:\n"); print(sort(unique(ma$fuel_type_group))); print(sort(unique(me$fuel_type_group)))
mj |> mutate(grp = case_when(model_year >= 2024 ~ "MY2024+", model_year >= 2023 ~ "MY2023", model_year >= 1995 ~ "MY1995-2022", TRUE ~ "older")) |>
  filter(alt > 0 | dec_est > 0) |>
  summarise(alt_k = round(sum(alt) / 1e3), est_abs_err_pct = round(100 * sum(abs(dec_est - alt)) / sum(alt), 3), margin_only_abs_err_pct = round(100 * sum(abs(dec_margin_only - alt)) / sum(alt), 3),
            delivered_abs_err_pct = round(100 * sum(abs(delivered_q4 - alt)) / sum(alt), 3), june_abs_err_pct = round(100 * sum(abs(june - alt)) / sum(alt), 3), .by = grp) |> print()
cat("largest make/model errors of the estimate (all model years to 2022):\n")
mj |> filter(model_year <= 2022) |> summarise(across(c(alt, dec_est, delivered_q4), sum), .by = c(make, model)) |> mutate(err = round(dec_est - alt), err_pct = round(100 * (dec_est / pmax(alt, 1) - 1), 2)) |>
  slice_max(abs(err), n = 12) |> print()
cat("DONE\n")

