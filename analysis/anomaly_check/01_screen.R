# Screen of state x class x year-pair survival and state totals, on the original and the
# repaired pipeline outputs. Writes CSVs to analysis/anomaly_check/.
#
# Usage (from repo root): Rscript "analysis/anomaly_check/01_screen.R"

suppressPackageStartupMessages(library(tidyverse))

out_dir <- "analysis/anomaly_check"
scratch <- "C:/Users/ayip/AppData/Local/Temp/claude/8ef86cb7ded986c2/6ac933b5-4e1c-401d-923b-24c03eb17887/scratchpad"
dirs <- c(original = file.path(scratch, "baseline_before_county_fix/data"), repaired = "data")

bands <- tibble(lo = c(2, 9, 16), hi = c(8, 15, 25), band = c("02-08", "09-15", "16-25"))

read_state <- function(d, fleetsep = FALSE) {
  f <- if (fleetsep) "pipeline_state_survival_fleetsep_14to25.csv" else "pipeline_state_survival_14to25.csv"
  read_csv(file.path(d, f), show_col_types = FALSE) |>
    filter(!is.na(VehicleClass), !is.na(Age1), !is.na(regtype)) |>
    mutate(year = as.integer(str_sub(as.character(year_pair), 1, 4)),
           state_name = str_replace(state_name, "District Of Columbia", "District of Columbia"))
}

state <- imap(dirs, function(d, nm) read_state(d) |> mutate(data = nm)) |> list_rbind()
state_fs <- imap(dirs, function(d, nm) read_state(d, TRUE) |> mutate(data = nm)) |> list_rbind()
both <- bind_rows(state, state_fs)

# ---- A. pooled survival by age band, state vs national, with a robust screen -----------------
band_surv <- both |>
  inner_join(bands, by = join_by(between(Age1, lo, hi))) |>
  filter(!is.na(CY1), !is.na(CY2)) |>
  summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(data, regtype, VehicleClass, band, year, state_name))
all_class <- band_surv |>
  summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(data, regtype, band, year, state_name)) |>
  mutate(VehicleClass = "LDV")
band_surv <- bind_rows(band_surv, all_class) |>
  mutate(surv = CY2 / CY1)
nat <- band_surv |>
  summarise(nat_surv = sum(CY2) / sum(CY1), .by = c(data, regtype, VehicleClass, band, year))
screen <- band_surv |>
  left_join(nat, by = join_by(data, regtype, VehicleClass, band, year)) |>
  mutate(diff = surv - nat_surv) |>
  mutate(med = median(diff), mad = mad(diff), .by = c(data, regtype, VehicleClass, band, state_name)) |>
  mutate(dev = diff - med, z = dev / pmax(mad, 0.002),
         flag = abs(z) > 3.5 & abs(dev) >= 0.03)
write_csv(screen, file.path(out_dir, "screen_band_survival.csv"))

# ---- B. state totals by file year (all model years), growth vs national ----------------------
tot_y1 <- both |>
  filter(!is.na(CY1)) |>
  summarise(n = sum(CY1), .by = c(data, regtype, VehicleClass, state_name, year))
tot_2025 <- both |>
  filter(year == 2024, !is.na(CY2)) |>
  summarise(n = sum(CY2), .by = c(data, regtype, VehicleClass, state_name)) |>
  mutate(year = 2025L)
totals <- bind_rows(tot_y1, tot_2025)
totals <- bind_rows(totals,
                    totals |> summarise(n = sum(n), .by = c(data, regtype, state_name, year)) |>
                      mutate(VehicleClass = "LDV")) |>
  arrange(data, regtype, VehicleClass, state_name, year) |>
  mutate(growth = n / lag(n) - 1, .by = c(data, regtype, VehicleClass, state_name))
nat_tot <- totals |>
  summarise(n_nat = sum(n), .by = c(data, regtype, VehicleClass, year)) |>
  arrange(data, regtype, VehicleClass, year) |>
  mutate(nat_growth = n_nat / lag(n_nat) - 1, .by = c(data, regtype, VehicleClass))
totals <- totals |>
  left_join(nat_tot, by = join_by(data, regtype, VehicleClass, year)) |>
  mutate(rel_growth = growth - nat_growth) |>
  mutate(med = median(rel_growth, na.rm = TRUE), mad = mad(rel_growth, na.rm = TRUE),
         .by = c(data, regtype, VehicleClass, state_name)) |>
  mutate(z = (rel_growth - med) / pmax(mad, 0.002),
         flag = abs(z) > 3.5 & abs(rel_growth - med) >= 0.03)
write_csv(totals, file.path(out_dir, "state_totals_by_year.csv"))

# ---- C. net import rates (national-survival weights), original vs repaired -------------------
ni <- imap(dirs, function(d, nm) {
  read_csv(file.path(d, "net_imports_long.csv"), show_col_types = FALSE) |>
    filter(method == "old") |>
    transmute(data = nm, VehicleClass, statename, year, rate = value)
}) |>
  list_rbind() |>
  mutate(med = median(rate, na.rm = TRUE), mad = mad(rate, na.rm = TRUE), .by = c(data, VehicleClass, statename)) |>
  mutate(dev = rate - med, z = dev / pmax(mad, 0.002), flag = abs(z) > 3.5 & abs(dev) >= 0.03)
write_csv(ni, file.path(out_dir, "net_import_rates_screen.csv"))

# ---- printed summaries --------------------------------------------------------------------------
cat("\n== flagged net import rates, repaired (and same cell in original)\n")
ni |>
  select(data, VehicleClass, statename, year, rate, med, flag) |>
  pivot_wider(names_from = data, values_from = c(rate, med, flag)) |>
  filter(flag_repaired | flag_original) |>
  arrange(statename, year, VehicleClass) |>
  mutate(across(starts_with(c("rate", "med")), function(x) round(100 * x, 1))) |>
  print(n = 200, width = 200)

cat("\n== flagged state totals (LDV, all owners): year-on-year growth relative to national\n")
totals |>
  filter(regtype == "ALL_OWNERS", VehicleClass == "LDV", !is.na(growth)) |>
  select(data, state_name, year, growth, rel_growth, flag) |>
  pivot_wider(names_from = data, values_from = c(growth, rel_growth, flag)) |>
  filter(flag_repaired | flag_original) |>
  arrange(state_name, year) |>
  mutate(across(starts_with(c("growth", "rel")), function(x) round(100 * x, 1))) |>
  print(n = 200, width = 200)

cat("\n== flagged band survival, repaired, all owners, LDV\n")
screen |>
  filter(data == "repaired", regtype == "ALL_OWNERS", VehicleClass == "LDV", flag) |>
  transmute(state_name, year, band, surv = round(surv, 3), nat = round(nat_surv, 3),
            usual_gap = round(med, 3), dev = round(dev, 3)) |>
  arrange(state_name, year, band) |>
  print(n = 300, width = 200)
