# Numbers quoted on the data-update decks, for three versions of the data. Run from the repo root:
#   Rscript "analysis/rename_fix/deck_numbers.R" <set_original> <set_repaired_delivered> <set_repaired_velocity> <data_orig> <data_rep_del> <data_rep_vel>
# <set_*> are figure-set folders (written by make_deck_survival_figs.py), <data_*> pipeline output folders.
suppressPackageStartupMessages(library(tidyverse)); options(width = 250, pillar.sigfig = 4)
a <- commandArgs(trailingOnly = TRUE)
sets <- c(orig = a[1], rep = a[2], vel = a[3]); dirs <- c(orig = a[4], rep = a[5], vel = a[6])
rd <- function(f, where = sets) imap(where, \(d, nm) read_csv(file.path(d, f), show_col_types = FALSE) |> mutate(set = nm)) |> list_rbind() |> mutate(set = factor(set, levels = names(where)))
wide <- function(d, v) d |> pivot_wider(names_from = set, values_from = {{ v }})

cat("\n== slide_numbers (2015-2019 averages)\n"); rd("slide_numbers.csv") |> rename(measure = 1) |> mutate(value = round(value, 2)) |> wide(value) |> print()

cy <- rd("cum_by_yearpair.csv")
age_at <- function(age, cum, p) { i <- which(cum < p)[1]; if (is.na(i)) NA_real_ else age[i - 1] + (cum[i - 1] - p) / (cum[i - 1] - cum[i]) }
cat("\n== age at 50% by year-pair, all LDV\n")
cy |> filter(stratum == "All") |> arrange(set, year_pair, age) |> summarise(age50 = round(age_at(age, cum, 0.5), 1), .by = c(set, year_pair)) |> wide(age50) |> print(n = 12)
cat("\n== age at 50% by year-pair and type\n")
cy |> filter(stratum != "All") |> arrange(set, stratum, year_pair, age) |> summarise(age50 = round(age_at(age, cum, 0.5), 1), .by = c(set, stratum, year_pair)) |> wide(age50) |> print(n = 40)
cat("\n== share left at age 20, 30, 40 by year-pair\n")
cy |> filter(stratum == "All", age %in% c(20, 30, 40)) |> mutate(cum = round(100 * cum, 1)) |> select(set, year_pair, age, cum) |> wide(cum) |> arrange(age, year_pair) |> print(n = 40)

an <- rd("national_annual_rates_all_ldv.csv")
cat("\n== loss rate ages 16-22 (%), and 9-15, 23-35\n")
for (r in list(c(9, 15), c(16, 22), c(23, 35))) {
  cat("ages", r[1], "-", r[2], "\n")
  an |> filter(Age1 >= r[1], Age1 <= r[2]) |> summarise(loss = round(100 * (1 - sum(CY2) / sum(CY1)), 2), .by = c(set, year_pair)) |> wide(loss) |> print(n = 12)
}
cat("\n== national annual rate: mean by year-pair at ages 22-41; range over pairs at ages 22-41, 31-50, 1-8\n")
an |> filter(Age1 >= 22, Age1 <= 41) |> summarise(m = round(mean(s), 3), .by = c(set, year_pair)) |> wide(m) |> print(n = 12)
for (r in list(c(1, 8), c(22, 41), c(31, 50))) an |> filter(Age1 >= r[1], Age1 <= r[2]) |>
  summarise(ages = paste(r, collapse = "-"), lo = round(min(s), 3), hi = round(max(s), 3), lo_at = paste(year_pair[which.min(s)], Age1[which.min(s)]), hi_at = paste(year_pair[which.max(s)], Age1[which.max(s)]), .by = set) |> print()

st <- rd("cum_surv_by_state.csv") |> mutate(yp = paste0(str_sub(year_pair, 1, 4), "/", str_sub(year_pair, 7, 8)))
chg <- function(from, to, age = 25) st |> filter(Age1 == age, set %in% c(from, to)) |> select(set, yp, state_name, cum_survival) |> wide(cum_survival) |>
  mutate(d = .data[[to]] - .data[[from]]) |> summarise(states_over_5pt = sum(abs(d) > 0.05, na.rm = TRUE), median_pt = round(100 * median(d, na.rm = TRUE), 1), .by = yp)
cat("\n== state cumulative at age 25: change original -> repaired (delivered 2024)\n"); print(chg("orig", "rep"), n = 12)
cat("\n== state cumulative at age 25: change repaired (delivered) -> repaired (Velocity)\n"); print(chg("rep", "vel"), n = 12)
cat("\n== selected state values\n")
st |> filter((state_name %in% c("Missouri", "Virginia", "Maryland") & yp == "2022/23" & Age1 == 10) |
             (state_name %in% c("Mississippi", "South Dakota") & yp %in% c("2023/24", "2024/25") & Age1 == 15)) |>
  mutate(v = round(cum_survival, 2)) |> select(set, state_name, yp, Age1, v) |> wide(v) |> arrange(yp, state_name) |> print()

cat("\n== additions (million, three classes) by year-pair\n")
nat <- rd("pipeline_national_survival_14to25.csv", dirs) |> filter(!is.na(VehicleClass)) |>
  mutate(yp = paste0(str_sub(year_pair, 1, 4), "/", str_sub(year_pair, 7, 8)), CY1 = coalesce(CY1, 0), CY2 = coalesce(CY2, 0))
nat |> filter(Age1 <= 0) |> summarise(m = round(sum(CY2 - CY1) / 1e6, 2), .by = c(set, yp)) |> wide(m) |> print(n = 12)

cat("\n== net-import rates (production method): change by window between versions\n")
sm <- rd("net_imports_summary.csv", dirs) |> filter(method == "old") |> select(set, year_set, VehicleClass, statename, Average) |> wide(Average)
sm |> summarise(n = n(), mean_abs_rep_vs_orig = round(100 * mean(abs(rep - orig), na.rm = TRUE), 3), max_rep_vs_orig = round(100 * max(abs(rep - orig), na.rm = TRUE), 2),
                sign_flips_rep_vs_orig = sum(sign(rep) != sign(orig), na.rm = TRUE),
                mean_abs_vel_vs_rep = round(100 * mean(abs(vel - rep), na.rm = TRUE), 3), max_vel_vs_rep = round(100 * max(abs(vel - rep), na.rm = TRUE), 2),
                sign_flips_vel_vs_rep = sum(sign(vel) != sign(rep), na.rm = TRUE), .by = year_set) |> print()
cat("largest moves, window yrs_no2324, Velocity vs delivered:\n")
sm |> filter(year_set == "yrs_no2324") |> mutate(d = round(100 * (vel - rep), 2)) |> slice_max(abs(d), n = 5) |> print()
ni <- rd("net_imports_long.csv", dirs) |> filter(method == "old") |> mutate(yp = paste0(year, "/", (year + 1) %% 100))
cat("\n== net-import rate by year: sd across state x type (points)\n")
ni |> summarise(sd = round(100 * sd(value, na.rm = TRUE), 2), .by = c(set, yp)) |> wide(sd) |> print(n = 12)
cat("\n== net-import rate by year: values moving by more than 0.1 point, and largest move\n")
ni |> select(set, yp, VehicleClass, statename, value) |> wide(value) |>
  summarise(n = n(), moved_rep_vs_orig = sum(abs(rep - orig) > 0.001, na.rm = TRUE), max_rep_vs_orig = round(100 * max(abs(rep - orig), na.rm = TRUE), 2),
            moved_vel_vs_rep = sum(abs(vel - rep) > 0.001, na.rm = TRUE), max_vel_vs_rep = round(100 * max(abs(vel - rep), na.rm = TRUE), 2), .by = yp) |> print(n = 12)
ac <- rd("net_imports_agemix_counts.csv", dirs)
cat("\n== columns of the age-mix counts file:", names(ac), "\n")
cat("DONE\n")
