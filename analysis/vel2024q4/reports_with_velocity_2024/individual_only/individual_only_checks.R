# Follow-up checks for individual_only.R: owner-type coding breaks by state and file,
# and the by-class / by-year detail behind the state table.
# Run from the repo root after individual_only.R.

suppressPackageStartupMessages(library(tidyverse))
out_dir <- "est net flows/individual_only"
options(width = 220, pillar.sigfig = 3)

raw <- read_csv("data/pipeline_state_survival_fleetsep_14to25.csv", show_col_types = FALSE) |>
  filter(!is.na(VehicleClass), !is.na(Age1), Age1 >= 1, !is.na(regtype)) |>
  mutate(state_name = str_replace(state_name, "District Of Columbia", "District of Columbia"),
         CY1 = replace_na(CY1, 0), CY2 = replace_na(CY2, 0))

# stock by file (each file is CY1 of its own pair; the last file is CY2 of the last pair at age + 1)
stock <- bind_rows(
  raw |> transmute(file_year = as.integer(str_sub(year_pair, 1, 4)), regtype, state_name, VehicleClass, age = Age1, n = CY1),
  raw |> filter(year_pair == max(year_pair)) |>
    transmute(file_year = as.integer(str_sub(year_pair, 5, 8)), regtype, state_name, VehicleClass, age = Age1 + 1, n = CY2)
)

# organization share of the age 2-8 stock, by state and file, and its change between files
org_by_state_file <- stock |>
  filter(age >= 2, age <= 8) |>
  summarise(n = sum(n), .by = c(file_year, state_name, regtype)) |>
  pivot_wider(names_from = regtype, values_from = n, values_fill = 0) |>
  mutate(org_share = orgorflt / (orgorflt + indivnonflt)) |>
  arrange(state_name, file_year) |>
  mutate(change_pts = 100 * (org_share - lag(org_share)), .by = state_name)
write_csv(org_by_state_file, file.path(out_dir, "check_org_share_age2to8_by_state_file.csv"))

cat("== national organization share of age 2-8 stock by file (percent)\n")
stock |> filter(age >= 2, age <= 8) |>
  summarise(n = sum(n), .by = c(file_year, regtype)) |>
  mutate(share = 100 * n / sum(n), .by = file_year) |>
  filter(regtype == "orgorflt") |> select(file_year, org_share = share) |>
  mutate(change = org_share - lag(org_share)) |> print(n = 12)

cat("\n== state x file jumps of more than 1.5 points in the organization share at ages 2-8\n")
org_by_state_file |> filter(abs(change_pts) > 1.5) |>
  transmute(state_name, file_year, org_share = round(100 * org_share, 1), change_pts = round(change_pts, 1)) |>
  arrange(desc(abs(change_pts))) |> print(n = 60)

cat("\n== organization share at ages 1-5 and 2-8 (all files pooled), top 12 states\n")
stock |> filter(file_year <= 2024) |>
  summarise(org_1to5 = sum(n[regtype == "orgorflt" & age <= 5]) / sum(n[age <= 5]),
            org_2to8 = sum(n[regtype == "orgorflt" & age >= 2 & age <= 8]) / sum(n[age >= 2 & age <= 8]),
            org_age1 = sum(n[regtype == "orgorflt" & age == 1]) / sum(n[age == 1]),
            .by = state_name) |>
  mutate(across(-state_name, \(x) round(100 * x, 1))) |> arrange(desc(org_1to5)) |> print(n = 12)

rates <- read_csv(file.path(out_dir, "net_import_rate_by_year_owner.csv"), show_col_types = FALSE)
cat("\n== yearly LDV rate (percent), selected states: all owners / individual only\n")
rates |> filter(VehicleClass == "LDV", state_name %in% c("Oklahoma", "Delaware", "New Jersey", "Missouri", "Maryland",
                                                         "Rhode Island", "Massachusetts", "New Mexico", "Michigan",
                                                         "District of Columbia", "Montana")) |>
  transmute(state_name, year, owner, rate = round(100 * rate, 1)) |>
  pivot_wider(names_from = year, values_from = rate) |> arrange(state_name, owner) |> print(n = 40)

tab <- read_csv(file.path(out_dir, "state_table_all_vs_individual.csv"), show_col_types = FALSE)
cat("\n== by class, all pairs: largest shifts (percent)\n")
tab |> filter(window == "all_pairs", VehicleClass != "LDV") |>
  transmute(VehicleClass, state_name, org = round(100 * org_share_age1to5, 1), rate_all = round(100 * rate_mean_all, 2),
            rate_indiv = round(100 * rate_mean_indiv, 2), shift = round(100 * rate_shift, 2),
            sd_all = round(100 * rate_sd_all, 2), sd_indiv = round(100 * rate_sd_indiv, 2), sign_flip) |>
  slice_max(abs(shift), n = 8, by = VehicleClass) |> print(n = 30)

cat("\n== sign flips, all windows\n")
tab |> filter(sign_flip) |>
  transmute(window, VehicleClass, state_name, rate_all = round(100 * rate_mean_all, 2), rate_indiv = round(100 * rate_mean_indiv, 2)) |>
  print(n = 40)

cat("\n== how many states get closer to the national curve (LDV, all pairs)\n")
tab |> filter(window == "all_pairs", VehicleClass == "LDV") |>
  summarise(n_abs_rate_smaller = sum(abs_rate_change < -0.001), n_abs_rate_larger = sum(abs_rate_change > 0.001),
            n_sd_smaller = sum(sd_change < -0.002), n_sd_larger = sum(sd_change > 0.002),
            n_rms_smaller = sum(rms_change < -0.002), n_rms_larger = sum(rms_change > 0.002)) |> print()

cat("\n== excluding year-pairs with young-age coding shifts (2016/17, 2020/21, 2023/24, 2024/25): LDV shift for top states\n")
rates |> filter(VehicleClass == "LDV", use, !year %in% c(2016, 2020, 2023, 2024)) |>
  summarise(rate = mean(rate), sd = sd(rate), .by = c(owner, state_name)) |>
  pivot_wider(names_from = owner, values_from = c(rate, sd)) |>
  mutate(shift = rate_indiv - rate_all) |>
  mutate(across(-state_name, \(x) round(100 * x, 2))) |> slice_max(abs(shift), n = 10) |> print()
