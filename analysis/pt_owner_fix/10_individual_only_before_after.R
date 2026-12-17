# Individual-only outputs before and after the owner-type estimate of 2026-12-11 (nine states, files 2014-2016).
# Before: analysis/pt_owner_fix/individual_only_before/ (copies made before the rerun).
# After:  est net flows/individual_only/.
# Run from the repo root: Rscript analysis/pt_owner_fix/10_individual_only_before_after.R
suppressPackageStartupMessages(library(tidyverse))
options(width = 220, pillar.sigfig = 4)
b_dir <- "analysis/pt_owner_fix/individual_only_before"
a_dir <- "est net flows/individual_only"
both <- function(f) bind_rows(before = read_csv(file.path(b_dir, f), show_col_types = FALSE),
                              after = read_csv(file.path(a_dir, f), show_col_types = FALSE), .id = "version")
fixed_states <- c("Connecticut", "Indiana", "Massachusetts", "Minnesota", "New Jersey", "New Mexico",
                  "Rhode Island", "South Dakota", "Wyoming")

cat("== 1. owner types add up to all owners (gap should be 0 in both)\n")
both("check_owner_types_add_up.csv") |>
  summarise(max_abs_gap_CY1 = max(abs(CY1_gap)), max_abs_gap_CY2 = max(abs(CY2_gap)), .by = version) |> print()

cat("\n== 2. individual share of stock by file and age band: change from the file before (points), 2015-2018 files\n")
both("check_individual_share_by_file.csv") |>
  filter(file_year %in% 2014:2018) |>
  transmute(version, band, file_year, share = round(100 * share, 2)) |>
  pivot_wider(names_from = c(version, file_year), values_from = share) |> print()

cat("\n== 3. all-owner rates must not move: largest absolute change in any state x class x year-pair\n")
rates <- both("net_import_rate_by_year_owner.csv")
rates |> select(version, owner, VehicleClass, state_name, year, rate) |>
  pivot_wider(names_from = version, values_from = rate) |>
  summarise(max_abs_change = max(abs(after - before), na.rm = TRUE),
            n_changed = sum(abs(after - before) > 1e-9, na.rm = TRUE), n = n(), .by = owner) |> print()

cat("\n== 4. individual-only LDV rate (percent) by year-pair, the nine states with the estimate\n")
rates |> filter(owner == "indiv", VehicleClass == "LDV", state_name %in% fixed_states, year <= 2017) |>
  transmute(version, state_name, year, rate = round(100 * rate, 2)) |>
  pivot_wider(names_from = c(version, year), values_from = rate) |>
  select(state_name, before_2014, after_2014, before_2015, after_2015, before_2016, after_2016, before_2017, after_2017) |>
  arrange(state_name) |> print()

cat("\n== 5. individual-only LDV rate 2016/17, every state: largest changes (percent)\n")
rates |> filter(owner == "indiv", VehicleClass == "LDV", year == 2016) |>
  transmute(version, state_name, rate = 100 * rate) |>
  pivot_wider(names_from = version, values_from = rate) |>
  mutate(change = after - before, fixed_state = state_name %in% fixed_states) |>
  slice_max(abs(change), n = 14) |> mutate(across(where(is.numeric), \(x) round(x, 2))) |> print()

cat("\n== 6. state table, LDV, all 11 year-pairs: individual-only mean rate and its year-to-year sd (percent)\n")
tab <- both("state_table_all_vs_individual.csv") |> filter(window == "all_pairs", VehicleClass == "LDV")
tab_w <- tab |>
  transmute(version, state_name, rate_all = 100 * rate_mean_all, rate_indiv = 100 * rate_mean_indiv,
            sd_indiv = 100 * rate_sd_indiv, count_indiv = count_mean_indiv, shift = 100 * rate_shift) |>
  pivot_wider(names_from = version, values_from = c(rate_all, rate_indiv, sd_indiv, count_indiv, shift)) |>
  mutate(rate_change = rate_indiv_after - rate_indiv_before, sd_change = sd_indiv_after - sd_indiv_before,
         fixed_state = state_name %in% fixed_states)
tab_w |> slice_max(abs(rate_change), n = 14) |>
  transmute(state_name, fixed_state, rate_all = rate_all_after, rate_indiv_before, rate_indiv_after, rate_change,
            sd_indiv_before, sd_indiv_after, count_indiv_before = round(count_indiv_before, -2),
            count_indiv_after = round(count_indiv_after, -2)) |>
  mutate(across(c(rate_all:sd_indiv_after), \(x) round(x, 2))) |> print()
cat("all-owner mean rate, largest change:", max(abs(tab_w$rate_all_after - tab_w$rate_all_before)), "\n")
cat("individual-only mean rate, before vs after: Spearman",
    round(cor(tab_w$rate_indiv_before, tab_w$rate_indiv_after, method = "spearman"), 4),
    "; largest change", round(max(abs(tab_w$rate_change)), 3), "points\n")
cat("states with smaller / larger year-to-year sd (more than 0.05 point):",
    sum(tab_w$sd_change < -0.05), "/", sum(tab_w$sd_change > 0.05), "\n")

cat("\n== 7. summary rows (rank correlation of all-owner and individual-only, gross flows, mean sd)\n")
both("rank_correlation_all_vs_individual.csv") |>
  filter(VehicleClass == "LDV") |>
  transmute(version, window, spearman_rate = round(spearman_rate, 4), n_sign_flips,
            gross_flow_all = round(gross_flow_all, -2), gross_flow_indiv = round(gross_flow_indiv, -2),
            mean_abs_rate_indiv = round(100 * mean_abs_rate_indiv, 3),
            mean_sd_all = round(100 * mean_sd_all, 3), mean_sd_indiv = round(100 * mean_sd_indiv, 3)) |>
  arrange(window, version) |> print()

cat("\n== 8. sign flips between all owners and individual only (LDV, all pairs)\n")
tab |> filter(sign_flip) |> transmute(version, state_name, rate_all = round(100 * rate_mean_all, 2),
                                      rate_indiv = round(100 * rate_mean_indiv, 2)) |> print()

cat("\n== 9. national LDV survival at young ages, individual only, by year-pair\n")
ny <- both("national_survival_young_ages_by_owner.csv")
print(names(ny))
ny |> print(n = 40)

cat("\n== 10. organization share of age 2-8 stock: state x file steps above 1.5 points, by file year\n")
both("check_org_share_age2to8_by_state_file.csv") |>
  filter(abs(change_pts) > 1.5) |> count(version, file_year) |>
  pivot_wider(names_from = version, values_from = n, values_fill = 0) |> arrange(file_year) |> print()
both("check_org_share_age2to8_by_state_file.csv") |>
  filter(file_year == 2017) |>
  transmute(version, state_name, change_pts = round(change_pts, 2)) |>
  pivot_wider(names_from = version, values_from = change_pts) |>
  filter(abs(before) > 1 | abs(after) > 1) |> arrange(desc(abs(before))) |> print(n = 30)
