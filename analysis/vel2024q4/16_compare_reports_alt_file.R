# Compares the report outputs drawn on the 2024 file built from the second 2024 Q4 file (est net flows/<folder>)
# with the versions drawn on the Velocity-based estimate (vel2024q4/reports_with_velocity_2024/<folder>).
# Run from the repo root: Rscript "analysis/vel2024q4/16_compare_reports_alt_file.R"
suppressPackageStartupMessages(library(tidyverse)); options(width = 220, pillar.sigfig = 4)
NEW <- "est net flows"; OLD <- "analysis/vel2024q4/reports_with_velocity_2024"
# Since 2026-12-09 the current report outputs are split: net-flow outputs in est net flows/, the others
# (makemodel/, cohort/, survival by powertrain in ev/) in docs/figures/. cur() finds a file in either place.
FIG <- "docs/figures"
cur <- function(...) { a <- file.path(NEW, ...); b <- file.path(FIG, ...); if (!file.exists(a) && file.exists(b)) b else a }
ls_cur <- function(d, ...) union(list.files(file.path(NEW, d), ...), list.files(file.path(FIG, d), ...))
rd <- \(p) read_csv(p, show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e5)

# ---- every CSV of the four output folders: same rows? largest change of any numeric column -------------------
one_file <- function(dir, f) {
  o <- rd(file.path(OLD, dir, f)); n <- rd(cur(dir, f))
  key <- names(o)[!map_lgl(o, is.numeric)]
  same <- identical(dim(o), dim(n)) && identical(names(o), names(n)) && isTRUE(all.equal(o[key], n[key]))
  out <- tibble(folder = dir, file = f, rows_old = nrow(o), rows_new = nrow(n), same_rows = same)
  if (!same) return(out)
  num <- names(o)[map_lgl(o, is.numeric)]
  if (length(num) == 0) return(out)
  d <- map(num, \(v) tibble(column = v, max_abs_change = max(abs(n[[v]] - o[[v]]), na.rm = TRUE),
                            sd_old = sd(o[[v]], na.rm = TRUE), na_changed = sum(is.na(n[[v]]) != is.na(o[[v]])))) |> list_rbind() |>
    mutate(max_abs_change = if_else(is.finite(max_abs_change), max_abs_change, 0), in_sd = max_abs_change / sd_old)
  top <- d |> filter(is.finite(in_sd)) |> slice_max(in_sd, n = 1, with_ties = FALSE)
  out |> mutate(columns_changed = sum(d$max_abs_change > 0), na_changed = sum(d$na_changed),
                largest_in = top$column %||% NA_character_, max_abs_change = top$max_abs_change %||% 0, in_sd_of_column = top$in_sd %||% 0)
}
files <- map(c("ev", "by_year", "population", "individual_only"), \(d)
             tibble(dir = d, f = intersect(list.files(file.path(OLD, d), "[.]csv$"), ls_cur(d, "[.]csv$")))) |> list_rbind()
cat("== files only in one of the two versions\n")
for (d in c("ev", "by_year", "population", "individual_only"))
  print(setdiff(union(list.files(file.path(OLD, d), recursive = TRUE), ls_cur(d, recursive = TRUE)),
                intersect(list.files(file.path(OLD, d), recursive = TRUE), ls_cur(d, recursive = TRUE))))
allf <- map2(files$dir, files$f, one_file) |> list_rbind()
cat("\n== every CSV: largest change of any numeric column (in_sd_of_column = change / standard deviation of that column)\n")
print(allf |> mutate(across(c(max_abs_change, in_sd_of_column), \(x) signif(x, 3))), n = 100)

two <- function(dir, f, by, val) {
  full_join(rd(file.path(OLD, dir, f)) |> select(all_of(c(by, val))), rd(cur(dir, f)) |> select(all_of(c(by, val))),
            by = by, suffix = c("_velocity", "_alt"))
}
# ---- EV report -----------------------------------------------------------------------------------------------
w <- two("ev", "state_net_flows_by_powertrain_window.csv", c("Tech", "statename"), c("count", "rate")) |>
  mutate(d_count = count_alt - count_velocity, d_rate_pt = 100 * (rate_alt - rate_velocity))
cat("\n== EV report: window-average state net flows by powertrain. Size of changes by powertrain\n")
print(w |> summarise(states = n(), mean_abs_count = mean(abs(d_count)), max_abs_count = max(abs(d_count)), mean_abs_rate_pt = mean(abs(d_rate_pt), na.rm = TRUE),
                     max_abs_rate_pt = max(abs(d_rate_pt), na.rm = TRUE), sign_changes = sum(sign(count_alt) != sign(count_velocity)),
                     cor_count = cor(count_alt, count_velocity), .by = Tech))
cat("\n-- largest count changes\n"); print(w |> slice_max(abs(d_count), n = 8) |> mutate(across(where(is.numeric), \(x) signif(x, 5))))
cat("\n-- BEV: California and the five largest BEV changes\n")
print(bind_rows(w |> filter(Tech == "BEV", statename == "California"), w |> filter(Tech == "BEV") |> slice_max(abs(d_count), n = 5)) |> distinct() |>
        mutate(across(where(is.numeric), \(x) signif(x, 5))))
cat("\n-- sign changes\n"); print(w |> filter(sign(count_alt) != sign(count_velocity)))
y <- two("ev", "state_net_flows_by_powertrain_by_year.csv", c("year", "Tech", "statename"), c("count", "rate")) |>
  mutate(d_count = count_alt - count_velocity, d_rate_pt = 100 * (rate_alt - rate_velocity))
cat("\n-- by year: years with any change, by powertrain\n")
print(y |> summarise(rows = n(), changed = sum(abs(d_count) > 1e-6, na.rm = TRUE), max_abs_count = max(abs(d_count), na.rm = TRUE),
                     max_abs_rate_pt = max(abs(d_rate_pt), na.rm = TRUE), .by = c(year, Tech)) |> filter(changed > 0) |> arrange(Tech, year), n = 40)

# ---- net imports by year -------------------------------------------------------------------------------------
r <- two("by_year", "netimports_rates_by_year_old.csv", c("VehicleClass", "statename", "year", "yearpair"), c("rate", "count")) |>
  mutate(d_rate_pt = 100 * (rate_alt - rate_velocity), d_count = count_alt - count_velocity)
cat("\n== net imports by year: change by year-pair (rate in points of age 2-8 stock)\n")
print(r |> summarise(cells = n(), changed = sum(abs(d_rate_pt) > 1e-9, na.rm = TRUE), mean_abs_rate_pt = mean(abs(d_rate_pt), na.rm = TRUE),
                     max_abs_rate_pt = max(abs(d_rate_pt), na.rm = TRUE), max_abs_count = max(abs(d_count), na.rm = TRUE),
                     sign_changes = sum(sign(rate_alt) != sign(rate_velocity), na.rm = TRUE), .by = yearpair), n = 20)
cat("\n-- ten largest rate changes\n")
print(r |> slice_max(abs(d_rate_pt), n = 10) |> transmute(VehicleClass, statename, yearpair, rate_velocity_pct = 100 * rate_velocity, rate_alt_pct = 100 * rate_alt,
                                                          d_rate_pt, count_velocity = round(count_velocity), count_alt = round(count_alt)))
cat("\n-- ten largest count changes\n")
print(r |> slice_max(abs(d_count), n = 10) |> transmute(VehicleClass, statename, yearpair, count_velocity = round(count_velocity), count_alt = round(count_alt),
                                                        d_count = round(d_count), d_rate_pt))
st <- full_join(rd(file.path(OLD, "by_year", "netimports_stability_by_state_old.csv")), rd(cur("by_year", "netimports_stability_by_state_old.csv")),
                by = c("VehicleClass", "statename"), suffix = c("_velocity", "_alt"))
cat("\n-- stability verdicts: counts by class, then states whose verdict or role changed\n")
print(st |> count(VehicleClass, verdict_velocity, verdict_alt) |> arrange(VehicleClass, verdict_velocity))
print(st |> filter(verdict_velocity != verdict_alt | role_velocity != role_alt | flags_velocity != flags_alt | is.na(flags_velocity) != is.na(flags_alt)) |>
        select(VehicleClass, statename, verdict_velocity, verdict_alt, flags_velocity, flags_alt, role_velocity, role_alt, avg_all_velocity, avg_all_alt))
cat("\n-- window averages (avg_all, avg_excl): largest changes in points\n")
print(st |> mutate(d_all = 100 * (avg_all_alt - avg_all_velocity), d_excl = 100 * (avg_excl_alt - avg_excl_velocity)) |>
        summarise(mean_abs_all = mean(abs(d_all)), max_abs_all = max(abs(d_all)), mean_abs_excl = mean(abs(d_excl)), max_abs_excl = max(abs(d_excl)), .by = VehicleClass))
bal <- two("by_year", "balance_by_yearpair_and_window.csv", c("VehicleClass", "period"), c("gross_exports", "gross_imports", "imports_pct_of_exports"))
cat("\n-- balance by year-pair and window: rows that changed\n")
print(bal |> filter(abs(gross_exports_alt - gross_exports_velocity) > 0.5) |> mutate(across(where(is.numeric), \(x) signif(x, 6))), n = 60)
rk <- file.path(c(OLD, NEW), "by_year", "rank_correlation_by_yearpair.csv") |> map(rd)
cat("\n-- rank correlation by year-pair: old then new (rows that differ)\n")
if (isTRUE(all.equal(dim(rk[[1]]), dim(rk[[2]])))) { ch <- which(rowSums(abs(as.matrix(select(rk[[1]], where(is.numeric))) - as.matrix(select(rk[[2]], where(is.numeric)))) > 1e-9, na.rm = TRUE) > 0)
  print(bind_cols(rk[[1]][ch, ], rk[[2]][ch, ] |> select(where(is.numeric)) |> rename_with(\(x) paste0(x, "_alt"))), n = 40, width = 250) }

# ---- population report ---------------------------------------------------------------------------------------
cat("\n== population report: A estimates\n")
print(two("population", "A_estimates.csv", c("VehicleClass", "spec"), c("A", "note")) |> mutate(d_A = A_alt - A_velocity), n = 40, width = 250)
e <- two("population", "explained_share.csv", c("level", "A_method", "VehicleClass", "year_set"), c("explained_share", "magnitude_ratio", "sign_agree"))
cat("\n-- explained share: largest changes\n")
print(e |> mutate(d_share = explained_share_alt - explained_share_velocity, d_ratio = magnitude_ratio_alt - magnitude_ratio_velocity, d_sign = sign_agree_alt - sign_agree_velocity) |>
        summarise(rows = n(), max_abs_d_share = max(abs(d_share), na.rm = TRUE), max_abs_d_ratio = max(abs(d_ratio), na.rm = TRUE), max_abs_d_sign = max(abs(d_sign), na.rm = TRUE), .by = level))
cat("\n-- count basis comparison (old, new)\n")
print(rd(file.path(OLD, "population", "count_basis_comparison.csv"))); print(rd(cur("population", "count_basis_comparison.csv")))
for (f in c("vehicle_pop_adjusted_window_avg.csv", "biggest_changes_yrs_all.csv")) if (file.exists(cur("population", f))) {
  cat("\n-- ", f, ": columns\n", sep = ""); print(names(rd(cur("population", f)))) }

# ---- individual only -----------------------------------------------------------------------------------------
t2 <- two("individual_only", "state_table_all_vs_individual.csv", c("VehicleClass", "state_name", "window"), c("rate_mean_all", "rate_mean_indiv", "count_mean_all", "count_mean_indiv"))
cat("\n== individual-only: state table, largest changes in mean rate (points), all owners and individual only\n")
print(t2 |> mutate(d_all = 100 * (rate_mean_all_alt - rate_mean_all_velocity), d_indiv = 100 * (rate_mean_indiv_alt - rate_mean_indiv_velocity)) |>
        summarise(rows = n(), mean_abs_all = mean(abs(d_all), na.rm = TRUE), max_abs_all = max(abs(d_all), na.rm = TRUE),
                  mean_abs_indiv = mean(abs(d_indiv), na.rm = TRUE), max_abs_indiv = max(abs(d_indiv), na.rm = TRUE), .by = c(VehicleClass, window)), n = 40)
print(t2 |> filter(state_name == "Oklahoma", window == "all_pairs") |> mutate(across(starts_with("rate"), \(x) round(100 * x, 2)), across(starts_with("count"), round)), width = 250)
cat("\nDONE\n")
