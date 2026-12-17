#!/usr/bin/env Rscript
# Assemble the rebuilt "sales + MMA" files (sales_mma_rebuild.R) into the files the TEMPO work reads:
#   exp_2014_2021_sales_and_mma_by_county_and_tempo_class_and_fuel_and_range.csv  (pooled, 8 data sources)
#   exp_2022_sales_and_mma_by_county_and_tempo_class_and_fuel_and_range.csv
#   exp_2023_sales_and_mma.csv, exp_2024_sales_and_mma.csv, exp_2025_sales_and_mma_preliminary.csv
#   exp_2023_sales_and_mma_adjusted.csv, exp_2024_sales_and_mma_adjusted.csv  (PEV share scaled to the windowed ANL
#     share, as in viod_processing.qmd "Share-adjusted 2023 / 2024 sales+MMA files"; targets = the April 2026 basis of
#     branch ay/experian-2024q4-county-fix, redo_2024q4/adj_report_april_basis.csv)
# Writes to $SALES_REBUILD_DIR/final and prints before / after totals. Light: runs anywhere the outputs are.
suppressPackageStartupMessages({library(dplyr); library(tidyr); library(readr); library(stringr); library(purrr)})
options(width = 220)
root <- path.expand(Sys.getenv("SALES_REBUILD_DIR", "~/viod_reports/sales_rebuild"))
out <- file.path(root, "out"); fin <- file.path(root, "final"); dir.create(fin, showWarnings = FALSE)
rd <- \(y, v) read_csv(file.path(out, sprintf("exp_%d_sales_and_mma_%s.csv", y, v)), show_col_types = FALSE,
                       col_types = cols(FIPS_5 = "c", .default = col_guess()), guess_max = 1e6)
stopifnot(all(file.exists(file.path(out, sprintf("_SUCCESS_%d", 2014:2025)))))
pooled <- map(2014:2021, \(y) rd(y, "fixed")) |> list_rbind() |> arrange(data_source, FIPS_5, state_name, county_name, regtype, yip_tempo_class, tempo_fuel_type_with_range)
write_csv(pooled, file.path(fin, "exp_2014_2021_sales_and_mma_by_county_and_tempo_class_and_fuel_and_range.csv"))
write_csv(rd(2022, "fixed"), file.path(fin, "exp_2022_sales_and_mma_by_county_and_tempo_class_and_fuel_and_range.csv"))
write_csv(rd(2023, "fixed"), file.path(fin, "exp_2023_sales_and_mma.csv"))
write_csv(rd(2024, "fixed"), file.path(fin, "exp_2024_sales_and_mma.csv"))
write_csv(rd(2025, "fixed"), file.path(fin, "exp_2025_sales_and_mma_preliminary.csv"))

ldv_classes <- c("Compact", "Midsize", "SUV", "Pickup", "CLT_2b")
adjust_pev_share <- function(year, target_share, src_tag) {
  df <- read_csv(file.path(fin, sprintf("exp_%d_sales_and_mma.csv", year)), col_types = cols(FIPS_5 = col_character(), .default = col_guess()))
  is_ldv <- df$yip_tempo_class %in% ldv_classes; is_pev <- df$Tech %in% c("BEV", "PHEV")
  cur_share <- sum(df$sales[is_ldv & is_pev]) / sum(df$sales[is_ldv]); a <- target_share / cur_share
  cty <- df |> filter(yip_tempo_class %in% ldv_classes) |> group_by(FIPS_5) |>
    summarize(tot = sum(sales), pev = sum(sales[Tech %in% c("BEV", "PHEV")]), .groups = "drop") |>
    mutate(nonpev = tot - pev, b = if_else(nonpev > 0, (tot - a * pev) / nonpev, 1))
  adj <- df |> left_join(cty |> select(FIPS_5, b), by = "FIPS_5") |>
    mutate(ldv_row = yip_tempo_class %in% ldv_classes, pev_row = Tech %in% c("BEV", "PHEV")) |>
    mutate(sales = as.integer(round(case_when(ldv_row & pev_row ~ sales * a, ldv_row & !pev_row ~ sales * coalesce(b, 1), TRUE ~ as.numeric(sales)))),
           data_source = src_tag) |> select(-b, -ldv_row, -pev_row)
  write_csv(adj, file.path(fin, sprintf("exp_%d_sales_and_mma_adjusted.csv", year)))
  achieved <- sum(adj$sales[adj$yip_tempo_class %in% ldv_classes & adj$Tech %in% c("BEV", "PHEV")]) / sum(adj$sales[adj$yip_tempo_class %in% ldv_classes])
  tibble(year, src_tag, current_share = cur_share, target_share, pev_factor_a = a, achieved_share = achieved, total_in = sum(df$sales), total_out = sum(adj$sales))
}
adj <- bind_rows(adjust_pev_share(2023, 0.09177175674573879, "exp23adj"), adjust_pev_share(2024, 0.09981138211943025, "exp24adj"))
write_csv(adj, file.path(fin, "adj_report_april_basis.csv")); cat("== share-adjusted files\n"); print(as.data.frame(adj))

# before / after, national, by year, owner type and powertrain
ex <- function(y) {
  # the pooled file as it was before the rebuild (kept in old_before_powertrain_owner_fix/ once the rebuilt one is installed)
  old_pooled <- "/projects/tempo/experian/experian/old_before_powertrain_owner_fix/exp_2014_2021_sales_and_mma_by_county_and_tempo_class_and_fuel_and_range.csv"
  e <- if (y <= 2021) (if (file.exists(old_pooled)) old_pooled else file.path("/projects/tempo/experian/experian", "exp_2014_2021_sales_and_mma_by_county_and_tempo_class_and_fuel_and_range.csv")) else
    if (y == 2022) file.path("/projects/tempo/experian/experian", "exp_2022_sales_and_mma_by_county_and_tempo_class_and_fuel_and_range.csv") else
    file.path(root, "in", sprintf("existing_exp_%d_sales_and_mma.csv", y))
  e
}
old1421 <- read_csv(ex(2014), show_col_types = FALSE, col_types = cols(FIPS_5 = "c", .default = col_guess()), guess_max = 1e6)
existing <- bind_rows(old1421, map(2022:2025, \(y) read_csv(ex(y), show_col_types = FALSE, col_types = cols(FIPS_5 = "c", .default = col_guess()), guess_max = 1e6)) |> list_rbind())
fixed <- bind_rows(pooled, map(2022:2025, \(y) rd(y, "fixed")) |> list_rbind())
smry <- bind_rows(existing |> mutate(v = "existing"), fixed |> mutate(v = "rebuilt")) |>
  summarise(n = sum(sales), .by = c(v, data_source, regtype, Tech))
write_csv(smry |> pivot_wider(names_from = v, values_from = n, values_fill = 0), file.path(fin, "before_after_by_year_owner_powertrain.csv"))
cat("\n== vehicles by file and powertrain (thousands), existing -> rebuilt\n")
smry |> summarise(k = round(sum(n) / 1e3, 1), .by = c(v, data_source, Tech)) |> pivot_wider(names_from = v, values_from = k, values_fill = 0) |>
  mutate(change = rebuilt - existing) |> filter(Tech != "ICEV_Gasoline" | abs(change) > 0) |> arrange(Tech, data_source) |> as.data.frame() |> print()
cat("\n== share of vehicles coded organisation or fleet (percent), existing -> rebuilt\n")
smry |> summarise(org = round(100 * sum(n[regtype == "orgorflt"]) / sum(n), 2), .by = c(v, data_source)) |> pivot_wider(names_from = v, values_from = org) |> as.data.frame() |> print()
cat("\n== totals\n"); smry |> summarise(n = sum(n), .by = c(v, data_source)) |> pivot_wider(names_from = v, values_from = n) |> as.data.frame() |> print()
cat("\n== MMA columns: rows where each differs, existing vs rebuilt\n")
keys <- c("data_source", "FIPS_5", "state_name", "county_name", "regtype", "yip_tempo_class", "tempo_fuel_type_with_range")
full_join(existing, fixed, by = keys, suffix = c("_e", "_r")) |> mutate(across(matches("_[er]$") & where(is.numeric), \(x) coalesce(x, 0))) |>
  summarise(rows = n(), sales_differ = sum(sales_e != sales_r), county_mma_differ = sum(county_mma_e != county_mma_r),
            state_mma_differ = sum(state_mma_e != state_mma_r), national_mma_differ = sum(national_mma_e != national_mma_r), .by = data_source) |> as.data.frame() |> print()
