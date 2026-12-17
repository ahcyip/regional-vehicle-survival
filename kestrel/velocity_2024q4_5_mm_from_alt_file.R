# Year-end 2024 national make/model snapshot from the alternative 2024 Q4 file
# (NREL_EVD_US_ZipCode_2024Q4_with_fuel_economy_data.csv, VIO only, received 2026-12-07; it matches the Velocity 2024 Q4
# totals, see "analysis/exp2024_compare/alt_2024q4_compare.log"). Replaces the estimated snapshot of
# velocity_2024q4_4_mm_estimate.R in makemodel_survival.qmd (snapshot_2024 <- "alt_file").
#
# Usage (from the repo root; runs on a laptop, the first step scans the 37 GB CSV with DuckDB in about 5 minutes):
#   Rscript kestrel/velocity_2024q4_5_mm_from_alt_file.R <csv>
# Step 1 is skipped when its output exists.
#
# Output: analysis/viod/mm_panel/national_mm_panel_2024Q4_alt_file.csv, same columns as national_mm_panel.csv
# (snapshot "2024Q4a"), one row per make_raw x model_raw x model_year x fuel_type_group x fuel_type.
#   - Names: the file writes combined names without their tilde ("CapriceImpala", "Flex FuelGasoline"); they are restored
#     from the names the panel already holds. One name is spelled differently ("ID.Buzz" for "ID. Buzz") and takes the
#     panel's spelling.
#   - make / model: the panel's crosswalk (model_crosswalk.csv).
#   - powertrain: the labelling rule of viod_mm_panel.R. powertrain_fixed: the value the panel gives the same
#     raw key (else the same make x model x model year x label) in the delivered 2024 and 2025 snapshots.
suppressPackageStartupMessages({library(tidyverse); library(DBI); library(duckdb)})
options(width = 220)
args <- commandArgs(trailingOnly = TRUE)
csv <- args[1]
A <- "analysis/exp2024_compare"; P <- "analysis/viod/mm_panel"
agg_file <- file.path(A, "evd_2024Q4alt_mm_fuel.csv")

## 1. aggregate ------------------------------------------------------------------------------------------------------
if (!file.exists(agg_file)) {
  con <- dbConnect(duckdb())
  invisible(dbExecute(con, "SET threads = 8")); invisible(dbExecute(con, "SET memory_limit = '20GB'"))
  invisible(dbExecute(con, "SET preserve_insertion_order = false"))
  invisible(dbExecute(con, sprintf(
    "CREATE VIEW v AS SELECT * FROM read_csv('%s', header = true, all_varchar = true, delim = ',', quote = '\"', null_padding = true, strict_mode = false)", csv)))
  invisible(dbExecute(con, sprintf(
    "COPY (SELECT trim(make) AS make, trim(model) AS model, TRY_CAST(trim(model_year) AS INTEGER) AS model_year, trim(fuel_type_group) AS fuel_type_group,
           trim(fuel_type) AS fuel_type, sum(CAST(trim(vehicle_count) AS BIGINT)) AS vehicles, count(*) AS n_rows
           FROM v WHERE TRY_CAST(trim(vehicle_count) AS BIGINT) IS NOT NULL GROUP BY ALL) TO '%s' (HEADER, DELIMITER ',')", agg_file)))
  dbDisconnect(con, shutdown = TRUE)
}
rd <- \(f, ...) read_csv(f, show_col_types = FALSE, guess_max = 2e6, ...)
alt <- rd(agg_file, col_types = cols(make = "c", model = "c", model_year = "i", fuel_type_group = "c", fuel_type = "c", vehicles = "d", n_rows = "d")) |>
  mutate(across(c(make, model, fuel_type_group, fuel_type), \(x) na_if(str_squish(x), "")),
         make_raw = str_to_upper(make), model_raw = str_to_upper(model))
cat("alternative file: rows", sum(alt$n_rows), " vehicles", sum(alt$vehicles), " cells", nrow(alt), " without model year", sum(alt$vehicles[is.na(alt$model_year)]), "\n")

## 2. restore tildes ---------------------------------------------------------------------------------------------------
panel <- rd(file.path(P, "national_mm_panel.csv"),
            col_types = cols(snapshot = "c", snap_time = "d", make = "c", model = "c", make_raw = "c", model_raw = "c", model_year = "i",
                             fuel_type_group = "c", fuel_type = "c", powertrain = "c", powertrain_fixed = "c", vehicles = "d"))
recent <- panel |> filter(snapshot >= "2021Q4")       # the file vintages that share the new file's naming
strip <- \(x) str_remove_all(x, "~")
restore <- function(x, known, by = NULL) {
  # x: values in the new file; known: values the panel holds (with tildes). A value the panel already holds is kept;
  # otherwise it is replaced by the panel value that equals it once tildes are removed (the most common one).
  kn <- known |> summarise(n = sum(vehicles), .by = c(all_of(by), value)) |> mutate(key = strip(value))
  exact <- kn |> distinct(pick(all_of(by)), value) |> mutate(exact = TRUE)
  tl <- kn |> filter(str_detect(value, "~")) |> slice_max(n, n = 1, with_ties = FALSE, by = c(all_of(by), key)) |> select(all_of(by), key, restored = value)
  x |> left_join(exact, by = c(by, "value")) |> left_join(tl, by = c(by, value = "key")) |>
    mutate(out = if_else(coalesce(exact, FALSE) | is.na(restored), value, restored)) |> pull(out)
}
# A name that no other file holds takes the known name that differs from it only in spaces or punctuation
# (the file writes "ID.Buzz"; the 2025 and later files write "ID. Buzz").
respell <- function(x, known) {
  sq <- \(v) str_remove_all(v, "[^A-Z0-9]")
  kn <- known |> summarise(n = sum(vehicles), .by = c(make_raw, value)) |> mutate(key = sq(value))
  best <- kn |> slice_max(n, n = 1, with_ties = FALSE, by = c(make_raw, key)) |> select(make_raw, key, respelled = value)
  x |> mutate(key = sq(value)) |> left_join(kn |> distinct(make_raw, value) |> mutate(exact = TRUE), by = join_by(make_raw, value)) |>
    left_join(best, by = join_by(make_raw, key)) |>
    mutate(out = if_else(coalesce(exact, FALSE) | is.na(respelled) | coalesce(key, "") == "", value, respelled)) |> pull(out)
}
alt <- alt |>
  mutate(model_raw = restore(tibble(make_raw, value = model_raw), recent |> transmute(make_raw, value = model_raw, vehicles), by = "make_raw"),
         model_raw = respell(tibble(make_raw, value = model_raw), recent |> transmute(make_raw, value = model_raw, vehicles)),
         fuel_type_group0 = fuel_type_group, fuel_type0 = fuel_type,
         fuel_type_group = restore(tibble(value = fuel_type_group), recent |> transmute(value = fuel_type_group, vehicles)),
         fuel_type = restore(tibble(value = fuel_type), recent |> transmute(value = fuel_type, vehicles)))
cat("\n== names restored (vehicles)\n")
alt |> summarise(model_names = sum(vehicles[coalesce(model_raw != str_to_upper(model), FALSE)]),
                 fuel_groups = sum(vehicles[coalesce(fuel_type_group != fuel_type_group0, FALSE)]),
                 fuel_types = sum(vehicles[coalesce(fuel_type != fuel_type0, FALSE)])) |> print()
alt |> filter(coalesce(model_raw != str_to_upper(model), FALSE)) |> summarise(vehicles = sum(vehicles), .by = c(make_raw, model, model_raw)) |>
  arrange(desc(vehicles)) |> print(n = 12)
alt |> filter(coalesce(fuel_type_group != fuel_type_group0, FALSE) | coalesce(fuel_type != fuel_type0, FALSE)) |>
  summarise(vehicles = sum(vehicles), .by = c(fuel_type_group0, fuel_type_group, fuel_type0, fuel_type)) |> arrange(desc(vehicles)) |> print(n = 20)

alt <- alt |> filter(!is.na(model_year)) |>
  summarise(vehicles = sum(vehicles), .by = c(make_raw, model_raw, model_year, fuel_type_group, fuel_type))

## 3. make / model crosswalk -----------------------------------------------------------------------------------------
xw <- rd(file.path(P, "model_crosswalk.csv"), col_types = cols(.default = "c", vehicles = "d")) |> select(make_raw, model_raw, make, model)
alt <- alt |> left_join(xw, by = join_by(make_raw, model_raw), na_matches = "na")
cat("\n== raw names the crosswalk does not hold (kept under their own name)\n")
alt |> filter(is.na(make)) |> summarise(vehicles = sum(vehicles), .by = c(make_raw, model_raw)) |> arrange(desc(vehicles)) |>
  (\(d) { cat("names:", nrow(d), " vehicles:", sum(d$vehicles), "\n"); print(head(d, 15)) })()
alt <- alt |> mutate(make = coalesce(make, make_raw, "(BLANK)"), model = coalesce(model, model_raw, "(BLANK)"))

## 4. powertrain ------------------------------------------------------------------------------------------------------
label_powertrain <- function(fuel_type, fuel_type_group) {      # as in viod_mm_panel.R
  ft <- str_to_lower(coalesce(fuel_type, "")); fg <- str_to_lower(coalesce(fuel_type_group, ""))
  case_when(
    str_detect(ft, "hydrogen") | str_detect(fg, "hydrogen") ~ "FCEV",
    str_detect(ft, "plug") | ft == "electric with gas generator" | (ft == "" & fg == "electric plug in/gas") ~ "PHEV",
    str_detect(ft, "(^|~)electric$") | (ft == "" & fg == "electric") ~ "BEV",
    str_detect(ft, "mild hybrid") ~ "ICE",
    str_detect(ft, "hybrid") | (ft == "" & fg %in% c("hybrid", "gas/electric hybrid")) ~ "HEV",
    ft == "" & fg %in% c("", "other", "unspecified") ~ "Other",
    TRUE ~ "ICE")
}
ref <- panel |> filter(snapshot %in% c("2024Q4", "2024Q2", "2025Q4")) |> mutate(pri = match(snapshot, c("2024Q4", "2024Q2", "2025Q4")))
fix_key <- ref |> arrange(pri, desc(vehicles)) |>
  distinct(make_raw, model_raw, model_year, fuel_type_group, fuel_type, .keep_all = TRUE) |>
  select(make_raw, model_raw, model_year, fuel_type_group, fuel_type, fixed_key = powertrain_fixed)
fix_lab <- ref |> summarise(n = sum(vehicles), .by = c(make, model, model_year, powertrain, powertrain_fixed)) |>
  slice_max(n, n = 1, with_ties = FALSE, by = c(make, model, model_year, powertrain)) |>
  select(make, model, model_year, powertrain, fixed_lab = powertrain_fixed)
alt <- alt |> mutate(powertrain = label_powertrain(fuel_type, fuel_type_group)) |>
  left_join(fix_key, by = join_by(make_raw, model_raw, model_year, fuel_type_group, fuel_type), na_matches = "na") |>
  left_join(fix_lab, by = join_by(make, model, model_year, powertrain)) |>
  mutate(how = case_when(!is.na(fixed_key) ~ "same raw key in the panel", !is.na(fixed_lab) ~ "same model, model year and label", TRUE ~ "label kept"),
         powertrain_fixed = coalesce(fixed_key, fixed_lab, powertrain),
         powertrain_fixed = case_when(make == "TESLA" ~ "BEV", make == "BMW" & model == "I3" ~ "BEV",
                                      coalesce(model_raw, "") == "TUCSON FUEL CELL" ~ "FCEV", TRUE ~ powertrain_fixed))
cat("\n== how powertrain_fixed was set (vehicles)\n")
alt |> summarise(cells = n(), vehicles = sum(vehicles), relabelled = sum(vehicles[powertrain != powertrain_fixed], na.rm = TRUE), .by = how) |> print()

out <- alt |> transmute(snapshot = "2024Q4a", snap_time = 2025, make, model, make_raw, model_raw, model_year, fuel_type_group, fuel_type,
                        powertrain, powertrain_fixed, vehicles = as.integer(round(vehicles))) |>
  arrange(make, model, model_year, powertrain_fixed, fuel_type_group, fuel_type, make_raw, model_raw)
key <- c("make_raw", "model_raw", "model_year", "fuel_type_group", "fuel_type")
stopifnot(!any(duplicated(out[key])), !anyNA(out$vehicles), all(c(out$powertrain, out$powertrain_fixed) %in% c("ICE", "HEV", "PHEV", "BEV", "FCEV", "Other")))
write_csv(out, file.path(P, "national_mm_panel_2024Q4_alt_file.csv"), na = "")
cat("\nwritten:", nrow(out), "rows,", sum(out$vehicles), "vehicles\n")

## 5. checks against the delivered 2024Q4 rows and the estimated snapshot -------------------------------------------
est <- rd(file.path(P, "national_mm_panel_2024Q4_velocity_est.csv"), col_types = spec(panel))
grp <- \(my) case_when(my >= 2024 ~ "MY2024+", my == 2023 ~ "MY2023", my >= 1995 ~ "MY1995-2022", TRUE ~ "older")
three <- bind_rows(`new file` = out, `delivered file` = filter(panel, snapshot == "2024Q4"), estimate = est, .id = "v") |> mutate(g = grp(model_year))
cat("\n== vehicles by powertrain_fixed (thousands)\n")
three |> summarise(n = round(sum(vehicles) / 1e3, 1), .by = c(v, powertrain_fixed)) |> pivot_wider(names_from = v, values_from = n) |> print()
cat("\n== vehicles by model-year group (thousands)\n")
three |> summarise(n = round(sum(vehicles) / 1e3, 1), .by = c(v, g)) |> pivot_wider(names_from = v, values_from = n) |> print()
cat("\n== make x model x model year x powertrain cells: sum of absolute differences from the new file, % of the new file's total\n")
three |> summarise(n = sum(vehicles), .by = c(v, g, make, model, model_year, powertrain_fixed)) |>
  pivot_wider(names_from = v, values_from = n, values_fill = 0) |>
  summarise(new_file_k = round(sum(`new file`) / 1e3), delivered_pct = round(100 * sum(abs(`delivered file` - `new file`)) / sum(`new file`), 2),
            estimate_pct = round(100 * sum(abs(estimate - `new file`)) / sum(`new file`), 2), .by = g) |> print()
cat("\n== models in one source only (make x model, 2,000+ vehicles)\n")
three |> summarise(n = sum(vehicles), .by = c(v, make, model)) |> pivot_wider(names_from = v, values_from = n, values_fill = 0) |>
  filter((`new file` == 0 & `delivered file` >= 2000) | (`delivered file` == 0 & `new file` >= 2000)) |> arrange(desc(pmax(`new file`, `delivered file`))) |> print(n = 30)
cat("\n== the same cell comparison by powertrain, model years 1995-2022\n")
three |> filter(g == "MY1995-2022") |> summarise(n = sum(vehicles), .by = c(v, make, model, model_year, powertrain_fixed)) |>
  pivot_wider(names_from = v, values_from = n, values_fill = 0) |>
  summarise(new_file_k = round(sum(`new file`) / 1e3), delivered_pct = round(100 * sum(abs(`delivered file` - `new file`)) / sum(`new file`), 2),
            estimate_pct = round(100 * sum(abs(estimate - `new file`)) / sum(`new file`), 2),
            estimate_net_pct = round(100 * (sum(estimate) / sum(`new file`) - 1), 3), .by = powertrain_fixed) |> print()
cat("\n== models with 20,000+ vehicles of model years 2010-2022: estimate and delivered file relative to the new file (%)\n")
big_models <- three |> filter(model_year >= 2010, model_year <= 2022) |> summarise(n = sum(vehicles), .by = c(v, make, model, powertrain_fixed)) |>
  pivot_wider(names_from = v, values_from = n, values_fill = 0) |> filter(`new file` >= 20000) |>
  mutate(est_pct = 100 * (estimate / `new file` - 1), del_pct = 100 * (`delivered file` / `new file` - 1))
big_models |> summarise(models = n(), est_mean_abs = round(mean(abs(est_pct)), 2), est_p05 = round(quantile(est_pct, .05), 2), est_p95 = round(quantile(est_pct, .95), 2),
                        est_worst = round(max(abs(est_pct)), 2), del_mean_abs = round(mean(abs(del_pct)), 2)) |> print()
big_models |> mutate(across(c(est_pct, del_pct), \(x) round(x, 2))) |> slice_max(abs(est_pct), n = 12) |> print(n = 12)
cat("DONE\n")
