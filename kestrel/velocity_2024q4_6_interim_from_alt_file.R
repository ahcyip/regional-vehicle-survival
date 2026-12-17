# Year-end 2024 interim stock file (state x county x owner x class x model year x fuel) built directly from the
# alternative 2024 Q4 file (NREL_EVD_US_ZipCode_2024Q4_with_fuel_economy_data.csv, received 2026-12-07; the same snapshot
# as the Velocity 2024 Q4 extract, with make and model). Replaces exp_2024_stock_interim_velocity.csv, which had to
# estimate the class split, as the year-end 2024 input of survival.qmd (snapshot_2024 <- "alt_file").
#
# Usage (from the repo root; runs on a laptop, step 2 scans the 37 GB CSV with DuckDB in about 5 minutes):
#   Rscript kestrel/velocity_2024q4_6_interim_from_alt_file.R <csv>          # build, check, write to the working folder
#   Rscript kestrel/velocity_2024q4_6_interim_from_alt_file.R <csv> write    # also copy it beside the other interim files
# Step 2 is skipped when its output exists.
#
# The steps are those that built the delivered 2023-2025 interim files (tempo-data,
# preprocessing/ldv-experian/viod_processing.qmd, "Preparing data for survival analysis"), with the same lookup files:
#   - class: make/model dictionary (segment_make_model_full_dictionary_2026.csv), then the renamed-model list
#     (data/raw/class_name_overrides.csv) applied by name and model year. The other interim files got that list as a
#     repair after the fact (kestrel/rename_fix_apply.R); here it is applied to each name directly.
#   - fuel: viod_fuel_table.csv; electric range from the file's own avg_range / avg_rangea, else the range lookup.
#   - county code: state_county_Region.csv (corrected 2026-11-19, so no county is counted twice).
#   - owner: registered to an individual and not a fleet = "indivnonflt", else "orgorflt".
#   - "Unassigned" counties are dropped, as in the delivered build.
# Differences forced by the file: it writes combined names without their tilde ("CapriceImpala", "Flex FuelGasoline"),
# restored here from the names the make/model panel holds, and spells one model differently ("ID.Buzz" for "ID. Buzz"); it has no vehicles without a state, so the zip-based state
# repair is not needed; it holds model year 0 and model years before 1967, which no other interim file has (dropped).
suppressPackageStartupMessages({library(tidyverse); library(DBI); library(duckdb)})
options(width = 220)
args <- commandArgs(trailingOnly = TRUE)
csv <- args[1]; install <- "write" %in% args
A <- "analysis/exp2024_compare"; P <- "analysis/viod/mm_panel"; W <- "analysis/vel2024q4"
T <- "c:/users/ayip/documents/github/tempo-data/preprocessing/ldv-experian"
I <- "C:/Users/ayip/OneDrive - NREL (1)/from eagle/experian/"
cells_file <- file.path(W, "alt_file_interim_cells.csv")
out_file <- file.path(W, "exp_2024_stock_interim_alt_file.csv")
rd <- \(f, ...) read_csv(f, show_col_types = FALSE, guess_max = 2e6, ...)

## 1. lookups, keyed on the names exactly as the file writes them ------------------------------------------------------
mm <- rd(file.path(A, "evd_2024Q4alt_mm_fuel.csv"), trim_ws = FALSE, na = "",
         col_types = cols(make = "c", model = "c", model_year = "i", fuel_type_group = "c", fuel_type = "c", vehicles = "d", n_rows = "d"))
panel <- rd(file.path(P, "national_mm_panel.csv"),
            col_types = cols(snapshot = "c", snap_time = "d", make = "c", model = "c", make_raw = "c", model_raw = "c", model_year = "i",
                             fuel_type_group = "c", fuel_type = "c", powertrain = "c", powertrain_fixed = "c", vehicles = "d"))
recent <- panel |> filter(snapshot >= "2021Q4")
strip <- \(x) str_remove_all(x, "~")
restore <- function(x, known, by = NULL) {   # as in velocity_2024q4_5_mm_from_alt_file.R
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

dict <- rd(file.path(T, "segment_make_model_full_dictionary_2026.csv")) |> filter(!is.na(IHS2018MODEL))
stopifnot(nrow(dict) == nrow(distinct(dict, IHS2018MAKE, IHS2018MODEL)))
over <- rd("data/raw/class_name_overrides.csv") |>
  transmute(make_u = make_raw, model_u = model_raw, to = class, my_from = coalesce(model_year_from, -Inf), my_to = coalesce(model_year_to, Inf))

keys <- mm |> summarise(vehicles = sum(vehicles), .by = c(make, model, model_year)) |>
  mutate(make_u = str_to_upper(str_squish(make)), model_u0 = str_to_upper(str_squish(model)),
         model_u = restore(tibble(make_raw = make_u, value = model_u0), recent |> transmute(make_raw, value = model_raw, vehicles), by = "make_raw"),
         model_u = respell(tibble(make_raw = make_u, value = model_u), recent |> transmute(make_raw, value = model_raw, vehicles))) |>
  left_join(dict, by = join_by(make_u == IHS2018MAKE, model_u == IHS2018MODEL)) |>
  left_join(over, by = join_by(make_u, model_u, model_year >= my_from, model_year <= my_to)) |>
  mutate(class = coalesce(to, YipTEMPOClass))
stopifnot(nrow(keys) == nrow(distinct(keys, make, model, model_year)))
cat("== class lookup: make x model x model-year keys", nrow(keys), "\n")
keys |> summarise(names_restored = sum(vehicles[coalesce(model_u != model_u0, FALSE)]),
                  class_from_list = sum(vehicles[!is.na(to)]), list_changes_class = sum(vehicles[!is.na(to) & coalesce(to != YipTEMPOClass, TRUE)]),
                  no_class = sum(vehicles[is.na(class)]), all_vehicles = sum(vehicles)) |> print()
cat("largest names without a class:\n")
keys |> filter(is.na(class)) |> summarise(vehicles = sum(vehicles), .by = c(make_u, model_u)) |> arrange(desc(vehicles)) |> print(n = 8)

fuel_table <- rd(file.path(T, "viod_fuel_table.csv"), na = character()) |> rename(fg_restored = fuel_type_group)
fuels <- mm |> summarise(vehicles = sum(vehicles), .by = fuel_type_group) |>
  mutate(fg_restored = coalesce(restore(tibble(value = fuel_type_group), recent |> transmute(value = fuel_type_group, vehicles)), "")) |>
  left_join(fuel_table, by = join_by(fg_restored))
cat("\n== fuel groups\n"); print(as.data.frame(fuels |> arrange(desc(vehicles))))
stopifnot(!anyNA(fuels$fuel_tempo))

ranges <- rd(file.path(T, "PHEVBEVrange_lookups_allyrs_filled.csv")) |>
  summarise(avg_range_repair = mean(avg_range_repair, na.rm = TRUE), avg_rangea_repair = mean(avg_rangea_repair, na.rm = TRUE),
            .by = c(vehicle_make, vehicle_model, TEMPO_fuel_type)) |>
  mutate(across(ends_with("repair"), \(x) if_else(is.nan(x), NA_real_, round(x))))
regions <- rd(file.path(T, "state_county_Region.csv"), col_types = cols(Region = "c")) |>
  mutate(state_name = if_else(state_name %in% c("Dist. Of Columbia", "District Of Columbia"), "District of Columbia", state_name))
stopifnot(nrow(regions) == nrow(distinct(regions, state_name, county_name)))

## 2. one scan of the file ---------------------------------------------------------------------------------------------
if (!file.exists(cells_file)) {
  con <- dbConnect(duckdb())
  invisible(dbExecute(con, "SET threads = 8")); invisible(dbExecute(con, "SET memory_limit = '20GB'"))
  invisible(dbExecute(con, "SET preserve_insertion_order = false"))
  dbWriteTable(con, "k", keys |> transmute(mk = coalesce(make, ""), md = coalesce(model, ""), my = model_year, class, found = TRUE))
  dbWriteTable(con, "f", fuels |> transmute(fg = coalesce(fuel_type_group, ""), fuel_tempo))
  dbWriteTable(con, "r", ranges)
  invisible(dbExecute(con, sprintf(
    "CREATE VIEW v AS SELECT trim(state_name) AS st, trim(county_name) AS co, coalesce(trim(make), '') AS mk, coalesce(trim(model), '') AS md,
       TRY_CAST(trim(model_year) AS INTEGER) AS my, coalesce(trim(fuel_type_group), '') AS fg, trim(fleet_type) AS ft, trim(ind_org_type) AS io,
       TRY_CAST(trim(vehicle_count) AS BIGINT) AS n, TRY_CAST(trim(avg_range) AS DOUBLE) AS rg, TRY_CAST(trim(avg_rangea) AS DOUBLE) AS rga
     FROM read_csv('%s', header = true, all_varchar = true, delim = ',', quote = '\"', null_padding = true, strict_mode = false)", csv)))
  invisible(dbExecute(con, sprintf(
    "COPY (
       SELECT st AS state_name, co AS county_name, ownership, class AS YipTEMPOClass, my AS vehicle_model_year, tech_tempo,
              sum(n) AS vehicle_count, count(*) AS n_rows, sum(CASE WHEN found IS NULL THEN n ELSE 0 END) AS no_key,
              sum(CASE WHEN ft IS NULL OR io IS NULL THEN n ELSE 0 END) AS owner_blank,
              sum(CASE WHEN fuel_tempo = 'BEV' AND rg IS NULL THEN n ELSE 0 END) AS bev_range_blank,
              sum(CASE WHEN fuel_tempo = 'BEV' AND rg = 0 THEN n ELSE 0 END) AS bev_range_zero,
              sum(CASE WHEN fuel_tempo = 'PHEV' AND rga IS NULL THEN n ELSE 0 END) AS phev_range_blank,
              sum(CASE WHEN fuel_tempo = 'PHEV' AND rga = 0 THEN n ELSE 0 END) AS phev_range_zero
       FROM (
         SELECT v.st, v.co, v.my, v.n, v.ft, v.io, v.rg, v.rga, k.class, k.found, f.fuel_tempo,
                CASE WHEN v.ft = 'R' AND v.io = 'I' THEN 'indivnonflt' ELSE 'orgorflt' END AS ownership,
                CASE WHEN f.fuel_tempo = 'BEV' THEN
                       CASE WHEN coalesce(v.rg, r.avg_range_repair) IS NULL THEN 'BEV_200' WHEN coalesce(v.rg, r.avg_range_repair) <= 250 THEN 'BEV_200'
                            WHEN coalesce(v.rg, r.avg_range_repair) <= 350 THEN 'BEV_300' ELSE 'BEV_400' END
                     WHEN f.fuel_tempo = 'PHEV' THEN
                       CASE WHEN coalesce(v.rga, r.avg_rangea_repair) IS NULL THEN 'PHEV_25' WHEN coalesce(v.rga, r.avg_rangea_repair) <= 37.5 THEN 'PHEV_25' ELSE 'PHEV_50' END
                     ELSE f.fuel_tempo END AS tech_tempo
         FROM v
         LEFT JOIN k ON v.mk = k.mk AND v.md = k.md AND v.my IS NOT DISTINCT FROM k.my
         LEFT JOIN f ON v.fg = f.fg
         LEFT JOIN r ON v.mk = r.vehicle_make AND v.md = r.vehicle_model AND f.fuel_tempo = r.TEMPO_fuel_type
         WHERE v.n IS NOT NULL)
       GROUP BY ALL) TO '%s' (HEADER, DELIMITER ',')", cells_file)))
  dbDisconnect(con, shutdown = TRUE)
}
cells <- rd(cells_file, col_types = cols(state_name = "c", county_name = "c", ownership = "c", YipTEMPOClass = "c", vehicle_model_year = "i",
                                         tech_tempo = "c", .default = "d"))
cat("\n== scan: rows", sum(cells$n_rows), " vehicles", sum(cells$vehicle_count), " cells", nrow(cells), "\n")
cells |> summarise(across(c(no_key, owner_blank, bev_range_blank, bev_range_zero, phev_range_blank, phev_range_zero), sum),
                   no_fuel = sum(vehicle_count[is.na(tech_tempo)]), no_model_year = sum(vehicle_count[is.na(vehicle_model_year)])) |> print()
stopifnot(sum(cells$no_key) == 0, !anyNA(cells$tech_tempo))

## 3. the interim file -------------------------------------------------------------------------------------------------
x <- cells |> left_join(regions, by = join_by(state_name, county_name))
cat("\n== dropped, as in the other interim files (vehicles)\n")
x |> summarise(unassigned_county = sum(vehicle_count[county_name == "Unassigned"]),
               model_year_0_or_blank = sum(vehicle_count[county_name != "Unassigned" & (is.na(vehicle_model_year) | vehicle_model_year == 0)]),
               model_year_before_1967 = sum(vehicle_count[county_name != "Unassigned" & coalesce(vehicle_model_year, 0) > 0 & vehicle_model_year < 1967]),
               no_county_code = sum(vehicle_count[county_name != "Unassigned" & is.na(Region)])) |> print()
interim <- x |> filter(county_name != "Unassigned", coalesce(vehicle_model_year, 0) >= 1967) |>
  summarise(vehicle_count = sum(vehicle_count), .by = c(state_name, county_name, Region, ownership, YipTEMPOClass, vehicle_model_year, tech_tempo)) |>
  mutate(Tech = case_when(str_detect(tech_tempo, "PHEV") ~ "PHEV", str_detect(tech_tempo, "BEV") ~ "BEV",
                          tech_tempo %in% c("ICEV", "ICEV_Gasoline", "HEV", "HEV_Gasoline") ~ "ICEV_Gasoline", .default = tech_tempo),
         Tech2 = case_when(Tech %in% c("ICEV", "ICEV_Gasoline", "HEV", "HEV_Gasoline") ~ "ICEV", Tech %in% c("PHEV", "FCEV") ~ "PHEV", Tech == "BEV" ~ "BEV"),
         Tech3 = if_else(str_detect(Tech2, "PHEV|BEV|FCEV"), "ZEV", "CONV")) |>
  rename(regtype = ownership, yip_tempo_class = YipTEMPOClass, tempo_fuel_type_with_range = tech_tempo, stock = vehicle_count) |>
  arrange(state_name, county_name, regtype, yip_tempo_class, vehicle_model_year, tempo_fuel_type_with_range)
stopifnot(!anyNA(interim$Region), !anyNA(interim$Tech2))
write_csv(interim, out_file, na = "NA")
cat("\nwritten:", out_file, " rows", nrow(interim), " vehicles", sum(interim$stock), " states", n_distinct(interim$state_name), "\n")
if (install) { stopifnot(file.copy(out_file, paste0(I, "exp_2024_stock_interim_alt_file.csv"), overwrite = TRUE)); cat("copied to", I, "\n") }

## 4. checks against the two files that have stood for 2024 so far -----------------------------------------------------
doubled <- tribble(~county_name, ~Region, "Baltimore", "24510", "Baltimore City", "24005", "Saint Louis", "29510", "Saint Louis City", "29189",
                   "Bedford", "51515", "Fairfax", "51600", "Fairfax City", "51059", "Franklin", "51620", "Franklin City", "51067",
                   "Richmond", "51760", "Richmond City", "51159", "Roanoke", "51770", "Roanoke City", "51161")
old <- \(f) rd(paste0(I, f), col_types = cols(Region = "c")) |> anti_join(doubled, by = join_by(county_name, Region)) |>
  mutate(state_name = if_else(state_name == "District Of Columbia", "District of Columbia", state_name))
all3 <- bind_rows(alt = interim, velocity = old("exp_2024_stock_interim_velocity.csv"), delivered = old("exp_2024_stock_interim.csv"), .id = "file") |>
  mutate(cls = case_when(yip_tempo_class %in% c("Compact", "Midsize") ~ "Car", yip_tempo_class %in% c("SUV", "Pickup") ~ yip_tempo_class, .default = "other"),
         age = 2024 - vehicle_model_year, ageg = case_when(age < 2 ~ "a: under 2", age <= 8 ~ "b: 2-8", age <= 20 ~ "c: 9-20", .default = "d: over 20"))
wide <- \(d, ...) d |> summarise(stock = sum(stock), .by = c(file, ...)) |> pivot_wider(names_from = file, values_from = stock, values_fill = 0) |>
  mutate(alt_vs_velocity_pct = round(100 * (alt / velocity - 1), 3), alt_vs_delivered_pct = round(100 * (alt / delivered - 1), 3))
cat("\n== national totals by detailed class\n"); all3 |> wide(yip_tempo_class) |> arrange(yip_tempo_class) |> as.data.frame() |> print()
cat("\n== by class and age group\n"); all3 |> wide(cls, ageg) |> arrange(cls, ageg) |> as.data.frame() |> print()
cat("\n== by fuel code\n"); all3 |> wide(tempo_fuel_type_with_range) |> arrange(tempo_fuel_type_with_range) |> as.data.frame() |> print()
cat("\n== by owner\n"); all3 |> wide(regtype) |> as.data.frame() |> print()
sc <- all3 |> filter(cls != "other", age >= 2) |> wide(state_name, cls)
cat("\n== state x class, age 2 and over: new file against the Velocity-based file (%)\n")
sc |> summarise(n = n(), median = median(alt_vs_velocity_pct), p05 = quantile(alt_vs_velocity_pct, .05), p95 = quantile(alt_vs_velocity_pct, .95),
                min = min(alt_vs_velocity_pct), max = max(alt_vs_velocity_pct)) |> print()
sc |> arrange(desc(abs(alt_vs_velocity_pct))) |> head(15) |> as.data.frame() |> print()
st <- all3 |> filter(age >= 2) |> wide(state_name)
cat("\n== state totals, age 2 and over: largest differences from the Velocity-based file\n")
st |> arrange(desc(abs(alt_vs_velocity_pct))) |> head(10) |> as.data.frame() |> print()
cat("\n== county totals: new file against the delivered file (%)\n")
cty <- all3 |> wide(state_name, county_name)
cty |> summarise(counties = n(), only_new = sum(delivered == 0), only_delivered = sum(alt == 0), not_allocated_in_velocity = sum(alt == 0 & delivered == 0)) |> print()
cty |> filter(alt > 0, delivered > 0) |> summarise(median = median(alt_vs_delivered_pct), p01 = quantile(alt_vs_delivered_pct, .01), p99 = quantile(alt_vs_delivered_pct, .99),
                                                   min = min(alt_vs_delivered_pct), max = max(alt_vs_delivered_pct)) |> print()
cat("DONE\n")
