#!/usr/bin/env Rscript
# County-level tables from one raw Experian year-end file, for two repairs of the
# interim stock files (exp_<year>_stock_interim.csv):
#
#   owner_<Y>.csv  every vehicle: state x county x fleet flag x ind/org flag x model year
#                  (to study the owner-type coding step in the 2017 file)
#   ev_<Y>.csv     vehicles that are plug-in or fuel-cell under the label the interim build
#                  used OR under the consistent powertrain of the national make/model panel
#                  (powertrain_fixed in national_mm_panel.csv): state x county x flags x
#                  model year x make x model x old code x new code
#
#   Rscript pt_owner_cells.R <year>     year in 2014..2025
#
# Scans a 13-37 GB file: RUN ON A KESTREL COMPUTE NODE, never a login node.
# Sources: 2014-2023 year-end CSVs in /scratch/ayip; 2024 = the true 2024 Q4 file
# (NREL_EVD_US_ZipCode_2024Q4, the file behind exp_2024_stock_interim_alt_file.csv);
# 2025 = Parquet copy of 2025Q4.

suppressPackageStartupMessages({
  library(arrow); library(dplyr); library(tidyr); library(readr); library(stringr); library(purrr)
})
args <- commandArgs(trailingOnly = TRUE)
Y <- as.integer(args[1]); stopifnot(Y %in% 2014:2025)
out <- path.expand(Sys.getenv("PT_OWNER_DIR", "~/viod_reports/pt_owner_fix"))
dir.create(out, recursive = TRUE, showWarnings = FALSE)
panel_dir <- path.expand(Sys.getenv("MM_PANEL_DIR", "~/viod_reports/mm_panel"))
repo_ldv  <- "/projects/tempo/tempo-data/preprocessing/ldv-experian"
log <- \(...) cat(format(Sys.time(), "%H:%M:%S"), Y, ..., "\n")
threads <- as.integer(Sys.getenv("PT_THREADS", "24")); set_cpu_count(threads); set_io_thread_count(threads)
footer <- "^[(][0-9]+ rows[)]"
sh <- function(cmd) suppressWarnings(system2("bash", c("-c", shQuote(cmd)), stdout = TRUE))

## ---- panel: consistent powertrain by raw key ---------------------------------------------
snap <- paste0(Y, "Q4")
panel <- if (Y == 2024) {
  read_csv(file.path(panel_dir, "national_mm_panel_2024Q4_alt_file.csv"), show_col_types = FALSE, guess_max = 1e6)
} else {
  read_csv(file.path(panel_dir, "national_mm_panel.csv"), show_col_types = FALSE, guess_max = 1e6) |> filter(snapshot == snap)
}
stopifnot(nrow(panel) > 0)
plug <- c("PHEV", "BEV", "FCEV")
key_of <- \(mk, md, my, fg, ft) paste(coalesce(mk, ""), coalesce(md, ""), coalesce(as.character(my), ""), coalesce(fg, ""), coalesce(ft, ""), sep = "|")
pmap_tbl <- panel |>
  summarise(vehicles_panel = sum(vehicles), .by = c(make_raw, model_raw, model_year, fuel_type_group, fuel_type, powertrain, powertrain_fixed)) |>
  mutate(key = key_of(make_raw, model_raw, model_year, fuel_type_group, fuel_type))
stopifnot(!anyDuplicated(pmap_tbl$key))
plug_keys <- pmap_tbl |> filter(powertrain %in% plug | powertrain_fixed %in% plug) |> pull(key)
log("panel keys", nrow(pmap_tbl), " plug-in keys", length(plug_keys))

## ---- open the raw file with canonical column names -----------------------------------------
if (Y == 2025) {
  ds <- open_dataset("/scratch/ayip/viod_parquet") |> filter(snapshot == "2025Q4")
  nm <- names(ds)
  pick <- \(rx) { x <- nm[str_detect(nm, rx)]; stopifnot(length(x) == 1); x }
  cols <- c(make = pick("^make$"), model = pick("^model$"), fleet = pick("^fleet"), indorg = pick("^ind_?org"))
  ds <- ds |> select(state_name, county_name, all_of(cols), model_year, fuel_type, fuel_type_group, vehicle_count) |>
    mutate(model_year = cast(model_year, utf8()), avg_range = NA_character_, avg_rangea = NA_character_,
           vc = cast(vehicle_count, int64())) |> select(-vehicle_count)
  csv_lines <- NA
} else {
  src <- if (Y <= 2020) sprintf("/scratch/ayip/NREL_EVD_US_%dQ4_with_fuel_economy_data.csv", Y) else
    sprintf("/scratch/ayip/NREL_EVD_US_ZipCode_%dQ4_with_fuel_economy_data.csv", Y)
  stopifnot(file.exists(src))
  header_line <- readLines(src, n = 1); header <- str_split_1(header_line, fixed(","))
  footer_lines <- sh(paste("LC_ALL=C grep -n -a -E", shQuote(footer), shQuote(src)))
  n_sep <- str_count(header_line, fixed(","))
  ragged <- length(footer_lines) > 0 && any(str_count(str_remove(footer_lines, "^[0-9]+:"), fixed(",")) != n_sep)
  read_from <- src
  if (ragged) {
    read_from <- file.path("/scratch/ayip", paste0("pt_owner_nofooter_", Y, ".csv"))
    log("ragged footer: writing a copy without it")
    sh(paste("LC_ALL=C grep -a -v -E", shQuote(footer), shQuote(src), ">", shQuote(read_from)))
  }
  pick <- \(opts) { x <- intersect(opts, header); stopifnot(length(x) == 1); x }
  cols <- c(make = pick(c("vehicle_make", "make")), model = pick(c("vehicle_model", "model")),
            model_year = pick(c("vehicle_model_year", "model_year")),
            fuel_type = pick(c("vehicle_fuel_type", "fuel_type")),
            fuel_type_group = pick(c("vehicle_fuel_type_group", "fuel_type_group")),
            fleet = pick(c("fleet_flag", "fleet_type")), indorg = pick(c("indorg_flag", "ind_org_flag", "ind_org_type")))
  log("columns:", paste(names(cols), cols, sep = "=", collapse = " "))
  sch <- schema(map(set_names(header), \(x) utf8()))
  ds <- open_dataset(read_from, format = "csv", schema = sch, skip = 1) |>
    filter(!str_detect(state_name, footer)) |>
    mutate(vc_txt = str_trim(vehicle_count),
           vc = cast(if_else(str_detect(vc_txt, "^[0-9]+$"), vc_txt, NA_character_), int64())) |>
    select(state_name, county_name, all_of(cols), avg_range, avg_rangea, vc)
}
ds <- ds |> mutate(across(c(state_name, county_name, make, model, model_year, fuel_type, fuel_type_group, fleet, indorg), str_trim))

## ---- 1. owner flags, every vehicle ----------------------------------------------------------
log("pass 1: owner flags")
owner <- ds |> group_by(state_name, county_name, fleet, indorg, model_year) |>
  summarise(vehicles = sum(vc, na.rm = TRUE)) |> collect() |> ungroup()
log("owner rows", nrow(owner), " vehicles", format(sum(owner$vehicles), big.mark = ","))
write_csv(owner, file.path(out, sprintf("owner_%d.csv", Y)), na = "")

## ---- 2. plug-in / fuel-cell vehicles under either labelling --------------------------------
log("pass 2: plug-in and fuel-cell rows")
ev <- ds |>
  mutate(ftl = str_to_lower(coalesce(fuel_type, "")), fgl = str_to_lower(coalesce(fuel_type_group, "")),
         key = paste(str_to_upper(coalesce(make, "")), str_to_upper(coalesce(model, "")), coalesce(model_year, ""),
                     coalesce(fuel_type_group, ""), coalesce(fuel_type, ""), sep = "|"),
         plug_label = str_detect(ftl, "plug|hydrogen|gas generator") | ftl == "electric" | str_detect(ftl, "electric~electric$") |
           ftl == "electric~gasoline hybrid" | fgl %in% c("electric", "electric plug in/gas", "hydrogen fuel cell")) |>
  filter(plug_label | key %in% plug_keys) |>
  group_by(state_name, county_name, fleet, indorg, model_year, make, model, fuel_type, fuel_type_group, avg_range, avg_rangea, key) |>
  summarise(vehicles = sum(vc, na.rm = TRUE)) |> collect() |> ungroup()
log("ev rows", nrow(ev), " vehicles", format(sum(ev$vehicles), big.mark = ","))

## ---- labels: as the interim build made them, and consistent ---------------------------------
ranges <- read_csv(file.path(repo_ldv, "PHEVBEVrange_lookups_allyrs_filled.csv"), show_col_types = FALSE) |>
  summarise(avg_range_repair = mean(avg_range_repair, na.rm = TRUE), avg_rangea_repair = mean(avg_rangea_repair, na.rm = TRUE),
            .by = c(vehicle_make, vehicle_model, TEMPO_fuel_type))
fuel_table <- read_csv(file.path(repo_ldv, "viod_fuel_table.csv"), show_col_types = FALSE) |>
  mutate(fuel_type_group = coalesce(fuel_type_group, ""))
num <- \(x) suppressWarnings(as.numeric(x))

# fuel as the interim build labelled it: 2014-2022 from the detailed fuel type (process_fn.R),
# 2023+ from the fuel type group (viod_fuel_table.csv)
old_fuel <- function(ft, fg) {
  if (Y <= 2022) case_when(
    ft %in% c("Electric with Gas Generator", "Electric~Gasoline Hybrid", "Plug-in Gas/Electric Hybrid", "Plug-In Hybrid") ~ "PHEV",
    ft %in% c("Gasoline Hybrid", "Gasoline Hybrid~Gasoline", "Gasoline Hybrid~Hybrid", "Gas/Electric Hybrid", "Gasoline Hybrid~Unleaded Gas",
              "CNG~Gasoline Hybrid~Unleaded Gas", "Diesel~Gasoline Hybrid", "Hybrid") ~ "HEV",
    ft %in% c("Hydrogen Fuel Cell", "Electric~Hydrogen", "Hydrogen") ~ "FCEV",
    ft %in% c("Electric", paste0(c(24, 27, 28, 35, 60, 85, 90), "kw Electric~Electric")) ~ "BEV",
    TRUE ~ "ICEV")
  else {
    f <- fuel_table$fuel_tempo[match(coalesce(fg, ""), fuel_table$fuel_type_group)]
    case_when(f == "ICEV_Gasoline" ~ "ICEV", f == "HEV_Gasoline" ~ "HEV", TRUE ~ f)
  }
}
# fuel code with range, in the naming of the interim file of that year
with_range <- function(fuel, rg, rga) {
  if (Y <= 2022) case_when(
    fuel == "PHEV" & is.na(rga) ~ "PHEV20", fuel == "PHEV" & rga < 35 ~ "PHEV20", fuel == "PHEV" & rga < 75 ~ "PHEV50", fuel == "PHEV" ~ "PHEV20",
    fuel == "BEV" & is.na(rg) ~ "BEV100", fuel == "BEV" & rg < 150 ~ "BEV100", fuel == "BEV" & rg < 250 ~ "BEV200",
    fuel == "BEV" & rg < 350 ~ "BEV300", fuel == "BEV" & rg < 450 ~ "BEV400", fuel == "BEV" ~ "BEV100",
    TRUE ~ fuel)
  else case_when(
    fuel == "BEV" & (is.na(rg) | rg <= 250) ~ "BEV_200", fuel == "BEV" & rg <= 350 ~ "BEV_300", fuel == "BEV" ~ "BEV_400",
    fuel == "PHEV" & (is.na(rga) | rga <= 37.5) ~ "PHEV_25", fuel == "PHEV" ~ "PHEV_50",
    fuel == "ICEV" ~ "ICEV_Gasoline", fuel == "HEV" ~ "HEV_Gasoline", TRUE ~ fuel)
}
coded <- function(d, fuel_col, suffix) {
  d |> mutate(.fuel = .data[[fuel_col]]) |>
    left_join(ranges, by = join_by(make == vehicle_make, model == vehicle_model, .fuel == TEMPO_fuel_type)) |>
    mutate(rg = num(avg_range), rga = num(avg_rangea),
           # 2014-2022: the file's own range, repaired only when missing; 2025 has no range in the file
           rg = if (Y <= 2022) coalesce(rg, avg_range_repair) else if (Y == 2025) round(avg_range_repair) else coalesce(rg, round(avg_range_repair)),
           rga = if (Y <= 2022) coalesce(rga, avg_rangea_repair) else if (Y == 2025) round(avg_rangea_repair) else coalesce(rga, round(avg_rangea_repair)),
           "tfr_{suffix}" := with_range(.fuel, rg, rga)) |>
    select(-.fuel, -avg_range_repair, -avg_rangea_repair, -rg, -rga)
}
ev <- ev |>
  left_join(pmap_tbl |> select(key, powertrain, powertrain_fixed), by = "key") |>
  mutate(fuel_old = old_fuel(fuel_type, fuel_type_group),
         in_panel = !is.na(powertrain_fixed),
         # consistent fuel: the panel's where it says plug-in / fuel cell, or where it moves a
         # plug-in label to something else; hybrids and gasoline keep the interim label
         fuel_new = case_when(!in_panel ~ fuel_old,
                              powertrain_fixed %in% plug ~ powertrain_fixed,
                              fuel_old %in% plug & powertrain_fixed == "HEV" ~ "HEV",
                              fuel_old %in% plug ~ "ICEV",
                              TRUE ~ fuel_old)) |>
  coded("fuel_old", "old") |> coded("fuel_new", "new")
cat("\n== not matched to the panel:", sum(ev$vehicles[!ev$in_panel]), "vehicles\n")
cat("\n== old label x consistent label, vehicles\n")
print(ev |> summarise(vehicles = sum(vehicles), .by = c(fuel_old, fuel_new)) |> arrange(fuel_old, fuel_new) |> as.data.frame())
cat("\n== largest changes by make and model\n")
print(ev |> filter(tfr_old != tfr_new) |> summarise(vehicles = sum(vehicles), .by = c(make, model, tfr_old, tfr_new)) |>
        arrange(desc(vehicles)) |> head(40) |> as.data.frame())
res <- ev |>
  summarise(vehicles = sum(vehicles),
            .by = c(state_name, county_name, fleet, indorg, model_year, make, model, fuel_old, fuel_new, tfr_old, tfr_new))
write_csv(res, file.path(out, sprintf("ev_%d.csv", Y)), na = "")
log("done: ev groups", nrow(res), " changed vehicles", format(sum(res$vehicles[res$tfr_old != res$tfr_new]), big.mark = ","))
if (Y != 2025 && exists("ragged") && ragged) unlink(read_from)
file.create(file.path(out, sprintf("_SUCCESS_%d", Y)))
