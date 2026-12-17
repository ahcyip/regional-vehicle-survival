#!/usr/bin/env Rscript
# Rebuild of the "sales + MMA" files of tempo-data/preprocessing/ldv-experian from the raw Experian year-end
# files, with three repairs. These files are NOT sales: they are the vehicles of model year == file year
# (2014-2022) or model year >= file year (2023-2025) in the year-end registration file, by county, owner
# type, TEMPO class and fuel code, with counts of the make-models present (MMA).
#
#   Rscript sales_mma_rebuild.R <year>          year in 2014..2025
#
# For each year it writes, to $SALES_REBUILD_DIR/out:
#   exp_<year>_sales_and_mma_asbuilt.csv   the file re-made with the labels of the existing build (a check:
#                                          compare_<year>.csv sets it against the existing file)
#   exp_<year>_sales_and_mma_fixed.csv     the same with
#     - consistent powertrain (powertrain_fixed of the national make/model panel, reviewed kinds of change
#       only, as in pt_owner_fix_apply.R), plus, for 2014 and 2015, an ESTIMATE of the Prius Plug-in and
#       C-Max Energi that those files label as ordinary hybrids (from the 2016 file);
#     - for 2014-2016, an ESTIMATE of owner type in nine states whose files code many young vehicles as
#       organisation that later files code as individual (shares by county and vehicle class from owner_targets_by_county_cohort_class.csv);
#     - county codes from the de-duplicated lookup (2023+) or the existing files (2014-2022, city codes
#       already corrected on 2026-12-08).
# Scans a 13-110 GB file: RUN ON A KESTREL COMPUTE NODE.
suppressPackageStartupMessages({
  library(arrow); library(dplyr); library(tidyr); library(readr); library(stringr); library(purrr)
})
options(width = 220, dplyr.summarise.inform = FALSE)
Y <- as.integer(commandArgs(trailingOnly = TRUE)[1]); stopifnot(Y %in% 2014:2025)
root <- path.expand(Sys.getenv("SALES_REBUILD_DIR", "~/viod_reports/sales_rebuild"))
inp <- file.path(root, "in"); out <- file.path(root, "out"); dir.create(out, recursive = TRUE, showWarnings = FALSE)
panel_dir <- path.expand("~/viod_reports/mm_panel"); cells_dir <- path.expand("~/viod_reports/pt_owner_fix")
exp_dir <- "/projects/tempo/experian/experian"
log <- \(...) cat(format(Sys.time(), "%H:%M:%S"), Y, ..., "\n")
threads <- as.integer(Sys.getenv("PT_THREADS", "24")); set_cpu_count(threads); set_io_thread_count(threads)
footer <- "^[(][0-9]+ rows[)]"
sh <- function(cmd) suppressWarnings(system2("bash", c("-c", shQuote(cmd)), stdout = TRUE))
old_era <- Y <= 2022
plug <- c("PHEV", "BEV", "FCEV")
geo <- function(x) { u <- str_to_upper(str_squish(x)); if_else(u %in% c("DIST. OF COLUMBIA", "DISTRICT OF COLUMBIA"), "DISTRICT OF COLUMBIA", u) }

## ---- inputs --------------------------------------------------------------------------------------
dict <- read_csv(file.path(inp, if (old_era) "segment_make_model_full_dictionary_2023.csv" else "segment_make_model_full_dictionary_2026.csv"),
                 show_col_types = FALSE)
ranges <- read_csv(file.path(inp, "PHEVBEVrange_lookups_allyrs_filled.csv"), show_col_types = FALSE) |>
  summarise(avg_range_repair = mean(avg_range_repair, na.rm = TRUE), avg_rangea_repair = mean(avg_rangea_repair, na.rm = TRUE),
            .by = c(vehicle_make, vehicle_model, TEMPO_fuel_type))
fuel_table <- read_csv(file.path(inp, "viod_fuel_table.csv"), show_col_types = FALSE) |> mutate(fuel_type_group = coalesce(fuel_type_group, ""))
snap <- paste0(Y, "Q4")
panel <- if (Y == 2024) read_csv(file.path(panel_dir, "national_mm_panel_2024Q4_alt_file.csv"), show_col_types = FALSE, guess_max = 1e6) else
  read_csv(file.path(panel_dir, "national_mm_panel.csv"), show_col_types = FALSE, guess_max = 1e6) |> filter(snapshot == snap)
key_of <- \(mk, md, my, fg, ft) paste(coalesce(mk, ""), coalesce(md, ""), coalesce(as.character(my), ""), coalesce(fg, ""), coalesce(ft, ""), sep = "|")
pmap_tbl <- panel |> distinct(make_raw, model_raw, model_year, fuel_type_group, fuel_type, powertrain_fixed) |>
  mutate(key = key_of(make_raw, model_raw, model_year, fuel_type_group, fuel_type)) |> select(key, powertrain_fixed)
stopifnot(!anyDuplicated(pmap_tbl$key))
# "existing" is the file as it was before this rebuild: once the rebuilt pooled file is installed, the old one is in
# old_before_powertrain_owner_fix/
old_pooled <- file.path(exp_dir, "old_before_powertrain_owner_fix", "exp_2014_2021_sales_and_mma_by_county_and_tempo_class_and_fuel_and_range.csv")
existing_file <- if (Y <= 2021) (if (file.exists(old_pooled)) old_pooled else file.path(exp_dir, "exp_2014_2021_sales_and_mma_by_county_and_tempo_class_and_fuel_and_range.csv")) else
  if (Y == 2022) file.path(exp_dir, "exp_2022_sales_and_mma_by_county_and_tempo_class_and_fuel_and_range.csv") else
  file.path(inp, sprintf("existing_exp_%d_sales_and_mma.csv", Y))
src_tag <- sprintf("exp%02d", Y %% 100)
existing <- read_csv(existing_file, show_col_types = FALSE, col_types = cols(FIPS_5 = "c", .default = col_guess()), guess_max = 1e6) |>
  filter(data_source == src_tag)
log("existing file rows", nrow(existing), " sales", format(sum(existing$sales), big.mark = ","))

## ---- raw rows of the model years the file holds ----------------------------------------------------
my_keep <- if (old_era) as.character(Y) else as.character(Y:(Y + 2))
if (Y == 2025) {
  ds <- open_dataset("/scratch/ayip/viod_parquet") |> filter(snapshot == "2025Q4")
  nm <- names(ds); pick <- \(rx) { x <- nm[str_detect(nm, rx)]; stopifnot(length(x) == 1); x }
  cols <- c(make = pick("^make$"), model = pick("^model$"), fleet = pick("^fleet"), indorg = pick("^ind_?org"), zip = pick("^zip5$|^zip_code$"))
  ds <- ds |> select(state_name, county_name, all_of(cols), model_year, fuel_type, fuel_type_group, vehicle_count) |>
    mutate(model_year = cast(model_year, utf8()), zip = cast(zip, utf8()), avg_range = NA_character_, avg_rangea = NA_character_,
           vc = cast(vehicle_count, int64())) |> select(-vehicle_count)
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
    read_from <- file.path("/scratch/ayip", paste0("sales_rebuild_nofooter_", Y, ".csv"))
    sh(paste("LC_ALL=C grep -a -v -E", shQuote(footer), shQuote(src), ">", shQuote(read_from)))
  }
  pick <- \(opts) { x <- intersect(opts, header); stopifnot(length(x) == 1); x }
  cols <- c(make = pick(c("vehicle_make", "make")), model = pick(c("vehicle_model", "model")),
            model_year = pick(c("vehicle_model_year", "model_year")), fuel_type = pick(c("vehicle_fuel_type", "fuel_type")),
            fuel_type_group = pick(c("vehicle_fuel_type_group", "fuel_type_group")),
            fleet = pick(c("fleet_flag", "fleet_type")), indorg = pick(c("indorg_flag", "ind_org_flag", "ind_org_type")), zip = "zip_code")
  sch <- schema(map(set_names(header), \(x) utf8()))
  ds <- open_dataset(read_from, format = "csv", schema = sch, skip = 1) |>
    filter(!str_detect(state_name, footer)) |>
    mutate(vc_txt = str_trim(vehicle_count), vc = cast(if_else(str_detect(vc_txt, "^[0-9]+$"), vc_txt, NA_character_), int64())) |>
    select(state_name, county_name, all_of(cols), avg_range, avg_rangea, vc)
}
raw <- ds |>
  mutate(across(c(state_name, county_name, make, model, model_year, fuel_type, fuel_type_group, fleet, indorg, zip, avg_range, avg_rangea), str_trim)) |>
  filter(model_year %in% my_keep) |>
  # the zip code is needed only where the state is blank (the newer build then places the vehicle by zip)
  mutate(zip = if_else(coalesce(state_name, "") == "", zip, "")) |>
  group_by(state_name, county_name, zip, fleet, indorg, model_year, make, model, fuel_type, fuel_type_group, avg_range, avg_rangea) |>
  summarise(n = sum(vc, na.rm = TRUE)) |> collect() |> ungroup() |>
  mutate(across(where(is.character), \(x) na_if(x, "")))
log("raw groups", nrow(raw), " vehicles", format(sum(raw$n), big.mark = ","))
if (Y != 2025 && ragged) unlink(read_from)

## ---- labels ----------------------------------------------------------------------------------------
num <- \(x) suppressWarnings(as.numeric(x))
old_fuel <- function(ft, fg) {
  if (old_era) case_when(
    ft %in% c("Electric with Gas Generator", "Electric~Gasoline Hybrid", "Plug-in Gas/Electric Hybrid", "Plug-In Hybrid") ~ "PHEV",
    ft %in% c("Gasoline Hybrid", "Gasoline Hybrid~Gasoline", "Gasoline Hybrid~Hybrid", "Gas/Electric Hybrid", "Gasoline Hybrid~Unleaded Gas",
              "CNG~Gasoline Hybrid~Unleaded Gas", "Diesel~Gasoline Hybrid", "Hybrid") ~ "HEV",
    ft %in% c("Hydrogen Fuel Cell", "Electric~Hydrogen", "Hydrogen") ~ "FCEV",
    ft %in% c("Electric", paste0(c(24, 27, 28, 35, 60, 85, 90), "kw Electric~Electric")) ~ "BEV",
    TRUE ~ "ICEV")
  else { f <- fuel_table$fuel_tempo[match(coalesce(fg, ""), fuel_table$fuel_type_group)]
    case_when(f == "ICEV_Gasoline" ~ "ICEV", f == "HEV_Gasoline" ~ "HEV", TRUE ~ f) }
}
with_range <- function(fuel, rg, rga) {
  if (old_era) case_when(
    fuel == "PHEV" & is.na(rga) ~ "PHEV20", fuel == "PHEV" & rga < 35 ~ "PHEV20", fuel == "PHEV" & rga < 75 ~ "PHEV50", fuel == "PHEV" ~ "PHEV20",
    fuel == "BEV" & is.na(rg) ~ "BEV100", fuel == "BEV" & rg < 150 ~ "BEV100", fuel == "BEV" & rg < 250 ~ "BEV200",
    fuel == "BEV" & rg < 350 ~ "BEV300", fuel == "BEV" & rg < 450 ~ "BEV400", fuel == "BEV" ~ "BEV100", TRUE ~ fuel)
  else case_when(
    fuel == "BEV" & (is.na(rg) | rg <= 250) ~ "BEV_200", fuel == "BEV" & rg <= 350 ~ "BEV_300", fuel == "BEV" ~ "BEV_400",
    fuel == "PHEV" & (is.na(rga) | rga <= 37.5) ~ "PHEV_25", fuel == "PHEV" ~ "PHEV_50",
    fuel == "ICEV" ~ "ICEV_Gasoline", fuel == "HEV" ~ "HEV_Gasoline", TRUE ~ fuel)
}
coded <- function(d, fuel_col, suffix) {
  d |> mutate(.fuel = .data[[fuel_col]]) |>
    left_join(ranges, by = join_by(make == vehicle_make, model == vehicle_model, .fuel == TEMPO_fuel_type)) |>
    mutate(rg = num(avg_range), rga = num(avg_rangea),
           rg = if (old_era) coalesce(rg, avg_range_repair) else if (Y == 2025) round(avg_range_repair) else coalesce(rg, round(avg_range_repair)),
           rga = if (old_era) coalesce(rga, avg_rangea_repair) else if (Y == 2025) round(avg_rangea_repair) else coalesce(rga, round(avg_rangea_repair)),
           "tfr_{suffix}" := with_range(.fuel, rg, rga)) |>
    select(-.fuel, -avg_range_repair, -avg_rangea_repair, -rg, -rga)
}
ford_hybrids <- c("FORD ESCAPE", "FORD FUSION", "MERCURY MARINER", "MERCURY MILAN")
d <- raw |>
  mutate(my = as.integer(model_year), make_u = str_to_upper(make), model_u = str_to_upper(model),
         regtype = if_else(coalesce(fleet, "") == "R" & coalesce(indorg, "") == "I", "indivnonflt", "orgorflt"),
         key = key_of(make_u, model_u, model_year, fuel_type_group, fuel_type),
         fuel_old = old_fuel(fuel_type, fuel_type_group)) |>
  left_join(dict |> distinct(IHS2018MAKE, IHS2018MODEL, .keep_all = TRUE), by = join_by(make_u == IHS2018MAKE, model_u == IHS2018MODEL)) |>
  rename(cls = YipTEMPOClass) |>
  left_join(pmap_tbl, by = "key") |>
  mutate(kind = case_when(
           is.na(powertrain_fixed) | is.na(fuel_old) ~ "none",
           powertrain_fixed %in% plug & !fuel_old %in% plug & !(make_u == "MASERATI" & model_u == "228") ~ "into",
           powertrain_fixed %in% plug & fuel_old %in% plug & powertrain_fixed != fuel_old ~ "among",
           fuel_old == "PHEV" & powertrain_fixed == "HEV" & paste(make_u, model_u) %in% ford_hybrids & my <= 2012 ~ "ford",
           .default = "none"),
         fuel_new = case_when(kind %in% c("into", "among") ~ powertrain_fixed, kind == "ford" ~ "HEV", .default = fuel_old)) |>
  coded("fuel_old", "old") |> coded("fuel_new", "new")
# vehicles with a plug-in detailed fuel type but a fuel group the fuel table does not hold (2025) have no code in the
# existing build; the consistent label gives them one
d <- d |> mutate(fuel_new = if_else(is.na(fuel_old) & powertrain_fixed %in% plug, powertrain_fixed, fuel_new))
d <- bind_rows(d |> filter(!(is.na(fuel_old) & !is.na(fuel_new))), d |> filter(is.na(fuel_old) & !is.na(fuel_new)) |> select(-tfr_new) |> coded("fuel_new", "new"))
cat("\n== label changes, vehicles\n"); print(d |> filter(coalesce(tfr_old, "(none)") != coalesce(tfr_new, "(none)")) |>
  summarise(n = sum(n), .by = c(kind, tfr_old, tfr_new)) |> arrange(desc(n)) |> as.data.frame())

## ---- county code -----------------------------------------------------------------------------------
if (old_era) {
  # the older build matched cleaned county names to codes with hand-made tables; the existing file carries the result
  fips <- existing |> distinct(state_name, county_name, FIPS_5)
  stopifnot(!anyDuplicated(fips[c("state_name", "county_name")]))
  d <- d |> left_join(fips, by = join_by(state_name, county_name)) |> rename(Region = FIPS_5)
} else {
  scr <- read_csv(file.path(inp, "state_county_Region.csv"), show_col_types = FALSE, col_types = cols(.default = "c")) |>
    mutate(state_name = if_else(state_name %in% c("Dist. Of Columbia", "District Of Columbia"), "District of Columbia", state_name))
  stopifnot(!anyDuplicated(scr[c("state_name", "county_name")]))
  czr <- read_csv(file.path(inp, "county_zip_Region.csv"), show_col_types = FALSE, col_types = cols(.default = "c")) |>
    filter(!is.na(Region)) |> mutate(zipn = as.numeric(zip_code), st_fips = str_sub(Region, 1, 2)) |>
    left_join(tidycensus::fips_codes |> distinct(state_code, state_name) |> rename(st_fips = state_code, state_real = state_name), by = "st_fips") |>
    select(county_name, zipn, Region_zip = Region, state_real)
  d <- d |> mutate(state_name = if_else(state_name %in% c("Dist. Of Columbia", "District Of Columbia"), "District of Columbia", state_name)) |>
    left_join(scr, by = join_by(state_name, county_name)) |>
    mutate(zipn = num(zip)) |>
    left_join(czr, by = join_by(county_name, zipn), relationship = "many-to-many", na_matches = "never") |>
    mutate(use_zip = is.na(state_name) & !is.na(Region_zip),
           Region = coalesce(Region, if_else(is.na(state_name), Region_zip, NA_character_)),
           state_name = if_else(is.na(state_name), state_real, state_name)) |>
    select(-zipn, -Region_zip, -state_real, -use_zip)
}
cat("\n== vehicles without a class:", sum(d$n[is.na(d$cls)]), "  without a county code:", sum(d$n[is.na(d$Region)]), "\n")

## ---- the table, in the definition of each build ------------------------------------------------------
tech_cols <- function(x) x |>
  mutate(Tech = case_when(str_detect(tempo_fuel_type_with_range, "PHEV") ~ "PHEV", str_detect(tempo_fuel_type_with_range, "BEV") ~ "BEV",
                          tempo_fuel_type_with_range %in% c("ICEV", "HEV", "ICEV_Gasoline", "HEV_Gasoline") ~ "ICEV_Gasoline",
                          TRUE ~ tempo_fuel_type_with_range),
         Tech2 = case_when(Tech %in% c("ICEV", "HEV", "ICEV_Gasoline", "HEV_Gasoline") ~ "ICEV", Tech %in% c("PHEV", "FCEV") ~ "PHEV", Tech == "BEV" ~ "BEV"),
         Tech3 = if_else(str_detect(coalesce(Tech2, ""), "PHEV|BEV|FCEV"), "ZEV", "CONV"))
# x: one row per raw group with columns Region, state_name, county_name, regtype, cls, tfr, make_u, model_u, make, model, fuel_type, avg_range, avg_rangea, n
build <- function(x) {
  x <- x |> filter(n > 0)
  if (old_era) {
    # process_fn.R: rows are state x county x owner x make x model x fuel type x range (zips and, here, the one model year lumped);
    # county MMA counts those rows, state and national MMA count distinct make-models; rows without a county code are
    # dropped afterwards (process_experian_sales_for_tempo.Rmd), so the state and national counts include them
    x <- x |> summarise(n = sum(n), .by = c(Region, state_name, county_name, regtype, cls, tfr, make, model, make_u, model_u, fuel_type, avg_range, avg_rangea))
    cty <- x |> summarise(county_mma = n(), sales = sum(n), .by = c(Region, state_name, county_name, regtype, cls, tfr))
    stm <- x |> distinct(state_name, cls, tfr, make_u, model_u) |> count(state_name, cls, tfr, name = "state_mma")
    nat <- x |> distinct(cls, tfr, make_u, model_u) |> count(cls, tfr, name = "national_mma")
    res <- cty |> left_join(stm, by = join_by(state_name, cls, tfr)) |> left_join(nat, by = join_by(cls, tfr)) |> filter(!is.na(Region))
    if (Y <= 2021) res <- res |> filter(!is.na(cls))
    universe <- existing |> distinct(FIPS_5, state_name, county_name)
    res <- res |> rename(FIPS_5 = Region, yip_tempo_class = cls, tempo_fuel_type_with_range = tfr) |>
      semi_join(universe, by = join_by(FIPS_5, state_name, county_name))
    res <- universe |> cross_join(existing |> distinct(regtype)) |> cross_join(existing |> distinct(yip_tempo_class)) |>
      cross_join(existing |> distinct(tempo_fuel_type_with_range)) |>
      full_join(res, by = join_by(FIPS_5, state_name, county_name, regtype, yip_tempo_class, tempo_fuel_type_with_range)) |>
      mutate(across(c(county_mma, state_mma, national_mma, sales), \(v) coalesce(v, 0)))
  } else {
    # viod_processing.qmd: vehicles without a class or county code are dropped first; every MMA counts distinct make-models
    x <- x |> filter(!is.na(cls), !is.na(Region)) |>
      summarise(n = sum(n), .by = c(Region, state_name, county_name, regtype, cls, tfr, make_u, model_u))
    cty <- x |> summarise(county_mma = n(), sales = sum(n), .by = c(Region, state_name, county_name, regtype, cls, tfr))
    stm <- x |> distinct(state_name, cls, tfr, make_u, model_u) |> count(state_name, cls, tfr, name = "state_mma")
    nat <- x |> distinct(cls, tfr, make_u, model_u) |> count(cls, tfr, name = "national_mma")
    res <- cty |> left_join(stm, by = join_by(state_name, cls, tfr)) |> left_join(nat, by = join_by(cls, tfr)) |>
      rename(FIPS_5 = Region, yip_tempo_class = cls, tempo_fuel_type_with_range = tfr)
  }
  res |> tech_cols() |> mutate(data_source = src_tag) |>
    select(data_source, FIPS_5, state_name, county_name, regtype, yip_tempo_class, tempo_fuel_type_with_range, Tech, Tech2, Tech3,
           county_mma, state_mma, national_mma, sales) |>
    arrange(FIPS_5, state_name, county_name, regtype, yip_tempo_class, tempo_fuel_type_with_range)
}

## ---- 1. as built: must reproduce the existing file --------------------------------------------------
asbuilt <- build(d |> mutate(tfr = tfr_old) |> filter(!is.na(tfr)))
write_csv(asbuilt, file.path(out, sprintf("exp_%d_sales_and_mma_asbuilt.csv", Y)))
keys <- c("FIPS_5", "state_name", "county_name", "regtype", "yip_tempo_class", "tempo_fuel_type_with_range")
cmp <- full_join(existing |> select(all_of(keys), county_mma, state_mma, national_mma, sales),
                 asbuilt |> select(all_of(keys), county_mma, state_mma, national_mma, sales), by = keys, suffix = c("_e", "_r")) |>
  mutate(across(matches("_[er]$"), \(v) coalesce(v, 0)))
rep <- tibble(year = Y, existing_sales = sum(cmp$sales_e), rebuilt_sales = sum(cmp$sales_r), abs_diff_sales = sum(abs(cmp$sales_e - cmp$sales_r)),
              rows = nrow(cmp), rows_sales_differ = sum(cmp$sales_e != cmp$sales_r), rows_county_mma_differ = sum(cmp$county_mma_e != cmp$county_mma_r),
              rows_state_mma_differ = sum(cmp$state_mma_e != cmp$state_mma_r), rows_national_mma_differ = sum(cmp$national_mma_e != cmp$national_mma_r))
cat("\n== as-built rebuild against the existing file\n"); print(as.data.frame(rep))
write_csv(rep, file.path(out, sprintf("compare_%d.csv", Y)))
write_csv(cmp |> filter(sales_e != sales_r | county_mma_e != county_mma_r) |> arrange(desc(abs(sales_e - sales_r))) |> head(5000),
          file.path(out, sprintf("compare_rows_%d.csv", Y)))

## ---- 2. repairs -------------------------------------------------------------------------------------
x <- d |> mutate(tfr = tfr_new) |> filter(!is.na(tfr)) |>
  select(Region, state_name, county_name, regtype, cls, tfr, fuel_new, make, model, make_u, model_u, fuel_type, avg_range, avg_rangea, my, n)
moves <- list()
# 2a. ESTIMATE: Prius Plug-in and C-Max Energi labelled as ordinary hybrids in the 2014 and 2015 files
if (Y %in% 2014:2015) {
  unl <- tribble(~make_u, ~model_u, "TOYOTA", "PRIUS", "FORD", "C-MAX")
  pn <- read_csv(file.path(panel_dir, "national_mm_panel.csv"), show_col_types = FALSE, guess_max = 1e6) |>
    filter(snapshot %in% c(snap, "2016Q4")) |> rename(make_u = make_raw, model_u = model_raw) |> semi_join(unl, by = join_by(make_u, model_u)) |>
    summarise(n = sum(vehicles), .by = c(snapshot, make_u, model_u, model_year)) |> pivot_wider(names_from = snapshot, values_from = n, values_fill = 0)
  ratio <- pn |> transmute(make_u, model_u, my = model_year, r = pmin(1.2, .data[[snap]] / `2016Q4`))
  c16 <- read_csv(file.path(cells_dir, "ev_2016.csv"), show_col_types = FALSE, col_types = cols(.default = "c", vehicles = "d")) |>
    mutate(my = as.integer(model_year), make_u = str_to_upper(str_squish(make)), model_u = str_to_upper(str_squish(model)),
           regtype = if_else(coalesce(fleet, "") == "R" & coalesce(indorg, "") == "I", "indivnonflt", "orgorflt")) |>
    filter(fuel_new == "PHEV", my == Y) |> semi_join(unl, by = join_by(make_u, model_u)) |>
    summarise(n16 = sum(vehicles), .by = c(state_name, county_name, regtype, my, make_u, model_u, tfr_new)) |>
    inner_join(ratio, by = join_by(make_u, model_u, my)) |>
    mutate(exact = n16 * r, base = floor(exact + 1e-9)) |>
    mutate(extra = as.integer(row_number(desc(exact - base)) <= round(sum(exact)) - sum(base)), .by = c(state_name, my, make_u, model_u)) |>
    transmute(st = geo(state_name), co = geo(county_name), regtype, make_u, model_u, tfr_to = tfr_new, want = base + extra) |> filter(want > 0)
  x <- x |> mutate(st = geo(state_name), co = geo(county_name), id = row_number())
  srcr <- x |> filter(fuel_new == "HEV") |> inner_join(c16, by = join_by(st, co, regtype, make_u, model_u)) |>
    mutate(AV = sum(n), .by = c(st, co, regtype, make_u, model_u)) |>
    mutate(exact = pmin(want, AV) * n / AV, base = floor(exact + 1e-9)) |>
    mutate(extra = as.integer(row_number(desc(exact - base)) <= round(sum(exact)) - sum(base)), .by = c(st, co, regtype, make_u, model_u)) |>
    mutate(mv = pmin(n, base + extra))
  moves$backcast <- tibble(year = Y, repair = "backcast plug-in hybrids (estimate)", wanted = sum(c16$want), moved = sum(srcr$mv))
  x <- bind_rows(x |> filter(!id %in% srcr$id),
                 srcr |> mutate(n = n - mv) |> select(all_of(names(x))),
                 srcr |> filter(mv > 0) |> mutate(n = mv, tfr = tfr_to, fuel_new = "PHEV") |> select(all_of(names(x)))) |>
    select(-st, -co, -id)
}
# 2b. ESTIMATE: owner type in the 2014-2016 files of nine states
if (Y %in% 2014:2016) {
  # shares by county and vehicle class (owner_targets_class() of pt_owner_fix_apply.R, model year == file year); a class
  # this build has that the stock files do not uses the county's share for all classes
  tg_all <- read_csv(file.path(inp, "owner_targets_by_county_cohort.csv"), show_col_types = FALSE) |>
    filter(year == Y, my == Y) |> select(state_name, county_name, frac_all = frac)
  tg_cls <- read_csv(file.path(inp, "owner_targets_by_county_cohort_class.csv"), show_col_types = FALSE) |>
    filter(year == Y, my == Y) |> select(state_name, county_name, cls_key = cls, frac_cls = frac)
  x <- x |> mutate(id = row_number())
  srcr <- x |> filter(regtype == "orgorflt", n > 0) |> mutate(cls_key = coalesce(cls, "(none)")) |>
    left_join(tg_cls, by = join_by(state_name, county_name, cls_key)) |> left_join(tg_all, by = join_by(state_name, county_name)) |>
    mutate(frac = coalesce(frac_cls, frac_all, 0)) |> filter(frac > 0) |>
    mutate(exact = n * frac, base = floor(exact + 1e-9)) |>
    mutate(extra = as.integer(row_number(desc(exact - base)) <= round(sum(exact)) - sum(base)), .by = c(state_name, county_name, cls_key)) |>
    mutate(mv = pmin(n, base + extra))
  cat("\n== owner estimate: organisation vehicles re-coded, by class, and how many used the all-class share\n")
  print(srcr |> summarise(moved = sum(mv), with_all_class_share = sum(mv[is.na(frac_cls)]), .by = cls_key) |> as.data.frame())
  moves$owner <- srcr |> summarise(moved = sum(mv), wanted = round(sum(exact)), .by = state_name) |>
    mutate(year = Y, repair = paste("owner type (estimate):", state_name)) |> select(year, repair, wanted, moved)
  x <- bind_rows(x |> filter(!id %in% srcr$id),
                 srcr |> mutate(n = n - mv) |> select(all_of(names(x))),
                 srcr |> filter(mv > 0) |> mutate(n = mv, regtype = "indivnonflt") |> select(all_of(names(x)))) |> select(-id)
}
fixed <- build(x)
write_csv(fixed, file.path(out, sprintf("exp_%d_sales_and_mma_fixed.csv", Y)))
mv <- bind_rows(moves); if (nrow(mv)) { cat("\n== estimated moves\n"); print(as.data.frame(mv)); write_csv(mv, file.path(out, sprintf("moves_%d.csv", Y))) }
sm <- \(t, lab) t |> summarise(sales = sum(sales), .by = c(regtype, Tech)) |> mutate(version = lab)
cat("\n== vehicles by owner type and powertrain: existing, as built, fixed\n")
print(bind_rows(sm(existing, "existing"), sm(asbuilt, "asbuilt"), sm(fixed, "fixed")) |> pivot_wider(names_from = version, values_from = sales, values_fill = 0) |>
        arrange(regtype, Tech) |> as.data.frame())
cat("total as built", sum(asbuilt$sales), " fixed", sum(fixed$sales), "\n")
log("done; fixed rows", nrow(fixed), " sales", format(sum(fixed$sales), big.mark = ","))
file.create(file.path(out, sprintf("_SUCCESS_%d", Y)))
