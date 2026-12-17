# Renamed-model class repair, step 2 of 2. Runs locally (not on Kestrel).
#
# Experian changed the names of some old trucks and SUVs between files (for example Chevrolet
# "20/2500" became "C/K20" for model years 1981-84 from the 2017 file), and the make/model
# dictionary gave the old and new names different classes. data/raw/class_name_overrides.csv
# lists the names (some for a range of model years only) and the class each one takes in every file
# year. The list covers (a) every model family whose class mix jumps between two consecutive files
# (analysis/rename_fix/scan_class_switches_detail.R), (b) since 2026-12-07, renames that cross
# model families, found by matching raw names between consecutive files in the national make/model
# panel, and (c) since 2026-12-07, four class corrections that are not renames (Cadillac ESCALADE and
# ESCALADE EXT, Toyota PICKUP, Chevrolet AVALANCHE; marked "Class correction" in the list). This script moves those
# vehicles to that class in the interim stock files 2014-2025, within
# state x county x ownership x model year x fuel, so every total other than class is unchanged
# (asserted). Inputs: cells_<year>.csv from kestrel/rename_fix_cells.R.
#
#   Rscript kestrel/rename_fix_apply.R          # writes corrected files to the staging folder
#   Rscript kestrel/rename_fix_apply.R install  # also replaces exp_<year>_stock_interim.csv
#                                               # (previous files kept as _before_renamefix.csv)
suppressMessages(library(tidyverse))
options(width = 220)
install <- "install" %in% commandArgs(trailingOnly = TRUE)
R <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival"
W <- file.path(R, "analysis/rename_fix")
I <- "C:/Users/ayip/OneDrive - NREL (1)/from eagle/experian/"
years <- 2014:2025
dir.create(file.path(W, "corrected"), showWarnings = FALSE)

over <- read_csv(file.path(R, "data/raw/class_name_overrides.csv"), show_col_types = FALSE) |>
  transmute(make_u = make_raw, model_u = model_raw, to = class, my_from = coalesce(model_year_from, -Inf), my_to = coalesce(model_year_to, Inf))
# class each name and model year has in the files as they stand (analysis/vel2024q4/12_rename_evidence.R)
cur <- readRDS(file.path(R, "analysis/vel2024q4/names_class_all_years.rds")) |>
  transmute(year, make_u = str_to_upper(make_raw), model_u = str_to_upper(model_raw), my = model_year, from = final, vehicles) |>
  semi_join(over, by = join_by(make_u, model_u)) |>
  slice_max(vehicles, n = 1, with_ties = FALSE, by = c(year, make_u, model_u, my)) |> select(-vehicles)

fuel5 <- function(f) case_when(
  f %in% c("Electric with Gas Generator", "Electric~Gasoline Hybrid", "Plug-in Gas/Electric Hybrid", "Plug-In Hybrid") ~ "PHEV",
  f %in% c("Gasoline Hybrid", "Gasoline Hybrid~Gasoline", "Gasoline Hybrid~Hybrid", "Gas/Electric Hybrid", "Gasoline Hybrid~Unleaded Gas",
           "CNG~Gasoline Hybrid~Unleaded Gas", "Diesel~Gasoline Hybrid", "Hybrid") ~ "HEV",
  f %in% c("Hydrogen Fuel Cell", "Electric~Hydrogen", "Hydrogen") ~ "FCEV",
  f == "Electric" | str_detect(coalesce(f, ""), "kw Electric~Electric$") ~ "BEV",
  .default = "ICEV")
geo <- function(x) { u <- str_to_upper(str_squish(x)); if_else(u %in% c("DIST. OF COLUMBIA", "DISTRICT OF COLUMBIA"), "DISTRICT OF COLUMBIA", u) }
# split each row's stock over destinations, in whole vehicles (largest remainders)
split_whole <- function(d) d |>
  mutate(base = floor(exact + 1e-9), .by = id) |>
  mutate(extra = as.integer(row_number(desc(exact - base)) <= round(first(stock) - sum(base))), .by = id) |>
  mutate(stock_new = base + extra)
cell <- c("st", "co", "regtype", "my", "f5")
log <- list(); by_name <- list()
for (y in years) {
  cur_file <- paste0(I, "exp_", y, "_stock_interim.csv")
  orig <- paste0(I, "exp_", y, "_stock_interim_before_renamefix.csv")
  src <- if (file.exists(orig)) orig else cur_file      # always start from the files as they were before this repair
  code <- if (y >= 2023) "Region" else "FIPS_5"
  x <- read_csv(src, show_col_types = FALSE, guess_max = 2e5, col_types = setNames(list("c"), code))
  cols <- names(x)
  x <- x |> mutate(st = geo(state_name), co = geo(county_name), my = vehicle_model_year,
                   f5 = str_extract(tempo_fuel_type_with_range, "^[A-Z]+"), id = row_number(),
                   cls = coalesce(yip_tempo_class, "(none)"), code = .data[[code]])
  raw <- read_csv(file.path(W, sprintf("cells_%d.csv", y)), show_col_types = FALSE, col_types = cols(.default = "c", stock = "d", model_year = "d")) |>
    mutate(st = geo(state_name), co = geo(county_name), my = model_year, f5 = fuel5(fuel)) |>
    inner_join(over, by = join_by(make_u, model_u)) |> filter(my >= my_from, my <= my_to) |> select(-my_from, -my_to) |>
    left_join(cur |> filter(year == y) |> select(-year), by = join_by(make_u, model_u, my))
  by_name[[as.character(y)]] <- raw |> summarise(vehicles = sum(stock), .by = c(make_u, model_u, from, to)) |> mutate(year = y)
  mv <- raw |> filter(!is.na(from), from != to) |> summarise(w = sum(stock), .by = all_of(c(cell, "from", "to")))
  # available stock of the old class in the same cell; "code" keeps the doubled county copies of the 2023+ files apart
  avail <- x |> filter(stock > 0) |> summarise(av = sum(stock), .by = all_of(c(cell, "code", "cls")))
  plan <- mv |> mutate(W = sum(w), .by = all_of(c(cell, "from"))) |>
    left_join(avail, by = c(cell, "from" = "cls")) |> mutate(av = coalesce(av, 0), scale = pmin(1, av / W))
  first_copy <- plan |> slice_head(n = 1, by = all_of(c(cell, "from", "to")))
  short <- first_copy |> distinct(pick(all_of(c(cell, "from"))), W, av) |> summarise(wanted = sum(W), not_found = sum(pmax(W - av, 0)))
  src_rows <- x |> filter(stock > 0) |>
    inner_join(plan |> filter(av > 0) |> select(all_of(cell), code, from, to, w, av, scale), by = c(cell, "code", "cls" = "from"), relationship = "many-to-many") |>
    mutate(exact = stock * w * scale / av)
  stay <- src_rows |> summarise(exact = first(stock) - sum(exact), .by = id) |> mutate(to = "(stay)")
  moved <- bind_rows(src_rows |> select(id, to, exact), stay) |>
    left_join(x |> select(id, stock), by = join_by(id)) |> split_whole() |>
    left_join(x |> select(-stock), by = join_by(id)) |>
    mutate(yip_tempo_class = if_else(to == "(stay)", yip_tempo_class, to))
  fixed <- bind_rows(x |> filter(!id %in% src_rows$id) |> select(all_of(cols)),
                     moved |> filter(stock_new > 0) |> mutate(stock = stock_new) |> select(all_of(cols))) |>
    summarise(stock = sum(stock), .by = all_of(setdiff(cols, "stock"))) |> select(all_of(cols)) |>
    arrange(state_name, county_name, vehicle_model_year)
  # nothing but class may change
  keys <- setdiff(cols, c("stock", "yip_tempo_class"))
  chk <- function(d) d |> filter(stock > 0) |> summarise(stock = sum(stock), .by = all_of(keys))
  cmp <- full_join(chk(x |> select(all_of(cols))), chk(fixed), by = keys, suffix = c("_before", "_after"))
  stopifnot(sum(x$stock) == sum(fixed$stock), all(coalesce(cmp$stock_before, 0) == coalesce(cmp$stock_after, 0)), all(fixed$stock >= 0))
  out <- file.path(W, "corrected", paste0("exp_", y, "_stock_interim.csv"))
  write_csv(fixed, out, na = "NA")
  delta <- full_join(x |> summarise(before = sum(stock), .by = cls), fixed |> mutate(cls = coalesce(yip_tempo_class, "(none)")) |> summarise(after = sum(stock), .by = cls), by = "cls") |>
    transmute(cls, change = coalesce(after, 0) - coalesce(before, 0)) |> pivot_wider(names_from = cls, values_from = change)
  log[[as.character(y)]] <- bind_cols(tibble(year = y, total = sum(x$stock), in_raw = sum(raw$stock), no_old_class = sum(raw$stock[is.na(raw$from)]),
                                             to_move = short$wanted, not_found = round(short$not_found)), delta)
  if (install) {
    if (!file.exists(orig)) stopifnot(file.copy(cur_file, orig, copy.date = TRUE))
    stopifnot(file.copy(out, cur_file, overwrite = TRUE))
  }
  cat(y, "done\n")
}
res <- list_rbind(log); print(as.data.frame(res)); write_csv(res, file.path(W, "rename_fix_log.csv"))
nm <- list_rbind(by_name) |> mutate(k = round(vehicles / 1e3, 1)) |> select(-vehicles) |> arrange(year) |>
  pivot_wider(names_from = year, values_from = k) |> arrange(make_u, model_u, from)
print(as.data.frame(nm)); write_csv(nm, file.path(W, "rename_fix_by_name.csv"))
