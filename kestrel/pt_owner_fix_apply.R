# Consistency repair of the interim stock files, step 2 of 2. Runs locally (not on Kestrel).
#
# Three repairs, in this order, on exp_<year>_stock_interim.csv for 2014-2023 and 2025 and on
# exp_2024_stock_interim_alt_file.csv (the year-end 2024 file survival.qmd uses):
#
#  1. County codes. 2023 and 2025: drop the copies that the old county lookup put under a second
#     county code (13 county / independent-city pairs in Maryland, Missouri and Virginia), keeping
#     the few vehicles that the zip-based assignment had placed on such a row, as was done on
#     Kestrel on 2026-12-08. 2014-2022: six independent cities sit under the same-named county's
#     code and get their own.
#  2. Powertrain. Vehicles whose fuel code differs between the label the interim build used and
#     the consistent powertrain of the national make/model panel (powertrain_fixed) move to the
#     consistent code within state x county x owner type x model year x class. Inputs:
#     analysis/pt_owner_fix/cells/ev_<year>.csv from kestrel/pt_owner_cells.R. Only reviewed kinds
#     of change are applied (see `accept` below); the rest are listed in pt_skipped.csv.
#  3. Owner type (AN ESTIMATE). Until the 2016 file, several states' files code many young
#     vehicles as organisation that the 2017 and later files code as individual. No raw flag
#     separates them, so the 2014-2016 files are re-coded to the later coding by following each
#     model-year cohort back from the 2017 file, within each vehicle class (see owner_targets()).
#
#   Rscript kestrel/pt_owner_fix_apply.R            # writes corrected files to the staging folder
#   Rscript kestrel/pt_owner_fix_apply.R install    # also replaces the files (previous ones kept
#                                                   # beside them as *_before_ptownerfix.csv)
#   options: no_owner (skip repair 3), years=2014,2015
#            owner_all_classes (repair 3 as first done on 2026-12-11: one share per county x model year for all classes)
suppressMessages({library(tidyverse); library(data.table)})
options(width = 220, dplyr.summarise.inform = FALSE)
args <- commandArgs(trailingOnly = TRUE)
install <- "install" %in% args; do_owner <- !("no_owner" %in% args); owner_all_classes <- "owner_all_classes" %in% args
R <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival"
W <- file.path(R, "analysis/pt_owner_fix")
I <- "C:/Users/ayip/OneDrive - NREL (1)/from eagle/experian/"
dir.create(file.path(W, "corrected"), showWarnings = FALSE)
files <- tibble(year = 2014:2025) |>
  mutate(stem = if_else(year == 2024, "exp_2024_stock_interim_alt_file", paste0("exp_", year, "_stock_interim")),
         cur = paste0(I, stem, ".csv"), orig = paste0(I, stem, "_before_ptownerfix.csv"),
         out = file.path(W, "corrected", paste0(stem, ".csv")))
yrs_arg <- str_subset(args, "^years="); if (length(yrs_arg)) files <- files |> filter(year %in% as.integer(str_split_1(str_remove(yrs_arg, "^years="), ",")))

geo <- function(x) { u <- str_to_upper(str_squish(x)); if_else(u %in% c("DIST. OF COLUMBIA", "DISTRICT OF COLUMBIA"), "DISTRICT OF COLUMBIA", u) }
tech_cols <- function(d) d |>
  mutate(Tech = case_when(is.na(tempo_fuel_type_with_range) ~ NA_character_,
                          str_detect(tempo_fuel_type_with_range, "PHEV") ~ "PHEV", str_detect(tempo_fuel_type_with_range, "BEV") ~ "BEV",
                          tempo_fuel_type_with_range %in% c("ICEV", "ICEV_Gasoline", "HEV", "HEV_Gasoline") ~ "ICEV_Gasoline",
                          .default = tempo_fuel_type_with_range),
         Tech2 = case_when(Tech == "ICEV_Gasoline" ~ "ICEV", Tech %in% c("PHEV", "FCEV") ~ "PHEV", Tech == "BEV" ~ "BEV"),
         Tech3 = if_else(coalesce(Tech2, "") %in% c("PHEV", "BEV"), "ZEV", "CONV"))
# split each source row over destinations in whole vehicles (largest remainders); row totals are kept
split_whole <- function(d) d |>
  mutate(base = floor(exact + 1e-9), .by = id) |>
  mutate(extra = as.integer(row_number(desc(exact - base)) <= round(first(stock) - sum(base))), .by = id) |>
  mutate(stock_new = base + extra)
read_interim <- function(path) {
  code <- intersect(c("Region", "FIPS_5"), names(fread(path, nrows = 0)))
  x <- fread(path, colClasses = list(character = code), na.strings = c("NA", "")) |> as_tibble()
  attr(x, "code") <- code; x
}

## ---- 1. county codes -----------------------------------------------------------------------
right <- tribble(~state_name, ~county_name, ~right, ~wrong,
  "Maryland", "Baltimore", "24005", "24510",        "Maryland", "Baltimore City", "24510", "24005",
  "Missouri", "Saint Louis", "29189", "29510",      "Missouri", "Saint Louis City", "29510", "29189",
  "Virginia", "Bedford", "51019", "51515",
  "Virginia", "Fairfax", "51059", "51600",          "Virginia", "Fairfax City", "51600", "51059",
  "Virginia", "Franklin", "51067", "51620",         "Virginia", "Franklin City", "51620", "51067",
  "Virginia", "Richmond", "51159", "51760",         "Virginia", "Richmond City", "51760", "51159",
  "Virginia", "Roanoke", "51161", "51770",          "Virginia", "Roanoke City", "51770", "51161")
fix_county <- function(x, y) {
  code <- attr(x, "code"); cols <- names(x)
  x <- x |> left_join(right, by = join_by(state_name, county_name))
  is_wrong <- !is.na(x$wrong) & x[[code]] == x$wrong
  if (y <= 2022) {
    # nothing is counted twice in these files: the city rows only carry the county's code
    info <- tibble(year = y, county_fix = "recode", vehicles = sum(x$stock[is_wrong]), kept_zip_assigned = NA_real_)
    x[[code]][is_wrong] <- x$right[is_wrong]
    out <- x |> select(all_of(cols)) |> summarise(stock = sum(stock), .by = all_of(setdiff(cols, "stock"))) |> select(all_of(cols))
  } else {
    keys <- setdiff(cols, c("stock", code))
    twin <- x |> filter(!is.na(right), .data[[code]] == right) |> summarise(r = sum(stock), .by = all_of(keys))
    exc <- x[is_wrong, ] |> left_join(twin, by = keys) |> mutate(stock = stock - coalesce(r, 0)) |> filter(stock > 0)
    info <- tibble(year = y, county_fix = "drop copies", vehicles = sum(x$stock[is_wrong]), kept_zip_assigned = sum(exc$stock))
    out <- bind_rows(x[!is_wrong, ] |> select(all_of(cols)), exc |> select(all_of(cols)))
  }
  attr(out, "code") <- code; attr(out, "info") <- info; out
}

## ---- 2. powertrain -------------------------------------------------------------------------
plug <- c("PHEV", "BEV", "FCEV")
ford_hybrids <- tribble(~make_u, ~model_u, "FORD", "ESCAPE", "FORD", "FUSION", "MERCURY", "MARINER", "MERCURY", "MILAN")
# class of each raw name and model year in the files as they stand (analysis/vel2024q4/12_rename_evidence.R)
names_cls <- readRDS(file.path(R, "analysis/vel2024q4/names_class_all_years.rds")) |>
  transmute(year, make_u = str_to_upper(str_squish(make_raw)), model_u = str_to_upper(str_squish(model_raw)), my = model_year, cls = final, vehicles) |>
  filter(!is.na(cls))
cls_ymm <- names_cls |> slice_max(vehicles, n = 1, with_ties = FALSE, by = c(year, make_u, model_u, my)) |> select(-vehicles)
cls_mm  <- names_cls |> summarise(vehicles = sum(vehicles), .by = c(make_u, model_u, cls)) |>
  slice_max(vehicles, n = 1, with_ties = FALSE, by = c(make_u, model_u)) |> select(make_u, model_u, cls_any = cls)
read_cells <- function(y) read_csv(file.path(W, "cells", sprintf("ev_%d.csv", y)), show_col_types = FALSE,
                                   col_types = cols(.default = "c", vehicles = "d")) |>
  mutate(st = geo(state_name), co = geo(county_name), my = suppressWarnings(as.integer(model_year)),
         regtype = if_else(coalesce(fleet, "") == "R" & coalesce(indorg, "") == "I", "indivnonflt", "orgorflt"),
         make_u = str_to_upper(str_squish(make)), model_u = str_to_upper(str_squish(model)),
         fuel_old = coalesce(fuel_old, "(none)"), tfr_old = coalesce(tfr_old, "(none)"))
# AN ESTIMATE. The 2014 and 2015 files give the Toyota Prius Plug-in and the Ford C-Max Energi the same model name and
# fuel type as the ordinary hybrids (41,000 and 31,500 plug-ins in the 2016 file, none labelled before it;
# analysis/pt_owner_fix/03_unlabelled_phev.R). Their number in each county x owner type x model year is taken from the
# 2016 file, scaled by the national change in that model name and model year (all labels) between the earlier file and
# 2016, in whole vehicles (largest remainders within state x model year x model).
unlabelled <- tribble(~make_u, ~model_u, "TOYOTA", "PRIUS", "FORD", "C-MAX")
panel_nat <- read_csv(file.path(R, "analysis/viod/mm_panel/national_mm_panel.csv"), show_col_types = FALSE, guess_max = 1e6) |>
  filter(snapshot %in% c("2014Q4", "2015Q4", "2016Q4")) |> rename(make_u = make_raw, model_u = model_raw) |>
  semi_join(unlabelled, by = join_by(make_u, model_u)) |>
  summarise(n = sum(vehicles), .by = c(snapshot, make_u, model_u, model_year)) |>
  pivot_wider(names_from = snapshot, values_from = n, values_fill = 0)
backcast_phev <- function(y) {
  ratio <- panel_nat |> transmute(make_u, model_u, my = model_year, r = pmin(1.2, .data[[paste0(y, "Q4")]] / `2016Q4`))
  read_cells(2016) |> filter(fuel_new == "PHEV", my <= y + 1) |> semi_join(unlabelled, by = join_by(make_u, model_u)) |>
    summarise(n16 = sum(vehicles), .by = c(st, co, regtype, my, make_u, model_u, tfr_new)) |>
    inner_join(ratio, by = join_by(make_u, model_u, my)) |>
    mutate(exact = n16 * r, base = floor(exact + 1e-9)) |>
    mutate(extra = as.integer(row_number(desc(exact - base)) <= round(sum(exact)) - sum(base)), .by = c(st, my, make_u, model_u)) |>
    transmute(st, co, regtype, my, make_u, model_u, fuel_old = "HEV", fuel_new = "PHEV", tfr_old = "HEV", tfr_new, vehicles = base + extra, kind = "backcast") |>
    filter(vehicles > 0)
}
fix_powertrain <- function(x, y) {
  code <- attr(x, "code"); cols <- names(x)
  ev <- read_cells(y) |> filter(tfr_old != tfr_new)
  # reviewed kinds of change:
  #  into   a plug-in or fuel-cell vehicle that the build's label missed (blank fuel type or group, a hybrid label on a
  #         plug-in model); the Maserati 228 "electric" rows of the panel are a stray and are left out
  #  among  between plug-in codes (fuel-cell vehicles labelled electric before 2018; BMW i3, counted as battery-electric
  #         in every file, as in the panel)
  #  ford   2005-2012 Ford and Mercury hybrids whose label "Electric~Gasoline Hybrid" the build read as plug-in in the
  #         files through 2020
  ev <- ev |> mutate(kind = case_when(
    fuel_new %in% plug & !fuel_old %in% plug & !(make_u == "MASERATI" & model_u == "228") ~ "into",
    fuel_new %in% plug & fuel_old %in% plug ~ "among",
    fuel_old == "PHEV" & fuel_new == "HEV" & paste(make_u, model_u) %in% paste(ford_hybrids$make_u, ford_hybrids$model_u) & my <= 2012 ~ "ford",
    .default = "skipped"))
  skipped <- ev |> filter(kind == "skipped") |> summarise(vehicles = sum(vehicles), .by = c(make_u, model_u, tfr_old, tfr_new)) |> mutate(year = y)
  if (y %in% 2014:2015) ev <- bind_rows(ev, backcast_phev(y))
  mv <- ev |> filter(kind != "skipped") |>
    left_join(cls_ymm |> filter(year == if_else(y == 2024, 2024L, as.integer(y))) |> select(-year), by = join_by(make_u, model_u, my)) |>
    left_join(cls_mm, by = join_by(make_u, model_u)) |> mutate(cls = coalesce(cls, cls_any, "(unknown)")) |>
    summarise(w = sum(vehicles), .by = c(st, co, regtype, my, cls, tfr_old, tfr_new))
  x <- x |> mutate(st = geo(state_name), co = geo(county_name), my = vehicle_model_year, id = row_number(),
                   cls = coalesce(yip_tempo_class, "(none)"), tfr = coalesce(tempo_fuel_type_with_range, "(none)"))
  cell <- c("st", "co", "regtype", "my")
  # pass 1: the class the name has in the files; pass 2: what pass 1 could not place, from any class of the same cell
  avail1 <- x |> filter(stock > 0) |> summarise(av = sum(stock), .by = all_of(c(cell, "cls", "tfr")))
  p1 <- mv |> mutate(D = sum(w), .by = all_of(c(cell, "cls", "tfr_old"))) |>
    left_join(avail1, by = c(cell, "cls", "tfr_old" = "tfr")) |> mutate(av = coalesce(av, 0), take = w * pmin(1, av / D))
  left <- p1 |> mutate(rest = w - take) |> filter(rest > 1e-9) |> summarise(w = sum(rest), .by = all_of(c(cell, "tfr_old", "tfr_new")))
  used1 <- p1 |> summarise(used = sum(take), .by = all_of(c(cell, "cls", "tfr_old")))
  avail2 <- avail1 |> left_join(used1, by = c(cell, "cls", "tfr" = "tfr_old")) |> mutate(av = av - coalesce(used, 0)) |> filter(av > 1e-9) |>
    mutate(AV = sum(av), .by = all_of(c(cell, "tfr")))
  p2 <- left |> mutate(D = sum(w), .by = all_of(c(cell, "tfr_old"))) |>
    inner_join(avail2 |> select(all_of(cell), tfr, cls, av, AV), by = c(cell, "tfr_old" = "tfr"), relationship = "many-to-many") |>
    mutate(take = w * pmin(1, AV / D) * av / AV)
  plan <- bind_rows(p1 |> select(all_of(cell), cls, tfr_old, tfr_new, take), p2 |> select(all_of(cell), cls, tfr_old, tfr_new, take)) |>
    filter(take > 1e-9) |> summarise(take = sum(take), .by = all_of(c(cell, "cls", "tfr_old", "tfr_new")))
  src <- x |> filter(stock > 0) |> mutate(AV = sum(stock), .by = all_of(c(cell, "cls", "tfr"))) |>
    inner_join(plan, by = c(cell, "cls", "tfr" = "tfr_old"), relationship = "many-to-many") |>
    mutate(exact = take * stock / AV)
  stay <- src |> summarise(exact = first(stock) - sum(exact), .by = id) |> mutate(tfr_new = "(stay)")
  moved <- bind_rows(src |> select(id, tfr_new, exact), stay) |> left_join(x |> select(id, stock), by = "id") |> split_whole() |>
    filter(stock_new > 0) |> select(id, tfr_new, stock_new) |> left_join(x |> select(-stock), by = "id") |>
    mutate(tempo_fuel_type_with_range = if_else(tfr_new == "(stay)", tempo_fuel_type_with_range, tfr_new), stock = stock_new) |>
    tech_cols()
  out <- bind_rows(x |> filter(!id %in% src$id) |> select(all_of(cols)), moved |> select(all_of(cols))) |>
    summarise(stock = sum(stock), .by = all_of(setdiff(cols, "stock"))) |> select(all_of(cols))
  # nothing but the fuel code may change
  keys <- setdiff(cols, c("stock", "tempo_fuel_type_with_range", "Tech", "Tech2", "Tech3"))
  chk <- \(d) d |> filter(stock > 0) |> summarise(stock = sum(stock), .by = all_of(keys))
  cmp <- full_join(chk(x |> select(all_of(cols))), chk(out), by = keys, suffix = c("_b", "_a"))
  stopifnot(sum(x$stock) == sum(out$stock), all(coalesce(cmp$stock_b, 0) == coalesce(cmp$stock_a, 0)), all(out$stock >= 0))
  done <- moved |> filter(tfr_new != "(stay)") |> summarise(moved = sum(stock_new), .by = c(tfr, tfr_new)) |> rename(tfr_old = tfr)
  want <- ev |> filter(kind != "skipped") |>
    summarise(wanted = sum(vehicles), kind = paste(sort(unique(kind)), collapse = "+"), .by = c(tfr_old, tfr_new))
  attr(out, "code") <- code
  attr(out, "info") <- want |> left_join(done, by = join_by(tfr_old, tfr_new)) |> mutate(year = y, moved = coalesce(moved, 0))
  attr(out, "by_kind") <- ev |> filter(kind != "skipped") |> summarise(wanted = sum(vehicles), .by = kind) |> mutate(year = y)
  attr(out, "skipped") <- skipped
  out
}

## ---- 3. owner type (estimate) --------------------------------------------------------------
# States whose 2016 -> 2017 files move more than 30% of their young organisation vehicles to individual
# (analysis/state_annual_anomalies/findings.md, F3; analysis/pt_owner_fix/01_owner_flags.R).
owner_states <- c("Connecticut", "Indiana", "Massachusetts", "Minnesota", "New Jersey", "New Mexico", "Rhode Island", "South Dakota", "Wyoming")
# Reference states for how a cohort's organisation share normally changes from one file to the next: every other state,
# less Tennessee (its 2014 file lacks a quarter of its individual registrations) and Hawaii (owner-type swing in its 2016 file).
owner_ref_drop <- c(owner_states, "Tennessee", "Hawaii")
min_n <- 300   # a county x model year needs this many vehicles in both files to use its own share; else the state's
# x_list: named list of the repaired files 2014..2017 (after repairs 1 and 2). Returns, for 2014-2016 and each
# county x model year (x class, with by_class) of the nine states, the share of its organisation vehicles to re-code as individual.
# by_class = FALSE is the first version of the estimate (2026-12-11): one share for all classes of a county x model year.
# It re-coded too many pickups and too few cars (analysis/pt_owner_fix/11_owner_by_class_residual.R), so the files now use
# by_class = TRUE: the same calculation within each vehicle class (yip_tempo_class), with the reference ratio of the class
# where the reference states have 5,000 vehicles of that class and model year in both files, else the all-class ratio.
# The county shares of a state x model year x class are then scaled to the state's own total (see the loop).
owner_cls <- function(x) coalesce(x$yip_tempo_class, "(none)")
owner_targets <- function(x_list, by_class = FALSE) {
  agg <- imap(x_list, \(x, y) x |> mutate(cls = if (by_class) owner_cls(x) else "(all)") |>
                summarise(n = sum(stock), .by = c(state_name, county_name, vehicle_model_year, cls, regtype)) |> mutate(year = as.integer(y))) |>
    list_rbind() |> pivot_wider(names_from = regtype, values_from = n, values_fill = 0) |> rename(my = vehicle_model_year, ind = indivnonflt, org = orgorflt)
  odds <- \(org, ind) (org + 0.5) / (ind + 0.5)
  # reference: odds of organisation for cohort my in file y over the same odds in file y + 1, pooled over the reference states
  ref_of <- function(keys) {
    r <- agg |> filter(!state_name %in% owner_ref_drop) |> summarise(o = odds(sum(org), sum(ind)), n = sum(org + ind), .by = all_of(c("year", "my", keys)))
    r |> inner_join(r |> mutate(year = year - 1L) |> rename(o_next = o, n_next = n), by = c("year", "my", keys)) |>
      filter(n >= 5000, n_next >= 5000) |> mutate(or_ref = o / o_next) |> select(all_of(c("year", "my", keys)), or_ref)
  }
  ref <- agg |> distinct(year, my, cls) |> left_join(ref_of("cls"), by = join_by(year, my, cls)) |>
    left_join(ref_of(character()) |> rename(or_ref_all = or_ref), by = join_by(year, my)) |>
    transmute(year, my, cls, or_ref = coalesce(or_ref, or_ref_all)) |> filter(!is.na(or_ref))
  st <- agg |> summarise(org = sum(org), ind = sum(ind), .by = c(state_name, year, my, cls))
  d <- agg |> filter(state_name %in% owner_states) |>
    left_join(st |> rename(org_s = org, ind_s = ind), by = join_by(state_name, year, my, cls))
  # cohort shares in the 2017 file (later coding), county where there are enough vehicles, else state
  base17 <- d |> filter(year == 2017) |> transmute(state_name, county_name, my, cls, n17 = org + ind, o17_c = odds(org, ind), o17_s = odds(org_s, ind_s))
  st17 <- st |> filter(year == 2017, state_name %in% owner_states) |> transmute(state_name, my, cls, o17_state = odds(org, ind))
  res <- list(); prev <- NULL; prev_s <- NULL
  for (y in 2016:2014) {
    cur <- d |> filter(year == y) |> left_join(base17, by = join_by(state_name, county_name, my, cls)) |> left_join(st17, by = join_by(state_name, my, cls)) |>
      left_join(ref |> filter(year == y) |> select(my, cls, or_ref), by = join_by(my, cls))
    # the same chain for the state as a whole: the number of vehicles to re-code in each state x model year x class
    cur_s <- st |> filter(year == y, state_name %in% owner_states) |> left_join(st17, by = join_by(state_name, my, cls)) |>
      left_join(ref |> filter(year == y) |> select(my, cls, or_ref), by = join_by(my, cls))
    cur_s <- if (is.null(prev_s)) cur_s |> mutate(o_next_s = o17_state) else cur_s |> left_join(prev_s, by = join_by(state_name, my, cls))
    cur_s <- cur_s |> mutate(o_fix_s = o_next_s * or_ref, want_s = pmax(0, org - o_fix_s / (1 + o_fix_s) * (org + ind)))
    prev_s <- cur_s |> transmute(state_name, my, cls, o_next_s = o_fix_s)
    if (is.null(prev)) cur <- cur |> mutate(o_next = if_else(coalesce(n17, 0) >= min_n & org + ind >= min_n, o17_c, o17_state))
    else cur <- cur |> left_join(prev, by = join_by(state_name, county_name, my, cls)) |>
      left_join(prev_state, by = join_by(state_name, my, cls)) |> mutate(o_next = coalesce(o_next, o_next_state))
    cur <- cur |> mutate(o_fix = o_next * or_ref, p_fix = o_fix / (1 + o_fix), p_obs = org / pmax(org + ind, 1),
                         # cohorts the 2017 file cannot anchor (none left there, or no reference ratio) are left as they are
                         frac = if_else(is.na(p_fix) | org == 0, 0, pmax(0, 1 - p_fix / p_obs)))
    # by class the county cells are small, and a share that cannot go below zero then re-codes too many vehicles in total
    # (old cohorts, where little changed, most of all). The county shares are therefore scaled so that each
    # state x model year x class re-codes the number found for the state as a whole.
    if (by_class) cur <- cur |> left_join(cur_s |> select(state_name, my, cls, want_s), by = join_by(state_name, my, cls)) |>
      mutate(tot = sum(frac * org), org_tot = sum(org[!is.na(p_fix)]), .by = c(state_name, my, cls)) |>
      mutate(frac = case_when(is.na(want_s) | is.na(p_fix) | org == 0 ~ frac, tot > 0 ~ pmin(1, frac * want_s / tot), .default = pmin(1, want_s / pmax(org_tot, 1))))
    res[[as.character(y)]] <- cur |> transmute(year = y, state_name, county_name, my, cls, org, ind, p_obs, p_fix, frac)
    prev <- cur |> transmute(state_name, county_name, my, cls, o_next = o_fix)
    prev_state <- cur |> filter(!is.na(o_fix)) |> summarise(o_next_state = weighted.mean(o_fix, org + ind), .by = c(state_name, my, cls))
  }
  list_rbind(res)
}
# class targets, with the all-class share where a class x cohort cannot be anchored in the 2017 file
owner_targets_class <- function(x_list, t_all) {
  owner_targets(x_list, by_class = TRUE) |>
    left_join(t_all |> select(year, state_name, county_name, my, frac_all = frac), by = join_by(year, state_name, county_name, my)) |>
    mutate(basis = if_else(is.na(p_fix), "all classes", "class"), frac = if_else(is.na(p_fix), coalesce(frac_all, 0), frac)) |> select(-frac_all)
}
# targets: year, state_name, county_name, my, cls, frac, with cls = "(all)" for one share over all classes
fix_owner <- function(x, y, targets) {
  code <- attr(x, "code"); cols <- names(x)
  t <- targets |> filter(year == y, frac > 0) |> select(state_name, county_name, vehicle_model_year = my, cls, frac)
  x <- x |> mutate(id = row_number(), cls = if (all(t$cls == "(all)")) "(all)" else owner_cls(x))
  src <- x |> filter(regtype == "orgorflt", stock > 0) |> inner_join(t, by = join_by(state_name, county_name, vehicle_model_year, cls))
  # whole vehicles: each county x model year (x class) moves round(frac x its organisation stock), largest remainders over its rows
  src <- src |> mutate(exact = stock * frac, base = floor(exact + 1e-9)) |>
    mutate(extra = as.integer(row_number(desc(exact - base)) <= round(sum(exact)) - sum(base)), .by = c(state_name, county_name, vehicle_model_year, cls)) |>
    mutate(mv = pmin(stock, base + extra))
  out <- bind_rows(x |> filter(!id %in% src$id) |> select(all_of(cols)),
                   src |> mutate(stock = stock - mv) |> filter(stock > 0) |> select(all_of(cols)),
                   src |> filter(mv > 0) |> mutate(stock = mv, regtype = "indivnonflt") |> select(all_of(cols))) |>
    summarise(stock = sum(stock), .by = all_of(setdiff(cols, "stock"))) |> select(all_of(cols))
  keys <- setdiff(cols, c("stock", "regtype"))
  chk <- \(d) d |> filter(stock > 0) |> summarise(stock = sum(stock), .by = all_of(keys))
  cmp <- full_join(chk(x |> select(all_of(cols))), chk(out), by = keys, suffix = c("_b", "_a"))
  stopifnot(sum(x$stock) == sum(out$stock), all(coalesce(cmp$stock_b, 0) == coalesce(cmp$stock_a, 0)))
  attr(out, "code") <- code
  attr(out, "info") <- src |> summarise(moved_to_individual = sum(mv), org_before = sum(stock), .by = c(state_name, yip_tempo_class)) |> mutate(year = y)
  out
}

## ---- run -----------------------------------------------------------------------------------
logs <- list(county = list(), pt = list(), skipped = list(), owner = list(), kind = list())
fixed <- list()
for (i in seq_len(nrow(files))) {
  f <- files[i, ]; y <- f$year
  src <- if (file.exists(f$orig)) f$orig else f$cur      # always start from the files as they were before this repair
  x <- read_interim(src); cols0 <- names(x); tot0 <- sum(x$stock)
  x <- fix_county(x, y); logs$county[[i]] <- attr(x, "info")
  x <- fix_powertrain(x, y); logs$pt[[i]] <- attr(x, "info"); logs$skipped[[i]] <- attr(x, "skipped"); logs$kind[[i]] <- attr(x, "by_kind")
  fixed[[as.character(y)]] <- x
  cat(y, "county and powertrain done; total", format(tot0, big.mark = ","), "->", format(sum(x$stock), big.mark = ","), "\n")
}
if (do_owner && all(2014:2017 %in% files$year)) {
  t_all <- owner_targets(fixed[as.character(2014:2017)])
  write_csv(t_all |> select(-cls), file.path(W, "owner_targets_by_county_cohort.csv"))
  targets <- if (owner_all_classes) t_all else owner_targets_class(fixed[as.character(2014:2017)], t_all)
  if (!owner_all_classes) write_csv(targets, file.path(W, "owner_targets_by_county_cohort_class.csv"))
  for (y in 2014:2016) { x <- fix_owner(fixed[[as.character(y)]], y, targets); logs$owner[[as.character(y)]] <- attr(x, "info"); fixed[[as.character(y)]] <- x }
  cat("owner type done\n")
}
for (i in seq_len(nrow(files))) {
  f <- files[i, ]; x <- fixed[[as.character(f$year)]]
  x <- x |> arrange(state_name, county_name, vehicle_model_year)
  fwrite(x, f$out, na = "NA")
  if (install) {
    if (!file.exists(f$orig)) stopifnot(file.copy(f$cur, f$orig, copy.date = TRUE))
    stopifnot(file.copy(f$out, f$cur, overwrite = TRUE))
  }
}
cty <- list_rbind(logs$county); print(as.data.frame(cty)); write_csv(cty, file.path(W, "county_fix_log.csv"))
pt <- list_rbind(logs$pt) |> arrange(year, kind, desc(wanted)); write_csv(pt, file.path(W, "pt_fix_log.csv"))
cat("\n== powertrain moves by year: vehicles wanted and moved, and wanted by kind of change\n")
print(pt |> summarise(wanted = sum(wanted), moved = sum(moved), .by = year) |>
        left_join(list_rbind(logs$kind) |> pivot_wider(names_from = kind, values_from = wanted, values_fill = 0), by = "year") |> as.data.frame())
sk <- list_rbind(logs$skipped) |> arrange(year, desc(vehicles)); write_csv(sk, file.path(W, "pt_skipped.csv"))
cat("\n== skipped changes, vehicles by year:\n"); print(sk |> summarise(vehicles = sum(vehicles), .by = year) |> as.data.frame())
if (length(logs$owner)) {
  ow <- list_rbind(logs$owner); write_csv(ow, file.path(W, "owner_fix_log.csv"))
  cat("\n== owner type: organisation vehicles re-coded as individual (thousands), by state and file\n")
  print(ow |> summarise(k = round(sum(moved_to_individual) / 1e3, 1), .by = c(state_name, year)) |> pivot_wider(names_from = year, values_from = k) |> as.data.frame())
  cat("\n== the same by vehicle class, nine states together\n")
  print(ow |> summarise(k = round(sum(moved_to_individual) / 1e3, 1), .by = c(yip_tempo_class, year)) |> pivot_wider(names_from = year, values_from = k) |> as.data.frame())
}
cat(if (install) "\nINSTALLED\n" else "\nstaged only (corrected/); run with `install` to replace the files\n")
