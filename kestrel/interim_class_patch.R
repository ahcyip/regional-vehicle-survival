# Runs locally (not on Kestrel), after interim_class_unmatched.R has been run on Kestrel
# and its unmatched_<year>.csv files copied to analysis/viod/class_fix/.
# Give a vehicle class to the interim-file rows that have none.
# The older interim build matched make/model names to a fixed dictionary; names
# Experian spelled differently in some files (2014-16, 2021-22, a few in
# 2018-20) found no match and got class NA. Here those vehicles are taken from
# the raw files (unmatched_<year>.csv, built on Kestrel by class_unmatched.R),
# classed by name, and the interim NA rows are split across classes in the same
# proportions within state x county x ownership x model year x fuel. Every
# total other than class is left exactly as it was.
suppressMessages(library(tidyverse))
options(width = 200)
C <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/viod/class_fix"
L <- "c:/users/ayip/documents/github/tempo-data/preprocessing/ldv-experian"
P <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/viod/mm_panel"
I <- "C:/Users/ayip/OneDrive - NREL (1)/from eagle/experian/"
years <- c(2014, 2015, 2016, 2018, 2019, 2020, 2021, 2022)

## 1. class of each unmatched name --------------------------------------
# Order: (a) the class the same model family had under the older dictionary,
# so 2014-2022 stay on one set of class definitions; (b) the newer dictionary
# (2023+ files), exact name; (c) spelling-insensitive match; (d) hand list.
d23 <- read_csv(file.path(L, "segment_make_model_full_dictionary_2023.csv"), show_col_types = FALSE) |>
  filter(!is.na(IHS2018MODEL)) |> distinct(IHS2018MAKE, IHS2018MODEL, .keep_all = TRUE)
d26 <- read_csv(file.path(L, "segment_make_model_full_dictionary_2026.csv"), show_col_types = FALSE) |>
  filter(!is.na(IHS2018MODEL)) |> distinct(IHS2018MAKE, IHS2018MODEL, .keep_all = TRUE)
cw <- read_csv(file.path(P, "model_crosswalk.csv"), show_col_types = FALSE) |> select(make_raw, model_raw, make, model, vehicles)
fam_class <- function(dict) cw |> inner_join(dict, by = join_by(make_raw == IHS2018MAKE, model_raw == IHS2018MODEL)) |>
  filter(!is.na(YipTEMPOClass)) |> summarise(v = sum(vehicles), .by = c(make, model, YipTEMPOClass)) |>
  slice_max(v, n = 1, with_ties = FALSE, by = c(make, model)) |> select(make, model, cls = YipTEMPOClass)
key <- function(x) str_remove_all(str_to_upper(x), "[^A-Z0-9]")
dk <- bind_rows(d23, d26) |> mutate(k = key(IHS2018MODEL)) |> filter(!is.na(YipTEMPOClass)) |>
  summarise(n_cls = n_distinct(YipTEMPOClass), c_key = first(YipTEMPOClass), .by = c(IHS2018MAKE, k)) |> filter(n_cls == 1) |> select(-n_cls)
hand <- tribble(~IHS2018MAKE, ~IHS2018MODEL, ~c_hand,
  "DODGE", "SPRINTER 2500", "CLT_2b", "DODGE", "SPRINTER 3500", "exclude",
  "DODGE FREIGHTLINER", "SPRINTER 2500", "CLT_2b", "DODGE FREIGHTLINER", "SPRINTER 3500", "exclude",
  "MERCEDES-BENZ", "450 SL", "Compact", "MERCEDES-BENZ", "450 SLC", "Compact", "MERCEDES-BENZ", "350 SL", "Compact",
  "MERCEDES-BENZ", "450 SEL", "Compact", "MERCEDES-BENZ", "450 SE", "Compact", "MERCEDES-BENZ", "250 C", "Compact",
  "CHEVROLET", "G30 VANS", "CLT_2b", "LEXUS", "GS460", "Midsize", "T.C.", "2D CONV", "Compact", "BMW", "M1", "Compact",
  "JEEP", "J-10 PICKUP", "Pickup", "JEEP", "J-20 PICKUP", "CLT_2b", "CADILLAC", "FLEETWOOD LIMOUSINE.", "Midsize")
un <- map(years, function(y) read_csv(file.path(C, sprintf("unmatched_%d.csv", y)), show_col_types = FALSE,
                                      col_types = cols(.default = "c", stock = "d")) |> mutate(year = y)) |> list_rbind()
names_cls <- un |> summarise(stock = sum(stock), .by = c(year, IHS2018MAKE, IHS2018MODEL)) |>
  left_join(cw |> select(-vehicles), by = join_by(IHS2018MAKE == make_raw, IHS2018MODEL == model_raw)) |>
  left_join(fam_class(d23) |> rename(c_old = cls), by = join_by(make, model)) |>
  left_join(d26 |> rename(c_new = YipTEMPOClass), by = join_by(IHS2018MAKE, IHS2018MODEL)) |>
  left_join(fam_class(d26) |> rename(c_newfam = cls), by = join_by(make, model)) |>
  mutate(k = key(IHS2018MODEL)) |> left_join(dk, by = join_by(IHS2018MAKE, k)) |>
  left_join(hand, by = join_by(IHS2018MAKE, IHS2018MODEL)) |>
  mutate(cls = coalesce(c_old, c_new, c_newfam, c_key, c_hand),
         how = case_when(!is.na(c_old) ~ "a. family class in older dictionary", !is.na(c_new) ~ "b. newer dictionary",
                         !is.na(c_newfam) ~ "b. newer dictionary (family)", !is.na(c_key) ~ "c. spelling", !is.na(c_hand) ~ "d. hand list",
                         .default = "unresolved"))
write_csv(names_cls |> select(year, IHS2018MAKE, IHS2018MODEL, stock, family_model = model, cls, how) |> arrange(year, desc(stock)),
          file.path(C, "class_assigned_to_names.csv"))
cat("== vehicles classed, by method and year (thousands)\n")
names_cls |> summarise(k = round(sum(stock) / 1000, 1), .by = c(year, how)) |> pivot_wider(names_from = year, values_from = k, values_fill = 0) |> arrange(how) |> print()

## 2. split the interim NA rows ------------------------------------------
fuel5 <- function(f) case_when(
  f %in% c("Electric with Gas Generator", "Electric~Gasoline Hybrid", "Plug-in Gas/Electric Hybrid", "Plug-In Hybrid") ~ "PHEV",
  f %in% c("Gasoline Hybrid", "Gasoline Hybrid~Gasoline", "Gasoline Hybrid~Hybrid", "Gas/Electric Hybrid", "Gasoline Hybrid~Unleaded Gas",
           "CNG~Gasoline Hybrid~Unleaded Gas", "Diesel~Gasoline Hybrid", "Hybrid") ~ "HEV",
  f %in% c("Hydrogen Fuel Cell", "Electric~Hydrogen", "Hydrogen") ~ "FCEV",
  f == "Electric" | str_detect(coalesce(f, ""), "kw Electric~Electric$") ~ "BEV",
  .default = "ICEV")
geo <- function(x) { u <- str_to_upper(str_squish(x)); if_else(u %in% c("DIST. OF COLUMBIA", "DISTRICT OF COLUMBIA"), "DISTRICT OF COLUMBIA", u) }
levels_by <- list(c("st", "co", "regtype", "my", "f5"), c("st", "regtype", "my", "f5"), c("st", "my", "f5"), c("my", "f5"), c("f5"), character())
log <- list()
for (y in years) {
  f <- paste0(I, "exp_", y, "_stock_interim.csv")
  x <- read_csv(f, show_col_types = FALSE, guess_max = 2e5, col_types = cols(FIPS_5 = "c"))
  cols <- names(x)
  na <- x |> filter(is.na(yip_tempo_class), stock > 0) |>
    mutate(st = geo(state_name), co = geo(county_name), my = vehicle_model_year, f5 = str_remove(tempo_fuel_type_with_range, "[0-9]+$"), id = row_number())
  raw <- un |> filter(year == y) |> left_join(names_cls |> filter(year == y) |> select(IHS2018MAKE, IHS2018MODEL, cls), by = join_by(IHS2018MAKE, IHS2018MODEL)) |>
    mutate(st = geo(state_name), co = geo(county_name), my = as.numeric(vehicle_model_year), f5 = fuel5(vehicle_fuel_type), cls = coalesce(cls, "(none)"))
  # class shares at each level, most specific first
  todo <- na; parts <- list()
  for (i in seq_along(levels_by)) {
    by <- levels_by[[i]]
    sh <- raw |> summarise(w = sum(stock), .by = all_of(c(by, "cls"))) |> mutate(share = w / sum(w), .by = all_of(by)) |> select(-w)
    hit <- if (length(by)) todo |> inner_join(sh, by = by, relationship = "many-to-many") else todo |> cross_join(sh)
    parts[[i]] <- hit |> mutate(level = i)
    todo <- todo |> filter(!id %in% hit$id)
    if (!nrow(todo)) break
  }
  alloc <- list_rbind(parts) |>
    mutate(exact = stock * share, base = floor(exact + 1e-9), .by = id) |>
    mutate(extra = as.integer(row_number(desc(exact - base)) <= round(first(stock) - sum(base))), .by = id) |>
    mutate(stock_new = base + extra, yip_tempo_class = if_else(cls == "(none)", NA_character_, cls))
  stopifnot(nrow(todo) == 0, abs(sum(alloc$stock_new) - sum(na$stock)) < 0.5)
  lv <- alloc |> summarise(vehicles = sum(stock_new), .by = level) |> mutate(year = y)
  fixed <- bind_rows(x |> filter(!(is.na(yip_tempo_class) & stock > 0)),
                     alloc |> filter(stock_new > 0) |> mutate(stock = stock_new) |> select(all_of(cols))) |>
    summarise(stock = sum(stock), .by = all_of(setdiff(cols, "stock"))) |> select(all_of(cols)) |>
    arrange(state_name, county_name, vehicle_model_year)
  # checks: nothing but class may change
  chk <- function(d) d |> summarise(stock = sum(stock), .by = c(state_name, county_name, FIPS_5, regtype, vehicle_model_year, tempo_fuel_type_with_range, Tech, Tech2, Tech3))
  cmp <- full_join(chk(x), chk(fixed), by = setdiff(names(chk(x)), "stock"), suffix = c("_before", "_after"))
  stopifnot(sum(x$stock) == sum(fixed$stock), all(coalesce(cmp$stock_before, 0) == coalesce(cmp$stock_after, 0)))
  write_csv(fixed, file.path(C, "corrected", paste0("exp_", y, "_stock_interim.csv")), na = "NA")
  log[[as.character(y)]] <- tibble(year = y, total = sum(x$stock), no_class_before = sum(na$stock),
                                   raw_unmatched = sum(raw$stock), no_class_after = sum(fixed$stock[is.na(fixed$yip_tempo_class)]),
                                   matched_at_county_level = sum(lv$vehicles[lv$level == 1]), rows_before = nrow(x), rows_after = nrow(fixed))
  cat(y, "done\n")
}
res <- list_rbind(log); print(as.data.frame(res)); write_csv(res, file.path(C, "class_fix_log.csv"))
