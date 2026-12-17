# Runs locally (not on Kestrel). Rebuilds the vehicle class in the 2014-2022
# interim stock files so that every year uses the class definitions of the
# 2023+ files (segment_make_model_full_dictionary_2026.csv).
#
# Two defects in the older build are repaired, starting from the ORIGINAL files
# (exp_<year>_stock_interim_before_classfix.csv):
#  1. vehicles with no class (make/model spelling not in the older dictionary):
#     classed from the raw files (unmatched_<year>.csv);
#  2. vehicles whose older-dictionary class differs from the class the 2023 file
#     gives the same model family and model year (reclass_cells_<year>.csv,
#     targets in reclass_targets.csv from the national make/model panel).
# Both are applied within state x county x ownership x model year x fuel, so
# every total other than class is unchanged (asserted).
suppressMessages(library(tidyverse))
options(width = 200)
C <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/viod/class_fix"
I <- "C:/Users/ayip/OneDrive - NREL (1)/from eagle/experian/"
years <- 2014:2022
targets <- read_csv(file.path(C, "reclass_targets.csv"), show_col_types = FALSE)
old_fix <- read_csv(file.path(C, "class_assigned_to_names.csv"), show_col_types = FALSE) |>
  distinct(year, IHS2018MAKE, IHS2018MODEL, cls_family = cls)

fuel5 <- function(f) case_when(
  f %in% c("Electric with Gas Generator", "Electric~Gasoline Hybrid", "Plug-in Gas/Electric Hybrid", "Plug-In Hybrid") ~ "PHEV",
  f %in% c("Gasoline Hybrid", "Gasoline Hybrid~Gasoline", "Gasoline Hybrid~Hybrid", "Gas/Electric Hybrid", "Gasoline Hybrid~Unleaded Gas",
           "CNG~Gasoline Hybrid~Unleaded Gas", "Diesel~Gasoline Hybrid", "Hybrid") ~ "HEV",
  f %in% c("Hydrogen Fuel Cell", "Electric~Hydrogen", "Hydrogen") ~ "FCEV",
  f == "Electric" | str_detect(coalesce(f, ""), "kw Electric~Electric$") ~ "BEV",
  .default = "ICEV")
geo <- function(x) { u <- str_to_upper(str_squish(x)); if_else(u %in% c("DIST. OF COLUMBIA", "DISTRICT OF COLUMBIA"), "DISTRICT OF COLUMBIA", u) }
read_cells <- function(file, y) read_csv(file, show_col_types = FALSE, col_types = cols(.default = "c", stock = "d")) |>
  mutate(st = geo(state_name), co = geo(county_name), my = as.numeric(vehicle_model_year), f5 = fuel5(vehicle_fuel_type))
# split each row's stock over shares, in whole vehicles (largest remainders)
split_whole <- function(d) d |>
  mutate(base = floor(exact + 1e-9), .by = id) |>
  mutate(extra = as.integer(row_number(desc(exact - base)) <= round(first(stock) - sum(base))), .by = id) |>
  mutate(stock_new = base + extra)
cell <- c("st", "co", "regtype", "my", "f5")
levels_by <- list(cell, c("st", "regtype", "my", "f5"), c("st", "my", "f5"), c("my", "f5"), "f5", character())
log <- list()
for (y in years) {
  orig <- paste0(I, "exp_", y, "_stock_interim_before_classfix.csv")
  if (!file.exists(orig)) file.copy(paste0(I, "exp_", y, "_stock_interim.csv"), orig, copy.date = TRUE)
  x <- read_csv(orig, show_col_types = FALSE, guess_max = 2e5, col_types = cols(FIPS_5 = "c"))
  cols <- names(x)
  x <- x |> mutate(st = geo(state_name), co = geo(county_name), my = vehicle_model_year,
                   f5 = str_remove(tempo_fuel_type_with_range, "[0-9]+$"), id = row_number())
  tg <- targets |> filter(year == y)

  ## 1. vehicles with no class
  raw_na <- read_cells(file.path(C, sprintf("unmatched_%d.csv", y)), y) |>
    left_join(tg |> select(IHS2018MAKE = make_raw, IHS2018MODEL = model_raw, my = model_year, target), by = join_by(IHS2018MAKE, IHS2018MODEL, my)) |>
    left_join(old_fix |> filter(year == y) |> select(-year), by = join_by(IHS2018MAKE, IHS2018MODEL)) |>
    mutate(cls = coalesce(target, cls_family, "(none)"))
  na <- x |> filter(is.na(yip_tempo_class), stock > 0)
  todo <- na; parts <- list()
  for (i in seq_along(levels_by)) {
    by <- levels_by[[i]]
    sh <- raw_na |> summarise(w = sum(stock), .by = all_of(c(by, "cls"))) |> mutate(share = w / sum(w), .by = all_of(by)) |> select(-w)
    hit <- if (length(by)) todo |> inner_join(sh, by = by, relationship = "many-to-many") else todo |> cross_join(sh)
    parts[[i]] <- hit; todo <- todo |> filter(!id %in% hit$id)
    if (!nrow(todo)) break
  }
  na_new <- list_rbind(parts) |> mutate(exact = stock * share) |> split_whole() |>
    mutate(yip_tempo_class = if_else(cls == "(none)", NA_character_, cls))
  stopifnot(nrow(todo) == 0, abs(sum(na_new$stock_new) - sum(na$stock)) < 0.5)

  ## 2. vehicles whose class differs from the 2023 definitions
  mv <- read_cells(file.path(C, sprintf("reclass_cells_%d.csv", y)), y) |>
    inner_join(tg |> filter(!is.na(cur)) |> select(IHS2018MAKE = make_raw, IHS2018MODEL = model_raw, my = model_year, from = cur, to = target),
               by = join_by(IHS2018MAKE, IHS2018MODEL, my)) |>
    summarise(w = sum(stock), .by = all_of(c(cell, "from", "to")))
  avail <- x |> filter(!is.na(yip_tempo_class)) |> summarise(av = sum(stock), .by = all_of(c(cell, "yip_tempo_class")))
  mv <- mv |> left_join(avail, by = c(cell, "from" = "yip_tempo_class")) |>
    mutate(av = coalesce(av, 0), W = sum(w), .by = all_of(c(cell, "from"))) |> mutate(scale = pmin(1, av / W))
  short <- mv |> distinct(pick(all_of(c(cell, "from"))), W, av) |> summarise(wanted = sum(W), not_found = sum(pmax(W - av, 0)))
  src_rows <- x |> filter(!is.na(yip_tempo_class), stock > 0) |>
    inner_join(mv |> filter(av > 0) |> select(all_of(cell), from, to, w, av, scale), by = c(cell, "yip_tempo_class" = "from"), relationship = "many-to-many") |>
    mutate(exact = stock * w * scale / av)
  stay <- src_rows |> summarise(exact = first(stock) - sum(exact), .by = id) |> mutate(to = "(stay)")
  moved <- bind_rows(src_rows |> select(id, to, exact), stay) |>
    left_join(x |> select(id, stock), by = join_by(id)) |> split_whole() |>
    left_join(x |> select(-stock), by = join_by(id)) |>
    mutate(yip_tempo_class = if_else(to == "(stay)", yip_tempo_class, to))

  fixed <- bind_rows(x |> filter(!id %in% c(na$id, src_rows$id)) |> select(all_of(cols)),
                     na_new |> filter(stock_new > 0) |> mutate(stock = stock_new) |> select(all_of(cols)),
                     moved |> filter(stock_new > 0) |> mutate(stock = stock_new) |> select(all_of(cols))) |>
    summarise(stock = sum(stock), .by = all_of(setdiff(cols, "stock"))) |> select(all_of(cols)) |>
    arrange(state_name, county_name, vehicle_model_year)
  # nothing but class may change
  keys <- setdiff(cols, c("stock", "yip_tempo_class"))
  chk <- function(d) d |> filter(stock > 0) |> summarise(stock = sum(stock), .by = all_of(keys))
  cmp <- full_join(chk(x), chk(fixed), by = keys, suffix = c("_before", "_after"))
  stopifnot(sum(x$stock) == sum(fixed$stock), all(coalesce(cmp$stock_before, 0) == coalesce(cmp$stock_after, 0)), all(fixed$stock >= 0))
  write_csv(fixed, file.path(C, "corrected", paste0("exp_", y, "_stock_interim.csv")), na = "NA")
  log[[as.character(y)]] <- tibble(year = y, total = sum(x$stock), no_class_before = sum(na$stock),
                                   no_class_after = sum(fixed$stock[is.na(fixed$yip_tempo_class)]),
                                   to_move = short$wanted, moved = sum(moved$stock_new[moved$to != "(stay)"]), not_found = round(short$not_found))
  cat(y, "done\n")
}
res <- list_rbind(log); print(as.data.frame(res)); write_csv(res, file.path(C, "class_rebuild_log.csv"))
