#!/usr/bin/env Rscript
# National make x model x model-year x fuel panel from every Experian VIO
# snapshot, 2014Q4 to 2026Q2 (15 snapshots).
#
#   Rscript viod_mm_panel.R agg <snapshot>   # one snapshot -> parts/*.rds
#   Rscript viod_mm_panel.R combine          # parts -> national_mm_panel.csv
#
# `agg` scans a 13-110 GB file: RUN IT ON A KESTREL COMPUTE NODE (sbatch),
# never on a login node. `combine` only reads the small per-snapshot parts
# (a few hundred thousand rows each) and also runs on a laptop
# (set MM_PANEL_DIR to the folder that holds parts/).
#
# Sources
#   2014Q4-2022Q4  CSV, 29 columns, no vehicle category   (/scratch/ayip)
#   2023Q4         CSV, 48 columns, with category / GVW class
#   2024Q2-2026Q2  Parquet written by viod_to_parquet.R   (/scratch/ayip/viod_parquet)
# Rows are counts per combination, not vehicles. Every CSV column is read as
# text; the count and the model year are typed after cleaning.

suppressPackageStartupMessages({
  library(arrow); library(dplyr); library(tidyr); library(readr)
  library(stringr); library(purrr); library(rlang)
})

args <- commandArgs(trailingOnly = TRUE)
mode <- args[1]
out  <- path.expand(Sys.getenv("MM_PANEL_DIR", "~/viod_reports/mm_panel"))
parts <- file.path(out, "parts")
dir.create(parts, recursive = TRUE, showWarnings = FALSE)
log <- \(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")

snapshots <- c(paste0(2014:2023, "Q4"), "2024Q2", "2024Q4", "2025Q4", "2026Q1", "2026Q2")
pq_snaps  <- c("2024Q2", "2024Q4", "2025Q4", "2026Q1", "2026Q2")
pq_root   <- Sys.getenv("VIOD_PARQUET", "/scratch/ayip/viod_parquet")
csv_dir   <- Sys.getenv("VIOD_CSV_DIR", "/scratch/ayip")
csv_source <- function(s) {
  y <- as.integer(str_sub(s, 1, 4))
  stem <- if (y <= 2020) "NREL_EVD_US_" else "NREL_EVD_US_ZipCode_"
  file.path(csv_dir, paste0(stem, s, "_with_fuel_economy_data.csv"))
}
footer <- "^[(][0-9]+ rows[)]"   # SQL export footer, not data

sh <- function(cmd) suppressWarnings(system2("bash", c("-c", shQuote(cmd)), stdout = TRUE))

## ---------------------------------------------------------------- agg ----
agg_csv <- function(s) {
  src <- csv_source(s)
  stopifnot(file.exists(src))
  header_line <- readLines(src, n = 1)
  header <- str_split_1(header_line, fixed(","))
  need <- c("state_name", "county_name", "vehicle_make", "vehicle_model",
            "vehicle_model_year", "vehicle_fuel_type", "vehicle_fuel_type_group",
            "vehicle_weight", "vehicle_count")
  if (!all(need %in% header)) stop("unexpected header in ", src, ":\n", header_line)
  opt <- intersect(c("vehicle_category", "vehicle_gvw_class"), header)

  log(s, "counting lines and looking for export footers")
  csv_lines    <- as.numeric(sh(paste("wc -l <", shQuote(src))))
  footer_lines <- sh(paste("LC_ALL=C grep -n -a -E", shQuote(footer), shQuote(src)))
  n_sep  <- str_count(header_line, fixed(","))
  ragged <- length(footer_lines) > 0 &&
    any(str_count(str_remove(footer_lines, "^[0-9]+:"), fixed(",")) != n_sep)
  read_from <- src
  if (ragged) {
    # a footer with fewer fields than the header would stop the CSV reader
    read_from <- file.path(csv_dir, paste0("mm_panel_nofooter_", s, ".csv"))
    log(s, "ragged footer: writing a copy without it to", read_from)
    sh(paste("LC_ALL=C grep -a -v -E", shQuote(footer), shQuote(src), ">", shQuote(read_from)))
  }

  sch <- schema(map(set_names(header), \(x) utf8()))
  ds  <- open_dataset(read_from, format = "csv", schema = sch, skip = 1) |>
    filter(!str_detect(state_name, footer)) |>
    mutate(vc_txt = str_trim(vehicle_count),
           vc = cast(if_else(str_detect(vc_txt, "^[0-9]+$"), vc_txt, NA_character_), int64()))

  log(s, "pass 1: make x model x model year x fuel x weight")
  keys <- c("vehicle_make", "vehicle_model", "vehicle_model_year",
            "vehicle_fuel_type", "vehicle_fuel_type_group", "vehicle_weight", opt)
  detail <- ds |>
    group_by(across(all_of(keys))) |>
    summarise(vehicles = sum(vc, na.rm = TRUE), rows = n(), na_count = sum(is.na(vc))) |>
    mutate(vehicles = cast(vehicles, float64())) |>
    collect() |>
    rename(make = vehicle_make, model = vehicle_model, model_year = vehicle_model_year,
           fuel_type = vehicle_fuel_type, fuel_type_group = vehicle_fuel_type_group,
           weight = vehicle_weight) |>
    rename(any_of(c(category = "vehicle_category", gvw_class = "vehicle_gvw_class")))

  log(s, "pass 2: state x county")
  county <- ds |>
    group_by(state_name, county_name) |>
    summarise(vehicles = sum(vc, na.rm = TRUE), rows = n()) |>
    mutate(vehicles = cast(vehicles, float64())) |>
    collect()

  if (ragged) unlink(read_from)
  list(detail = detail, county = county,
       meta = list(snapshot = s, source = src, header = header, csv_lines = csv_lines,
                   footer_lines = footer_lines, ragged_footer = ragged))
}

agg_parquet <- function(s) {
  stopifnot(file.exists(file.path(pq_root, paste0("_SUCCESS_", s))))
  ds <- open_dataset(pq_root) |> filter(snapshot == !!s)
  log(s, "pass 1: make x model x model year x fuel x category x GVW class")
  detail <- ds |>
    group_by(make, model, model_year, fuel_type, fuel_type_group, category, gvw_class) |>
    summarise(vehicles = sum(vehicle_count, na.rm = TRUE), rows = n(),
              na_count = sum(is.na(vehicle_count))) |>
    mutate(vehicles = cast(vehicles, float64())) |>
    collect() |>
    mutate(model_year = as.character(model_year), weight = NA_character_)
  log(s, "pass 2: state x county")
  county <- ds |>
    group_by(state_name, county_name) |>
    summarise(vehicles = sum(vehicle_count, na.rm = TRUE), rows = n()) |>
    mutate(vehicles = cast(vehicles, float64())) |>
    collect()
  list(detail = detail, county = county,
       meta = list(snapshot = s, source = file.path(pq_root, paste0("snapshot=", s)),
                   header = names(ds), csv_lines = NA_real_, footer_lines = character(),
                   ragged_footer = FALSE))
}

if (identical(mode, "agg")) {
  s <- args[2]
  stopifnot(s %in% snapshots)
  t0  <- Sys.time()
  res <- if (s %in% pq_snaps) agg_parquet(s) else agg_csv(s)
  res$meta$rows     <- sum(res$detail$rows)
  res$meta$vehicles <- sum(res$detail$vehicles)
  res$meta$na_count <- sum(res$detail$na_count)
  res$meta$minutes  <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
  stopifnot(isTRUE(all.equal(sum(res$county$vehicles), res$meta$vehicles)))
  if (!is.na(res$meta$csv_lines)) {
    # header + data rows + footer lines = lines in the file
    expect <- res$meta$csv_lines - 1 - length(res$meta$footer_lines)
    cat(sprintf("%s: rows read %s vs csv data lines %s\n", s,
                format(res$meta$rows, big.mark = ","), format(expect, big.mark = ",")))
    res$meta$rows_match <- res$meta$rows == expect
  }
  saveRDS(res, file.path(parts, paste0("agg_", s, ".rds")))
  cat(sprintf("%s: %s vehicles, %s rows, %s detail groups, NA counts %s, footers %s, %.1f min\n",
              s, format(res$meta$vehicles, big.mark = ","), format(res$meta$rows, big.mark = ","),
              format(nrow(res$detail), big.mark = ","), res$meta$na_count,
              length(res$meta$footer_lines), res$meta$minutes))
  if (length(res$meta$footer_lines)) cat("footer lines:", str_sub(res$meta$footer_lines, 1, 60), sep = "\n  ")
  quit(save = "no")
}

## ------------------------------------------------------------ combine ----
# Output: national_mm_panel.csv, one row per
#   snapshot x make_raw x model_raw x model_year x fuel_type_group x fuel_type
# (the finest level the sources share). `make`, `model`, `powertrain` and
# `powertrain_fixed` are derived columns: several raw names can map to one
# `make` x `model`, so always sum `vehicles` over the keys you group by.
stopifnot(identical(mode, "combine"))
files <- file.path(parts, paste0("agg_", snapshots, ".rds"))
if (!all(file.exists(files))) stop("missing parts: ", paste(snapshots[!file.exists(files)], collapse = ", "))
unlink(file.path(out, "_SUCCESS"))
res <- map(set_names(files, snapshots), readRDS)

clean <- \(x) na_if(str_squish(x), "")
txt   <- c("make", "model", "fuel_type", "fuel_type_group", "category", "gvw_class", "weight", "model_year")
raw <- map(res, \(r) ungroup(r$detail)) |>
  list_rbind(names_to = "snapshot") |>
  mutate(padded = coalesce(make != str_squish(make), FALSE) | coalesce(model != str_squish(model), FALSE) |
           coalesce(fuel_type != str_squish(fuel_type), FALSE) |
           coalesce(fuel_type_group != str_squish(fuel_type_group), FALSE),
         across(all_of(txt), clean),
         make_raw = str_to_upper(make), model_raw = str_to_upper(model),
         my_ok = is.na(model_year) | str_detect(model_year, "^[0-9]{4}$"),
         model_year = as.integer(if_else(my_ok, model_year, NA_character_)))

hazards <- raw |>
  summarise(detail_groups = n(), padded_groups = sum(padded), bad_model_year_groups = sum(!my_ok),
            vehicles_no_model_year = sum(vehicles[is.na(model_year)]),
            vehicles_blank_make = sum(vehicles[is.na(make_raw)]),
            vehicles_blank_model = sum(vehicles[is.na(model_raw)]),
            vehicles_blank_fuel_type = sum(vehicles[is.na(fuel_type)]),
            vehicles_blank_fuel_group = sum(vehicles[is.na(fuel_type_group)]),
            na_counts = sum(na_count), .by = snapshot)

detail <- raw |>
  summarise(vehicles = sum(vehicles),
            .by = c(snapshot, make_raw, model_raw, model_year, fuel_type_group, fuel_type))

## 1. powertrain as labelled -----------------------------------------------
# The detailed fuel type decides; the group is used only when the detailed
# type is blank. (Before 2021 the group "Hybrid" holds both plug-in and
# conventional hybrids, and "Other" holds CNG, LPG, ethanol and hydrogen, so
# the group alone cannot give the powertrain.)
#   FCEV   fuel type or group mentions hydrogen
#   PHEV   fuel type mentions "plug", or is "Electric with Gas Generator"
#   BEV    fuel type is "Electric" (also "24kw Electric~Electric" etc.)
#   HEV    any other fuel type that mentions "hybrid", except mild hybrids
#   ICE    everything else with a fuel type: gasoline, flex, diesel, biodiesel,
#          CNG, LPG, ethanol, methanol, and "Gas/Electric Mild Hybrid" (a level
#          new in 2025Q4, split out of Gasoline)
#   Other  fuel type blank and group blank / "Other" / "Unspecified"
label_powertrain <- function(fuel_type, fuel_type_group) {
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
detail <- detail |> mutate(powertrain = label_powertrain(fuel_type, fuel_type_group))

## 2. make / model crosswalk -------------------------------------------------
# Experian's names change between file vintages: 2014 -> 2015 (GM vans,
# Miata), 2016 -> 2017 (Lexus RX350 -> RX), 2020 -> 2021 (F150 -> F-150,
# "C CLASS" -> "C-CLASS", Wrangler split into Wrangler / Wrangler Unlimited,
# hybrids given their own model names, ...) and 2021 -> 2022 (E-350).
# Four steps, each recorded in model_crosswalk.csv:
#   a. make fixes (spelling; Hyundai "Genesis G80" -> Genesis "G80")
#   b. spelling key: punctuation and letter/digit spacing ignored, word order
#      ignored, the filler words CLASS / SERIES / VAN(S) dropped
#   c. powertrain suffixes (HYBRID, PRIME, EV, ENERGI, ...) folded into the
#      base model when the base model exists for that make; the powertrain
#      column keeps the variants apart
#   d. families: within a make, between two consecutive year-end files, a name
#      that loses model-year cohorts aged 2+ is joined to the similarly named
#      name that gains the same cohorts. Joined names share one `model`.
make_fix <- c("ROLLS ROYCE" = "ROLLS-ROYCE", "DODGE FREIGHTLINER" = "DODGE")
xw <- detail |>
  summarise(vehicles = sum(vehicles), first_snapshot = min(snapshot), last_snapshot = max(snapshot),
            .by = c(make_raw, model_raw)) |>
  mutate(make = coalesce(unname(make_fix[make_raw]), make_raw, "(BLANK)"),
         model_a = coalesce(model_raw, "(BLANK)"),
         hy_gen = make == "HYUNDAI" & str_detect(model_a, "^GENESIS G[0-9]"),
         model_a = if_else(hy_gen, str_remove(model_a, "^GENESIS "), model_a),
         make = if_else(hy_gen, "GENESIS", make)) |>
  select(-hy_gen)

split_tokens <- function(x) {
  x |> str_replace_all("[^A-Z0-9]+", " ") |>
    str_replace_all("(?<=[A-Z])(?=[0-9])|(?<=[0-9])(?=[A-Z])", " ") |>
    str_squish() |> str_split(" ")
}
model_key <- function(x) {
  # "RAM VAN 1500" must not collapse onto the "RAM 1500" pickup
  drop <- map(x, \(nm) c("", "CLASS", "SERIES", "VANS", if (!str_detect(nm, "RAM VAN|RAM WAGON")) "VAN"))
  k <- map2_chr(split_tokens(x), drop, \(tk, dr) paste(sort(setdiff(tk, dr)), collapse = " "))
  if_else(k == "", x, k)
}
pt_suffix <- " (PLUG-IN HYBRID|HYBRID|ENERGI|PLUG-IN|ELECTRIC|EV|PRIME|FUEL CELL|PHEV)$"
xw <- xw |>
  mutate(key_a = model_key(model_a), base = str_remove(model_a, pt_suffix), key_base = model_key(base))
have_key <- xw |> distinct(make, key_a) |> mutate(have = TRUE)
xw <- xw |>
  left_join(have_key, by = join_by(make, key_base == key_a)) |>
  mutate(folded = base != model_a & coalesce(have, FALSE),
         key = if_else(folded, key_base, key_a))
# name for each key: the unfolded raw name with the most vehicles in the
# latest snapshot that has the key (so the newest spelling wins: "F-150")
latest <- detail |>
  left_join(xw |> select(make_raw, model_raw, make, model_a, base, key, folded), by = join_by(make_raw, model_raw), na_matches = "na") |>
  summarise(vehicles = sum(vehicles), .by = c(snapshot, make, key, model_a, base, folded)) |>
  filter(snapshot == max(snapshot), .by = c(make, key))
key_name <- latest |>
  arrange(folded, desc(vehicles)) |>
  slice_head(n = 1, by = c(make, key)) |>
  # only folded names left in the latest snapshot ("C-MAX HYBRID"): use the base
  transmute(make, key, model_b = if_else(folded, base, model_a))
xw <- xw |> left_join(key_name, by = join_by(make, key))
stopifnot(!anyNA(xw$model_b))

year_end <- snapshots[str_ends(snapshots, "Q4")]
coh_b <- detail |>
  filter(snapshot %in% year_end, !is.na(model_year)) |>
  left_join(xw |> select(make_raw, model_raw, make, model_b), by = join_by(make_raw, model_raw), na_matches = "na") |>
  mutate(year = as.integer(str_sub(snapshot, 1, 4))) |>
  summarise(n = sum(vehicles), .by = c(year, make, model_b, model_year))

pair_up <- function(n, keys) {
  full_join(rename(n, n_t = n), n |> mutate(year = year - 1L) |> rename(n_t1 = n),
            by = c("year", "model_year", keys)) |>
    filter(year %in% 2014:2024) |>
    mutate(across(c(n_t, n_t1), \(x) coalesce(x, 0)), age = year - model_year)
}

min_move <- 2000   # vehicles; smaller moves between names are left alone
# Two names are "similar" if they share a distinctive word (2+ characters,
# not a generic word such as SUPER DUTY / CLASSIC / SPORT), if one is the
# other plus extra words ("X5" / "X5 M"), or if one starts with the other
# once spaces and punctuation are removed ("RX" / "RX350", "LEMANS" / "LE MANS").
generic <- c("SUPER", "DUTY", "CLASSIC", "SPORT", "HD", "VAN", "VANS", "CAB", "CHASSIS", "GRAND", "LIMITED",
             "PICKUP", "NEW", "SERIES", "CLASS", "HEAVY", "WAGON", "COUPE", "CONVERTIBLE", "SEDAN", "HYBRID",
             "TRUCK", "CONTROL", "FORWARD", "MOTORHOME", "DOOR", "HARDTOP", "PLUS", "XL", "LX", "SE")
contains <- function(a, b) {
  ta <- split_tokens(a)[[1]]; tb <- split_tokens(b)[[1]]
  all(ta %in% tb) || all(tb %in% ta)
}
affine <- function(a, b) {
  ta <- split_tokens(a)[[1]]; tb <- split_tokens(b)[[1]]
  shared <- setdiff(intersect(ta, tb), generic)
  ca <- str_remove_all(a, "[^A-Z0-9]"); cb <- str_remove_all(b, "[^A-Z0-9]")
  any(nchar(shared) >= 2) || contains(a, b) ||
    (min(nchar(ca), nchar(cb)) >= 2 && (str_starts(ca, fixed(cb)) || str_starts(cb, fixed(ca))))
}
link_break <- function(x) {
  # x: one make, one pair of year-end files; cohorts aged 2+ at the first file
  tot <- x |> summarise(loss = sum(loss), gain = sum(gain), .by = model_b)
  losers  <- tot$model_b[tot$loss >= min_move]
  gainers <- tot$model_b[tot$gain >= min_move]
  if (!length(gainers)) return(NULL)
  mys <- as.character(sort(unique(x$model_year)))
  to_mat <- function(nm, col) {
    m <- matrix(0, length(nm), length(mys), dimnames = list(nm, mys))
    xx <- x[x$model_b %in% nm, ]
    m[cbind(xx$model_b, as.character(xx$model_year))] <- xx[[col]]
    m
  }
  g <- to_mat(gainers, "gain"); g0 <- rowSums(g)
  found <- list()
  if (length(losers)) {
    l <- to_mat(losers, "loss"); l0 <- rowSums(l)
    aff <- outer(losers, gainers, Vectorize(affine))
    repeat {
      ov <- outer(seq_along(losers), seq_along(gainers), Vectorize(\(i, j) sum(pmin(l[i, ], g[j, ]))))
      ov[!aff] <- 0
      k <- which(ov == max(ov), arr.ind = TRUE)[1, ]
      best <- ov[k[1], k[2]]
      if (best < max(min_move, 0.25 * min(l0[k[1]], g0[k[2]]))) break
      found[[length(found) + 1]] <- tibble(from = losers[k[1]], to = gainers[k[2]], moved = best, rule = "loser-gainer")
      m <- pmin(l[k[1], ], g[k[2], ]); l[k[1], ] <- l[k[1], ] - m; g[k[2], ] <- g[k[2], ] - m
    }
  }
  # a gainer still unexplained: a parent name ("EXPLORER" for "EXPLORER SPORT")
  # that lost at least half as much in the same model years, even if that is
  # only a few percent of the parent
  left <- rowSums(g)
  for (gn in gainers[left >= min_move & left >= 0.5 * g0]) {
    cand <- setdiff(unique(x$model_b), gn)
    cand <- cand[map_lgl(cand, \(cn) contains(cn, gn))]
    if (!length(cand)) next
    sl <- to_mat(cand, "soft_loss")
    ov <- map_dbl(cand, \(cn) sum(pmin(sl[cn, ], g[gn, ])))
    if (max(ov) >= 0.5 * left[[gn]])
      found[[length(found) + 1]] <- tibble(from = cand[which.max(ov)], to = gn, moved = max(ov), rule = "parent-child")
  }
  bind_rows(found)
}
br <- pair_up(coh_b, c("make", "model_b")) |>
  filter(age >= 2) |>
  mutate(s = sum(n_t1) / sum(n_t), .by = c(year, model_year)) |>
  mutate(soft_loss = pmax(s * n_t - n_t1, 0),
         loss = if_else(n_t1 < 0.95 * s * n_t, soft_loss, 0),
         gain = pmax(n_t1 - n_t, 0))
auto_links <- br |> group_split(year, make) |>
  map(\(x) { r <- link_break(x); if (is.null(r) || !nrow(r)) NULL else mutate(r, year = x$year[1], make = x$make[1]) }) |>
  list_rbind()
# links the name rule cannot see (no shared word), checked by hand against the
# cohort counts, and one false link to drop
manual_links <- tribble(
  ~make,       ~from,             ~to,
  "NISSAN",    "PICKUP",          "TRUCK",
  "MINI",      "COOPER",          "HARDTOP 2 DOOR",
  "MINI",      "COOPER",          "HARDTOP 4 DOOR",
  "CHEVROLET", "COMMERCIAL VANS", "EXPRESS 3500",
  "CHEVROLET", "COMMERCIAL VANS", "G30",
  "CHEVROLET", "STEP VAN",        "P30",
  "MAZDA",     "PICKUP",          "B2200",
  "MAZDA",     "PICKUP",          "B2300",
  "MAZDA",     "PICKUP",          "B2000",
  "BMW",       "M2",              "2 SERIES",
  "BMW",       "M3",              "3 SERIES",
  "BMW",       "M4",              "4 SERIES",
  "BMW",       "M5",              "5 SERIES",
  "BMW",       "M6",              "6 SERIES",
  "BMW",       "ALPINA",          "7 SERIES",
  "SATURN",    "L-SERIES",        "L200",
  "SATURN",    "L-SERIES",        "L300",
  "SATURN",    "L-SERIES",        "L100",
  "SATURN",    "L-SERIES",        "LS1",
  "SATURN",    "L-SERIES",        "LS2",
  "SATURN",    "L-SERIES",        "LW200",
  "SATURN",    "L-SERIES",        "LW300",
  "MINI",      "COOPER",          "CONVERTIBLE",
  "MINI",      "COOPER",          "COUPE",
  "MINI",      "COOPER",          "ROADSTER",
  "MINI",      "COOPER",          "PACEMAN",
  "CHEVROLET", "MALIBU",          "CLASSIC",
  "CHEVROLET", "SILVERADO 1500",  "SILVERADO 1500HD",
  "GMC",       "SIERRA 1500",     "SIERRA 1500HD",
  "GMC",       "SAVANA 2500",     "VANDURA",
  "MAZDA",     "MAZDA3",          "MAZDASPEED3",
  "MAZDA",     "MAZDA6",          "MAZDASPEED6",
  "JEEP",      "CJ-8",            "SCRAMBLER",
  "INFINITI",  "IPL G",           "G37") |>
  mutate(moved = NA_real_, rule = "manual", year = NA_integer_)
veto_links <- tribble(
  ~make,       ~from,                          ~to,
  "FORD",      "F-350 SUPER DUTY CHASSIS/CAB", "TRANSIT 350 HD",
  "FORD",      "F-350",                        "E-350 SUPER DUTY",     # pickup vs van
  "CHEVROLET", "C/K3500 SILVERADO",            "EXPRESS 3500",         # pickup vs van
  "GMC",       "G3500 VANS",                   "SIERRA 3500",          # van vs pickup
  "RAM",       "3500",                         "PROMASTER 3500")       # pickup vs van
links <- bind_rows(auto_links, manual_links) |>
  anti_join(veto_links, by = join_by(make, from, to))
known <- xw |> distinct(make, model_b)
stopifnot(nrow(anti_join(manual_links, known, by = join_by(make, from == model_b))) == 0,
          nrow(anti_join(manual_links, known, by = join_by(make, to == model_b))) == 0)

# connected names -> one family, named after its member with most vehicles
fam <- known |> mutate(family = model_b)
repeat {
  nxt <- bind_rows(fam,
                   links |> inner_join(fam, by = join_by(make, from == model_b)) |> transmute(make, model_b = to, family),
                   links |> inner_join(fam, by = join_by(make, to == model_b)) |> transmute(make, model_b = from, family)) |>
    summarise(family = min(family), .by = c(make, model_b))
  if (identical(arrange(nxt, make, model_b), arrange(fam, make, model_b))) break
  fam <- nxt
}
# family name: a member whose words are part of every other member's name
# ("WRANGLER" for "WRANGLER UNLIMITED") if it holds 20%+ of the family in the
# family's latest snapshot; otherwise the largest member in that snapshot
fam_latest <- detail |>
  left_join(xw |> select(make_raw, model_raw, make, model_b), by = join_by(make_raw, model_raw), na_matches = "na") |>
  left_join(fam, by = join_by(make, model_b)) |>
  summarise(vehicles = sum(vehicles), .by = c(snapshot, make, family, model_b)) |>
  filter(snapshot == max(snapshot), .by = c(make, family)) |>
  mutate(share = vehicles / sum(vehicles), members = list(model_b), .by = c(make, family)) |>
  mutate(root = map2_lgl(model_b, members, \(m, all) {
    tm <- split_tokens(m)[[1]]
    all(map_lgl(all, \(o) all(tm %in% split_tokens(o)[[1]])))
  }) & share >= 0.2)
family_rename <- tribble(
  ~make,       ~model_b,                ~better,
  "MINI",      "HARDTOP 2 DOOR",        "COOPER",
  "SATURN",    "L200",                  "L-SERIES",
  "FORD",      "E-350 SUPER DUTY",      "E-350",
  "JAGUAR",    "XK8",                   "XK",
  "CHEVROLET", "P30 MOTORHOME CHASSIS", "P30",
  "CHEVROLET", "30",                    "C/K 30")
fam_name <- fam_latest |>
  arrange(desc(root), desc(vehicles)) |>
  slice_head(n = 1, by = c(make, family)) |>
  left_join(family_rename, by = join_by(make, model_b)) |>
  transmute(make, family, model = coalesce(better, model_b))
xw <- xw |>
  left_join(fam, by = join_by(make, model_b)) |>
  left_join(fam_name, by = join_by(make, family)) |>
  mutate(step = case_when(model != model_b ~ "family",
                          folded ~ "powertrain suffix folded",
                          model_b != coalesce(model_raw, "(BLANK)") | make != coalesce(make_raw, "(BLANK)") ~ "spelling",
                          TRUE ~ "unchanged")) |>
  select(make_raw, model_raw, make, model, step, vehicles, first_snapshot, last_snapshot) |>
  arrange(make, model, desc(vehicles))
detail <- detail |>
  left_join(xw |> select(make_raw, model_raw, make, model), by = join_by(make_raw, model_raw), na_matches = "na")
stopifnot(!anyNA(detail$make), !anyNA(detail$model))

## 3. consistent powertrain ---------------------------------------------------
# a. The 2014 and 2015 files have no plug-in label. Their "Electric~Gasoline
#    Hybrid" is a plug-in hybrid for some models (Volt, Fusion Energi, Accord
#    Plug-in) and a conventional hybrid for others (2005-12 Ford hybrids). It
#    is read as PHEV when the 2016 file labels that make x model x model year
#    plug-in and no longer uses "Electric~Gasoline Hybrid" for it.
# b. Within a make x model x model year, a label is "core" if it is present
#    (>= 0.1% of the cohort) in at least half of the snapshots in which the
#    cohort has 20+ vehicles. Core labels are kept, so genuine variants (RAV4
#    gasoline / hybrid) stay apart. Other labels -- blanks, strays, and labels
#    used by only a few file vintages (Volt "hybrid" in 2014-15, i8 "electric"
#    in 2015, Model S blank in 2014) -- move to the largest core label, an
#    electrified one if the stray label is electrified and one is core.
# c. Manual rules for cases the data cannot settle (see below).
# Not fixable by relabelling: plug-ins labelled the same as hybrids of the
# same model in 2014-15 (C-MAX Energi, Prius Plug-in); residual_discontinuities.csv
# lists what remains.
elec <- c("HEV", "PHEV", "BEV", "FCEV")
ref16 <- detail |> filter(snapshot == "2016Q4") |>
  summarise(phev16 = sum(vehicles[powertrain == "PHEV"]),
            egh16 = sum(vehicles[coalesce(fuel_type, "") == "Electric~Gasoline Hybrid"]),
            .by = c(make, model, model_year))
detail <- detail |>
  left_join(ref16, by = join_by(make, model, model_year)) |>
  mutate(pt0 = if_else(snapshot %in% c("2014Q4", "2015Q4") & coalesce(fuel_type, "") == "Electric~Gasoline Hybrid" &
                         coalesce(phev16, 0) > 0 & coalesce(egh16, 0) == 0, "PHEV", powertrain)) |>
  select(-phev16, -egh16)
lab <- detail |>
  summarise(n = sum(vehicles), .by = c(snapshot, make, model, model_year, pt0)) |>
  mutate(cohort = sum(n), .by = c(snapshot, make, model, model_year)) |>
  filter(cohort >= 20) |>
  mutate(n_exist = n_distinct(snapshot), .by = c(make, model, model_year)) |>
  filter(n >= 0.001 * cohort) |>
  summarise(present = n_distinct(snapshot), n_exist = first(n_exist), total = sum(n),
            .by = c(make, model, model_year, pt0)) |>
  mutate(core = pt0 != "Other" & present >= 0.5 * n_exist)
core_sum <- lab |> filter(core) |> arrange(desc(total)) |>
  summarise(dom = first(pt0), dom_elec = first(pt0[pt0 %in% elec]), .by = c(make, model, model_year))
detail <- detail |>
  left_join(core_sum, by = join_by(make, model, model_year)) |>
  left_join(lab |> select(make, model, model_year, pt0, core), by = join_by(make, model, model_year, pt0)) |>
  mutate(core = coalesce(core, FALSE),
         powertrain_fixed = case_when(
           is.na(dom) ~ pt0,                       # no core label at all: leave as labelled
           core ~ pt0,
           pt0 %in% elec & !is.na(dom_elec) ~ dom_elec,
           TRUE ~ dom),
         # manual rules
         powertrain_fixed = case_when(
           make == "TESLA" ~ "BEV",
           # i3: battery-electric and range-extender versions carry one label
           # ("Electric") in the 2015-2020 files and two from 2021, so they
           # cannot be followed separately; both are counted as BEV
           make == "BMW" & model == "I3" ~ "BEV",
           # labelled "Electric" before 2021, "Hydrogen Fuel Cell" after
           coalesce(model_raw, "") == "TUCSON FUEL CELL" ~ "FCEV",
           TRUE ~ powertrain_fixed)) |>
  select(-pt0, -dom, -dom_elec, -core)

## 4. panel --------------------------------------------------------------------
snap_time <- \(s) as.integer(str_sub(s, 1, 4)) + as.integer(str_sub(s, 6, 6)) / 4
panel <- detail |>
  transmute(snapshot, snap_time = snap_time(snapshot), make, model, make_raw, model_raw, model_year,
            fuel_type_group, fuel_type, powertrain, powertrain_fixed, vehicles = as.integer(round(vehicles))) |>
  arrange(snapshot, make, model, model_year, powertrain_fixed, fuel_type_group, fuel_type, make_raw, model_raw)

## 5. checks and side tables ---------------------------------------------------
reference <- c("2014Q4" = 250818417, "2015Q4" = 257661436, "2016Q4" = 262911517, "2017Q4" = 268539913,
               "2018Q4" = 272342295, "2019Q4" = 276554917, "2020Q4" = 278469095, "2021Q4" = 280787572,
               "2022Q4" = 283449616, "2023Q4" = 287070000, "2024Q2" = 288532413, "2024Q4" = 289442179,
               "2025Q4" = 293838699, "2026Q1" = 295337013, "2026Q2" = 297206672)
county <- map(res, \(r) ungroup(r$county) |>
                mutate(cn = str_squish(coalesce(county_name, ""))) |>
                summarise(vehicles_unassigned_county = sum(vehicles[cn == "" | str_detect(cn, regex("unassign|unknown", ignore_case = TRUE))]),
                          vehicles_no_state = sum(vehicles[is.na(state_name) | str_squish(state_name) == ""]),
                          states = n_distinct(state_name))) |>
  list_rbind(names_to = "snapshot")
meta <- map(res, \(r) tibble(source = r$meta$source, csv_lines = r$meta$csv_lines,
                             source_rows = r$meta$rows, footer_lines = length(r$meta$footer_lines),
                             rows_match_csv = r$meta$rows_match %||% NA,
                             columns = length(r$meta$header))) |>
  list_rbind(names_to = "snapshot")
checks <- panel |>
  summarise(panel_rows = n(), vehicles = sum(vehicles), .by = snapshot) |>
  mutate(reference = unname(reference[snapshot]),
         reference_kind = if_else(snapshot %in% pq_snaps, "verified Parquet total",
                                  "independent file, unassigned counties excluded"),
         diff = vehicles - reference, diff_pct = 100 * diff / reference,
         parts_vehicles = map_dbl(res[snapshot], \(r) r$meta$vehicles)) |>
  left_join(county, by = join_by(snapshot)) |>
  left_join(meta, by = join_by(snapshot)) |>
  left_join(hazards, by = join_by(snapshot))
print(as.data.frame(checks |> select(snapshot, vehicles, reference, diff, diff_pct, vehicles_unassigned_county, footer_lines)))

pt_totals <- panel |>
  pivot_longer(c(powertrain, powertrain_fixed), names_to = "version", values_to = "pt") |>
  summarise(vehicles = sum(vehicles), .by = c(snapshot, version, pt)) |>
  pivot_wider(names_from = version, values_from = vehicles, values_fill = 0) |>
  arrange(pt, snapshot)
label_map <- panel |>
  mutate(files = case_when(snapshot <= "2020Q4" ~ "v2014_2020", TRUE ~ "v2021_2026")) |>
  summarise(vehicles = sum(vehicles), .by = c(fuel_type_group, fuel_type, powertrain, files)) |>
  pivot_wider(names_from = files, values_from = vehicles, values_fill = 0) |>
  arrange(powertrain, fuel_type_group, fuel_type)
reassigned <- panel |>
  filter(powertrain != powertrain_fixed) |>
  summarise(vehicles = sum(vehicles), .by = c(snapshot, make, model, powertrain, powertrain_fixed)) |>
  summarise(max_vehicles_in_a_snapshot = max(vehicles), snapshots = paste(snapshot, collapse = " "),
            .by = c(make, model, powertrain, powertrain_fixed)) |>
  arrange(desc(max_vehicles_in_a_snapshot))

# what the crosswalk and the powertrain fix leave: cohorts aged 2+ that still
# jump or collapse between year-end files
coh <- panel |> filter(snapshot %in% year_end) |>
  mutate(year = as.integer(str_sub(snapshot, 1, 4))) |>
  summarise(n = sum(vehicles), .by = c(year, make, model, powertrain_fixed, model_year))
residual <- pair_up(coh, c("make", "model", "powertrain_fixed")) |>
  filter(age >= 2) |>
  summarise(n_t = sum(n_t), n_t1 = sum(n_t1), .by = c(year, make, model, powertrain_fixed)) |>
  filter(pmax(n_t, n_t1) >= 500, n_t1 > 1.05 * n_t | n_t1 < 0.75 * n_t) |>
  mutate(pair = paste0(year, "/", str_sub(year + 1L, 3, 4)), ratio = n_t1 / n_t) |>
  select(pair, make, model, powertrain_fixed, n_t, n_t1, ratio) |>
  arrange(desc(abs(n_t1 - n_t)))

# vehicle scope: GVW class and category exist only from 2023Q4; the 2014-2022
# files carry a weight field instead (a mix of curb and gross weights)
scope <- bind_rows(
  raw |> filter(snapshot >= "2023Q4") |>
    summarise(vehicles = sum(vehicles), .by = c(snapshot, category, gvw_class)) |>
    mutate(measure = "category x gvw_class", level = paste(coalesce(category, "(blank)"), "/ GVW class", coalesce(gvw_class, "(blank)"))),
  raw |> filter(snapshot <= "2023Q4") |>
    mutate(w = suppressWarnings(as.numeric(weight)),
           level = case_when(is.na(w) | w <= 0 ~ "blank", w <= 6000 ~ "<= 6,000 lb", w <= 8500 ~ "6,001-8,500",
                             w <= 10000 ~ "8,501-10,000", w <= 14000 ~ "10,001-14,000", w <= 19500 ~ "14,001-19,500",
                             TRUE ~ "> 19,500")) |>
    summarise(vehicles = sum(vehicles), .by = c(snapshot, level)) |>
    mutate(measure = "weight field")) |>
  select(snapshot, measure, level, vehicles) |> arrange(measure, level, snapshot)

write_csv(checks, file.path(out, "panel_checks.csv"))
write_csv(xw, file.path(out, "model_crosswalk.csv"), na = "")
write_csv(links |> select(make, year, from, to, moved, rule) |> arrange(make, year, from), file.path(out, "model_family_links.csv"), na = "")
write_csv(label_map, file.path(out, "powertrain_label_mapping.csv"), na = "")
write_csv(pt_totals, file.path(out, "powertrain_totals_by_snapshot.csv"))
write_csv(reassigned, file.path(out, "powertrain_reassigned.csv"))
write_csv(residual, file.path(out, "residual_discontinuities.csv"))
write_csv(scope, file.path(out, "scope_by_snapshot.csv"))
write_csv(panel, file.path(out, "national_mm_panel.csv"), na = "")

key <- c("snapshot", "make_raw", "model_raw", "model_year", "fuel_type_group", "fuel_type")
ok <- c(
  all_snapshots     = setequal(unique(panel$snapshot), snapshots),
  parquet_exact     = all(checks$diff[checks$snapshot %in% pq_snaps] == 0),
  older_within_1pct = all(abs(checks$diff_pct[!checks$snapshot %in% pq_snaps]) < 1),
  equals_parts      = all(checks$vehicles == checks$parts_vehicles),
  rows_match_csv    = all(checks$rows_match_csv %in% c(TRUE, NA)),
  no_na_counts      = all(checks$na_counts == 0) && !anyNA(panel$vehicles),
  key_unique        = !any(duplicated(panel[key])),
  model_year_typed  = !anyNA(panel$model_year),
  labels_complete   = all(c(panel$powertrain, panel$powertrain_fixed) %in% c("ICE", "HEV", "PHEV", "BEV", "FCEV", "Other")))
print(ok)
cat("panel rows:", nrow(panel), " makes:", n_distinct(panel$make), " make x model:", nrow(distinct(panel, make, model)),
    " (raw:", nrow(distinct(panel, make_raw, model_raw)), ")\n")
if (!all(ok)) stop("checks failed: ", paste(names(ok)[!ok], collapse = ", "))
invisible(file.create(file.path(out, "_SUCCESS")))
cat("OK\n")
