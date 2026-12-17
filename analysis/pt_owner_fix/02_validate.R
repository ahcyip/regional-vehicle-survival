# Before / after checks of the consistency repair (kestrel/pt_owner_fix_apply.R): powertrain cohorts across files,
# owner-type rates in the re-coded states, county totals. "before" = the files as they stood, with the doubled county
# copies of 2023 and 2025 dropped as survival.qmd does; "after" = analysis/pt_owner_fix/corrected/.
suppressPackageStartupMessages({library(tidyverse); library(data.table)}); options(width = 230, pillar.sigfig = 4)
R <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival"; W <- file.path(R, "analysis/pt_owner_fix")
I <- "C:/Users/ayip/OneDrive - NREL (1)/from eagle/experian/"
wrong <- tribble(~state_name, ~county_name, ~code,
  "Maryland","Baltimore","24510","Maryland","Baltimore City","24005","Missouri","Saint Louis","29510","Missouri","Saint Louis City","29189",
  "Virginia","Bedford","51515","Virginia","Fairfax","51600","Virginia","Fairfax City","51059","Virginia","Franklin","51620","Virginia","Franklin City","51067",
  "Virginia","Richmond","51760","Virginia","Richmond City","51159","Virginia","Roanoke","51770","Virginia","Roanoke City","51161")
stem <- \(y) if (y == 2024) "exp_2024_stock_interim_alt_file" else paste0("exp_", y, "_stock_interim")
rd <- function(path, y, drop_copies) {
  code <- intersect(c("Region", "FIPS_5"), names(fread(path, nrows = 0)))
  d <- fread(path, colClasses = list(character = code), na.strings = c("NA", "")) |> as_tibble() |> rename(code = all_of(code))
  if (drop_copies && y >= 2023) d <- d |> anti_join(wrong, by = join_by(state_name, county_name, code))
  d |> filter(!is.na(vehicle_model_year), !str_detect(state_name, "rows\\)")) |>
    mutate(state_name = if_else(state_name %in% c("Dist. Of Columbia", "District Of Columbia"), "District of Columbia", state_name),
           cls = case_when(yip_tempo_class %in% c("Compact", "Midsize") ~ "Car", yip_tempo_class == "SUV" ~ "SUV", yip_tempo_class == "Pickup" ~ "Pickup")) |>
    summarise(n = sum(stock), .by = c(state_name, regtype, vehicle_model_year, cls, Tech)) |> rename(my = vehicle_model_year) |> mutate(year = y)
}
cache <- file.path(W, "validate_cache.rds")
if (!file.exists(cache) || "rebuild" %in% commandArgs(TRUE)) {
  b <- map(2014:2025, \(y) { p <- paste0(I, stem(y), "_before_ptownerfix.csv"); if (!file.exists(p)) p <- paste0(I, stem(y), ".csv"); rd(p, y, TRUE) }) |> list_rbind() |> mutate(v = "before")
  a <- map(2014:2025, \(y) rd(file.path(W, "corrected", paste0(stem(y), ".csv")), y, TRUE)) |> list_rbind() |> mutate(v = "after")
  d <- bind_rows(b, a); saveRDS(d, cache)
} else d <- readRDS(cache)
pair <- function(z, keys) z |> inner_join(z |> mutate(year = year - 1L) |> rename(n2 = n), by = c(keys, "year", "my", "v")) |> mutate(age = year - my)

cat("== totals by file (millions): before (copies dropped) and after\n")
d |> summarise(m = round(sum(n) / 1e6, 3), .by = c(v, year)) |> pivot_wider(names_from = v, values_from = m) |> print(n = 12)

cat("\n== national stock by powertrain (thousands)\n")
d |> filter(Tech %in% c("BEV", "PHEV", "FCEV")) |> summarise(k = round(sum(n) / 1e3, 1), .by = c(v, Tech, year)) |> pivot_wider(names_from = year, values_from = k) |> arrange(Tech, desc(v)) |> print()

cat("\n== annual 'survival' of plug-in cohorts, ages 2-8, all light-duty classes, by year-pair (percent): should be near the ICE rate\n")
nat <- d |> filter(!is.na(cls)) |> summarise(n = sum(n), .by = c(v, Tech, my, year))
pair(nat, "Tech") |> filter(between(age, 2, 8), Tech %in% c("BEV", "PHEV", "ICEV_Gasoline")) |>
  summarise(s = round(100 * sum(n2) / sum(n), 1), .by = c(v, Tech, year)) |> mutate(pair = sprintf("%d/%02d", year, (year + 1) %% 100)) |> select(-year) |>
  pivot_wider(names_from = pair, values_from = s) |> arrange(Tech, desc(v)) |> print()

cat("\n== PHEV counts by model year across files (thousands), model years 2010-2015\n")
d |> filter(Tech == "PHEV", between(my, 2010, 2015)) |> summarise(k = round(sum(n) / 1e3, 1), .by = c(v, my, year)) |>
  pivot_wider(names_from = year, values_from = k) |> arrange(my, desc(v)) |> print(n = 30)
cat("\n== BEV counts by model year across files (thousands), model years 2011-2016\n")
d |> filter(Tech == "BEV", between(my, 2011, 2016)) |> summarise(k = round(sum(n) / 1e3, 1), .by = c(v, my, year)) |>
  pivot_wider(names_from = year, values_from = k) |> arrange(my, desc(v)) |> print(n = 30)

cat("\n== owner type: share of vehicles aged <=1 coded organisation, by file (percent)\n")
ow <- d |> mutate(age = year - my) |> filter(age <= 1, year <= 2019)
sts <- c("Connecticut", "Indiana", "Massachusetts", "Minnesota", "New Jersey", "New Mexico", "Rhode Island", "South Dakota", "Wyoming")
bind_rows(ow |> filter(state_name %in% sts), ow |> mutate(state_name = "United States")) |>
  summarise(p = round(100 * sum(n[regtype == "orgorflt"]) / sum(n), 1), .by = c(v, state_name, year)) |>
  pivot_wider(names_from = year, values_from = p) |> arrange(state_name, desc(v)) |> print(n = 30)

cat("\n== owner type: annual rate at ages 1-3 by owner type and year-pair (percent), re-coded states and national\n")
o2 <- d |> summarise(n = sum(n), .by = c(v, state_name, regtype, my, year))
o2 <- bind_rows(o2 |> filter(state_name %in% sts), o2 |> summarise(n = sum(n), .by = c(v, regtype, my, year)) |> mutate(state_name = "United States"))
pair(o2, c("state_name", "regtype")) |> filter(between(age, 1, 3), year %in% 2014:2018) |>
  summarise(s = round(100 * sum(n2) / sum(n), 1), .by = c(v, state_name, regtype, year)) |> mutate(pair = sprintf("%d/%02d", year, (year + 1) %% 100)) |> select(-year) |>
  pivot_wider(names_from = pair, values_from = s) |> arrange(state_name, regtype, desc(v)) |> print(n = 60)

cat("\n== unchanged by construction: state x model year x class totals (max absolute difference, before vs after)\n")
d |> summarise(n = sum(n), .by = c(v, state_name, my, cls, year)) |> pivot_wider(names_from = v, values_from = n, values_fill = 0) |>
  summarise(max_abs_diff = max(abs(before - after)), .by = year) |> print(n = 12)
