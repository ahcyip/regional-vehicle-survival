#!/usr/bin/env Rscript
# First-cut decomposition of the change in registrations between two Parquet
# snapshots of the Experian zip-level VIO + demographics data into
#   (a) national scrappage,
#   (b) net migration across geography (state / county / zip), and
#   (c) net transfers between owner groups.
#
# RUN ON A KESTREL COMPUTE NODE (sbatch, debug partition), never a login node:
#   Rscript viod_decompose.R 2024Q4 2025Q4            # full run
#   Rscript viod_decompose.R 2024Q4 2025Q4 Wyoming    # quick one-state test
# Writes small CSVs (aggregates only) to
#   $VIOD_REPORTS/decomp_<a>_<b>/   (or decomp_<a>_<b>_test_<state>/).
#
# Rows are counts per unique combination, not vehicles, so only NET flows are
# identified. Method:
#   cohort key k  = make x model x model_year      (fine key)
#   cohort key k' = category x model_year          (coarse key; what the
#                                                   class x age pipeline uses)
#   S[k] = n2[k] / n1[k] over the whole country    (national survival)
#   for any group G:  expected[G] = sum over snapshot-1 rows in G of S[k] * count
#                     n2[G]       = snapshot-2 count in G, same used cohorts
#                     residual[G] = n2[G] - expected[G]
# Over a complete partition of the country the residuals sum to zero.
# "Used" cohorts are model_year <= first snapshot year - 1; later model years
# are still being sold and are reported separately as new-vehicle additions.
# Used cohorts with n1[k] = 0 nationally have no S: their snapshot-2 vehicles
# are carried in every table as `appeared`. They are inside the coarse-key
# cohorts, so the two residuals are
#   fine:    n2 - expected
#   coarse:  n2 + appeared - expected_coarse
#
# Everything is a lazy Arrow aggregation: the small national cohort table is
# joined to the dataset and only grouped sums are collected.

suppressPackageStartupMessages({
  library(arrow); library(dplyr); library(tidyr); library(readr)
  library(stringr); library(purrr); library(rlang)
})

args  <- commandArgs(trailingOnly = TRUE)
snaps <- args[1:2]
test_state <- if (length(args) >= 3) args[3] else NA_character_
root  <- Sys.getenv("VIOD_PARQUET", "/scratch/ayip/viod_parquet")
out   <- file.path(Sys.getenv("VIOD_REPORTS", "~/viod_reports"),
                   paste0("decomp_", paste(snaps, collapse = "_"),
                          if (!is.na(test_state)) paste0("_test_", str_replace_all(test_state, "\\W+", "_"))))
dir.create(out, recursive = TRUE, showWarnings = FALSE)

done <- file.exists(file.path(root, paste0("_SUCCESS_", snaps)))
if (!all(done)) stop("not converted, or failed its check: ", paste(snaps[!done], collapse = ", "))

base_year    <- as.integer(str_sub(snaps[1], 1, 4))   # age = base_year - model_year
last_used_my <- base_year - 1L
age_cap      <- 30L
blank        <- "(blank)"
log <- \(...) cat(format(Sys.time(), "%H:%M:%S"), ..., "\n")

ds <- open_dataset(root) |> filter(snapshot %in% !!snaps)
if (!is.na(test_state)) ds <- ds |> filter(state_name == !!test_state)

# Arrow joins do not match NA keys, so blank key fields get an explicit level
keyed <- ds |>
  mutate(category   = coalesce(category, blank),
         make       = coalesce(make, blank),
         model      = coalesce(model, blank),
         model_year = coalesce(model_year, -1L),
         vc         = as.numeric(vehicle_count))

## 1. national cohort table ------------------------------------------------
cohort_counts <- keyed |>
  group_by(snapshot, category, make, model, model_year) |>
  summarise(n = sum(vc)) |>
  collect() |> ungroup()

cohorts <- cohort_counts |>
  mutate(snap = if_else(snapshot == snaps[1], "n1", "n2")) |>
  select(-snapshot) |>
  pivot_wider(names_from = snap, values_from = n, values_fill = 0) |>
  mutate(n1_fine = sum(n1), n2_fine = sum(n2), .by = c(make, model, model_year)) |>
  mutate(n1_coarse = sum(n1), n2_coarse = sum(n2), .by = c(category, model_year)) |>
  mutate(
    age = base_year - model_year,
    cls = case_when(
      model_year < 0                    ~ "unknown_my",
      model_year > last_used_my         ~ "new",
      n1_fine == 0 & n1_coarse == 0     ~ "appeared_both",
      n1_fine == 0                      ~ "appeared",
      .default                          = "used"),
    s_fine   = if_else(cls == "used", n2_fine / n1_fine, 0),
    s_coarse = if_else(cls == "used" & n1_coarse > 0, n2_coarse / n1_coarse, 0),
    # used cohorts: single years capped at 30+; new cohorts keep 0, -1, ...
    age_c = case_when(cls == "unknown_my" ~ NA_integer_,
                      cls == "new"        ~ age,
                      .default            = pmin(age, age_cap)),
    band = case_when(cls == "unknown_my" ~ "unknown_my",
                     cls == "new"        ~ "new",
                     age == 1            ~ "1",
                     age <= 8            ~ "2-8",
                     age <= 15           ~ "9-15",
                     .default            = "16+"))

# a fine cohort present at snapshot 1 whose category x model-year cell was
# empty at snapshot 1 would break the coarse zero-sum; count it (expect 0)
coarse_orphans <- cohorts |> filter(cls == "used", n1_coarse == 0) |> summarise(n2 = sum(n2)) |> pull(n2)
log("cohort table:", nrow(cohorts), "category x make x model x MY rows;",
    n_distinct(cohorts$make, cohorts$model, cohorts$model_year), "fine cohorts;",
    "coarse orphans (vehicles):", coarse_orphans)

join_tbl <- cohorts |>
  select(category, make, model, model_year, cls, s_fine, s_coarse, age_c, band) |>
  mutate(model_year = as.integer(model_year), age_c = as.integer(age_c))

joined <- keyed |>
  left_join(join_tbl, by = join_by(category, make, model, model_year)) |>
  mutate(e_fine = vc * s_fine, e_coarse = vc * s_coarse)

# grouped sums by (keys, snapshot, cls), collected
agg <- function(...) {
  joined |>
    group_by(..., snapshot, cls) |>
    summarise(n = sum(vc), e_fine = sum(e_fine), e_coarse = sum(e_coarse)) |>
    collect() |> ungroup()
}

# (keys, snapshot, cls) sums -> one row per key with the decomposition columns
decomp <- function(df, keys) {
  if (anyNA(df$cls)) stop("rows without a cohort match: the join dropped keys")
  df |>
    mutate(s1 = snapshot == snaps[1], used = cls == "used",
           n1              = if_else(s1 & used, n, 0),
           expected        = if_else(s1 & used, e_fine, 0),
           expected_coarse = if_else(s1 & used, e_coarse, 0),
           n2              = if_else(!s1 & used, n, 0),
           appeared        = if_else(!s1 & cls == "appeared", n, 0)) |>
    summarise(across(c(n1, expected, expected_coarse, n2, appeared), sum),
              .by = all_of(keys))
}

checks <- list()
check <- function(name, df) {
  res <- tibble(table = name, rows = nrow(df),
                n1 = sum(df$n1), n2 = sum(df$n2), appeared = sum(df$appeared),
                resid_fine_sum   = sum(df$n2) - sum(df$expected),
                resid_coarse_sum = sum(df$n2) + sum(df$appeared) - sum(df$expected_coarse))
  checks[[name]] <<- res
  log(sprintf("%-28s rows %7d  n1 %.0f  n2 %.0f  sum resid fine %.3f  coarse %.3f",
              name, res$rows, res$n1, res$n2, res$resid_fine_sum, res$resid_coarse_sum))
}

## 2. national components ---------------------------------------------------
comp_by <- function(df) {
  df |>
    summarise(
      stock_1               = sum(n1),
      stock_2               = sum(n2),
      used_n1               = sum(n1[cls == "used"]),
      used_n2               = sum(n2[cls == "used"]),
      used_net_scrappage    = used_n1 - used_n2,
      appeared_n2           = sum(n2[cls %in% c("appeared", "appeared_both")]),
      appeared_both_n2      = sum(n2[cls == "appeared_both"]),
      new_n1                = sum(n1[cls == "new"]),
      new_n2                = sum(n2[cls == "new"]),
      new_net_additions     = new_n2 - new_n1,
      unknown_my_n1         = sum(n1[cls == "unknown_my"]),
      unknown_my_n2         = sum(n2[cls == "unknown_my"]),
      used_cohorts          = n_distinct(make[cls == "used"], model[cls == "used"], model_year[cls == "used"]),
      appeared_cohorts      = n_distinct(make[cls == "appeared"], model[cls == "appeared"], model_year[cls == "appeared"]))
}
national <- bind_rows(
  cohorts |> comp_by() |> mutate(category = "All"),
  cohorts |> group_by(category) |> comp_by() |> ungroup()
) |>
  pivot_longer(-category, names_to = "component", values_to = "vehicles") |>
  pivot_wider(names_from = category, values_from = vehicles) |>
  mutate(component = case_when(component == "stock_1" ~ paste0("stock_", snaps[1]),
                               component == "stock_2" ~ paste0("stock_", snaps[2]),
                               .default = component))
write_csv(national, file.path(out, "national_components.csv"))
log("national components done"); print(national, n = 50)

# largest "appeared" cohorts, for the record (national aggregates)
cohorts |>
  filter(cls %in% c("appeared", "appeared_both")) |>
  summarise(n2 = sum(n2), .by = c(make, model, model_year, cls)) |>
  arrange(desc(n2)) |>
  write_csv(file.path(out, "appeared_cohorts.csv"))

## 3. state x age x powertrain x owner type (+ new model years) ----------------
# fuel_type_group -> powertrain. fuel_type itself was re-coded in 2025Q4.
powertrain_map <- c(
  "Electric"              = "BEV",
  "Electric Plug In/Gas"  = "PHEV",
  "Gas/Electric Hybrid"   = "HEV",
  "Hybrid"                = "HEV",
  "Gasoline"              = "ICE",
  "Flex Fuel"             = "ICE",
  "Gasoline/Flex"         = "ICE",
  "Flex Fuel~Gasoline"    = "ICE",
  "Diesel"                = "ICE",
  "Biodiesel"             = "ICE",
  "Natural Gas"           = "ICE",
  "Gasoline~Natural Gas"  = "ICE",
  "Propane"               = "ICE",
  "Bi-Fuel"               = "ICE",
  "Gas/Bi-Fuel Prep"      = "ICE")   # everything else (Hydrogen Fuel Cell, Other, NA) -> "other"

sa_raw <- agg(state_name, age_c, fuel_type_group, fleet_type, ind_org_type) |>
  mutate(powertrain = coalesce(unname(powertrain_map[fuel_type_group]), "other"),
         owner_type = if_else(coalesce(fleet_type == "R" & ind_org_type == "I", FALSE),
                              "individual_nonfleet", "org_or_fleet"))
log("state x age scan done:", nrow(sa_raw), "rows")

write_csv(sa_raw |> distinct(fuel_type_group, powertrain) |> arrange(powertrain, fuel_type_group),
          file.path(out, "powertrain_mapping.csv"))

state_age <- sa_raw |>
  filter(cls %in% c("used", "appeared")) |>
  rename(age = age_c) |>
  decomp(c("state_name", "age", "powertrain", "owner_type")) |>
  arrange(state_name, age, powertrain, owner_type)
write_csv(state_age, file.path(out, "state_age.csv"))
check("state_age", state_age)
check("state (from state_age)", state_age |> summarise(across(n1:appeared, sum), .by = state_name))

state_new <- sa_raw |>
  filter(cls == "new") |>
  mutate(model_year = base_year - age_c, s1 = snapshot == snaps[1]) |>
  summarise(n1 = sum(n[s1]), n2 = sum(n[!s1]), .by = c(state_name, model_year)) |>
  arrange(state_name, model_year)
write_csv(state_new, file.path(out, "state_new.csv"))

# totals by snapshot and cohort class, to reconcile with the verified totals
totals <- sa_raw |>
  summarise(vehicles = sum(n), .by = c(snapshot, cls)) |>
  arrange(snapshot, cls)
write_csv(totals, file.path(out, "totals_by_snapshot_cls.csv"))
log("totals by snapshot:"); print(totals |> summarise(vehicles = sum(vehicles), .by = snapshot))

## 4. county and zip -----------------------------------------------------------
# all used ages and ages 2-8, side by side
geo_table <- function(df, keys) {
  all_used <- df |> decomp(keys)
  a2_8     <- df |> filter(band == "2-8") |> decomp(keys)
  all_used |>
    rename_with(\(x) paste0(x, "_all"), -all_of(keys)) |>
    left_join(a2_8 |> rename_with(\(x) paste0(x, "_a2_8"), -all_of(keys)), by = keys) |>
    mutate(across(ends_with("_a2_8"), \(x) coalesce(x, 0))) |>
    arrange(across(all_of(keys)))
}
geo_check <- function(name, df) {
  check(paste(name, "all used"), df |> select(ends_with("_all")) |> rename_with(\(x) str_remove(x, "_all$")))
  check(paste(name, "ages 2-8"), df |> select(ends_with("_a2_8")) |> rename_with(\(x) str_remove(x, "_a2_8$")))
}

county <- agg(state_name, county_name, band) |>
  filter(cls %in% c("used", "appeared")) |>
  geo_table(c("state_name", "county_name"))
write_csv(county, file.path(out, "county.csv"))
geo_check("county", county)

zip <- agg(state_name, zip5, band) |>
  filter(cls %in% c("used", "appeared")) |>
  geo_table(c("state_name", "zip5"))
write_csv(zip, file.path(out, "zip.csv"))
geo_check("zip", zip)

## 5. demographic levels x age band, national ----------------------------------
demog_fields <- c("age_generation", "age_group", "dwelling_type", "education_level",
                  "estimated_home_value", "household_income", "marital_status",
                  "presence_of_children", "gender", "ethnicity")

demog_one <- function(df, field) {
  used <- df |>
    filter(cls %in% c("used", "appeared")) |>
    decomp(c("level", "band"))
  # new model years: counts only (no survival), kept so that each level's
  # overall share shift can be rebuilt from this one file
  new <- df |>
    filter(cls == "new") |>
    mutate(s1 = snapshot == snaps[1]) |>
    summarise(n1 = sum(n[s1]), n2 = sum(n[!s1]), .by = c(level, band))
  bind_rows(used, new) |>
    mutate(field = field, level = coalesce(level, "(NA)"), .before = 1) |>
    rename(age_band = band)
}

demog <- map(demog_fields, \(f) {
  res <- agg(level = !!sym(f), band) |> demog_one(f)
  log("demographic field done:", f)
  res
}) |> list_rbind()

owner <- sa_raw |>
  left_join(cohorts |> distinct(cls, age_c, band), by = join_by(cls, age_c),
            relationship = "many-to-one") |>
  summarise(across(c(n, e_fine, e_coarse), sum), .by = c(owner_type, band, snapshot, cls)) |>
  rename(level = owner_type) |>
  demog_one("owner_type")

demog_levels <- bind_rows(demog, owner) |>
  mutate(age_band = factor(age_band, c("1", "2-8", "9-15", "16+", "new"))) |>
  arrange(field, level, age_band)
write_csv(demog_levels, file.path(out, "demog_levels.csv"))
walk(c(demog_fields, "owner_type"), \(f) {
  check(paste("demog", f), demog_levels |> filter(field == f, age_band != "new"))
})

## 6. checks -------------------------------------------------------------------
checks_tbl <- list_rbind(checks)
write_csv(checks_tbl, file.path(out, "checks.csv"))
log("decomposition complete:", out)
