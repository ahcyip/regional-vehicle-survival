# Aggregate the 2024 Experian sources to small state x model-year tables for comparison.
# Run on a compute node. Output: ~/viod_reports/exp2024_compare/
suppressPackageStartupMessages({library(arrow); library(dplyr); library(readr); library(stringr)})
out <- path.expand("~/viod_reports/exp2024_compare"); dir.create(out, showWarnings = FALSE, recursive = TRUE)

# 1. Velocity extracts (VIO only, county level, pulled 2025-04-23)
vel_dir <- "/projects/tempo/experian/experian"
vel <- c(`2024Q2` = "experian 2024q2 based on date county-regs-by-segment-fuel_data.csv",
         `2024Q4` = "experian 2024q4 county-regs-by-segment-fuel_data.csv")
for (s in names(vel)) {
  d <- read_csv(file.path(vel_dir, vel[[s]]), col_types = cols(.default = col_character()), progress = FALSE)
  names(d) <- c("state_fips", "county_fips", "vehicle_type", "size_class", "fuel_type", "model_year", "io", "fleet", "n_records", "vehicles")
  d <- d |> mutate(vehicles = as.numeric(vehicles), model_year = as.integer(model_year))
  cat(s, "velocity rows", nrow(d), "vehicles", sum(d$vehicles, na.rm = TRUE), "NA vehicles", sum(is.na(d$vehicles)), "\n")
  d |> summarise(vehicles = sum(vehicles, na.rm = TRUE), counties = n_distinct(county_fips),
                 .by = c(state_fips, vehicle_type, size_class, fuel_type, model_year, io, fleet)) |>
    mutate(snapshot = s) |> write_csv(file.path(out, paste0("velocity_", s, "_agg.csv")))
  d |> summarise(vehicles = sum(vehicles, na.rm = TRUE), .by = c(state_fips, county_fips)) |>
    mutate(snapshot = s) |> write_csv(file.path(out, paste0("velocity_", s, "_county_totals.csv")))
}

# 2. VIO+D Parquet snapshots
ds <- open_dataset("/scratch/ayip/viod_parquet")
viod <- ds |> filter(snapshot %in% c("2024Q2", "2024Q4", "2025Q4")) |>
  group_by(snapshot, state_name, category, segmentation, gvw_class, fuel_type_group, model_year, ind_org_type, fleet_type) |>
  summarise(vehicles = sum(vehicle_count), .groups = "drop") |> collect()
viod |> mutate(across(where(is.character), str_trim)) |>
  summarise(vehicles = sum(vehicles), .by = c(snapshot, state_name, category, segmentation, gvw_class, fuel_type_group, model_year, ind_org_type, fleet_type)) |>
  write_csv(file.path(out, "viod_agg.csv"))
cat("viod totals\n"); print(viod |> summarise(vehicles = sum(vehicles), .by = snapshot))

# 3. 2023Q4 VIO-only delivered file (zip level, no demographics)
f23 <- "/scratch/ayip/NREL_EVD_US_ZipCode_2023Q4_with_fuel_economy_data.csv"
hdr <- strsplit(readLines(f23, n = 1), ",")[[1]]
sch <- schema(!!!setNames(rep(list(string()), length(hdr)), hdr))
d23 <- open_dataset(f23, format = "csv", schema = sch, skip = 1) |>
  mutate(vehicles = cast(vehicle_count, int64()), model_year = cast(vehicle_model_year, int32())) |>
  group_by(state_name, category = vehicle_category, segmentation = vehicle_segmentation, gvw_class = vehicle_gvw_class,
           fuel_type_group = vehicle_fuel_type_group, model_year, ind_org_type = ind_org_flag, fleet_type = fleet_flag) |>
  summarise(vehicles = sum(vehicles), .groups = "drop") |> collect()
d23 |> mutate(across(where(is.character), str_trim), snapshot = "2023Q4") |>
  summarise(vehicles = sum(vehicles), .by = c(snapshot, state_name, category, segmentation, gvw_class, fuel_type_group, model_year, ind_org_type, fleet_type)) |>
  write_csv(file.path(out, "evd_2023Q4_agg.csv"))
cat("2023Q4 total", sum(d23$vehicles, na.rm = TRUE), "\n")
cat("DONE\n")
