# Renamed-model class repair, step 1 of 2 (Kestrel, compute node, about 20 min for 12 years).
# For each year-end file 2014-2025, write the vehicles of the names in class_name_overrides.csv by
# state, county, owner type, model year, name and fuel. Output: ~/viod_reports/rename_fix/cells_<year>.csv
# Step 2 (local): kestrel/rename_fix_apply.R
suppressPackageStartupMessages({library(arrow); library(dplyr); library(readr); library(purrr); library(stringr)})
years <- as.integer(commandArgs(trailingOnly = TRUE)); if (!length(years)) years <- 2014:2025
out <- path.expand("~/viod_reports/rename_fix")
nm <- read_csv(file.path(out, "class_name_overrides.csv"), show_col_types = FALSE) |> transmute(make_u = make_raw, model_u = model_raw, wanted = 1L)
for (y in years) {
  t0 <- Sys.time()
  if (y >= 2024) {
    snap <- paste0(y, "Q4")
    cells <- open_dataset("/scratch/ayip/viod_parquet") |> filter(snapshot == snap) |>
      mutate(make_u = toupper(str_trim(make)), model_u = toupper(str_trim(model)),
             regtype = if_else(fleet_type == "R" & ind_org_type == "I", "indivnonflt", "orgorflt")) |>
      inner_join(arrow_table(nm), by = c("make_u", "model_u")) |>
      group_by(state_name, county_name, regtype, model_year, make_u, model_u, fuel = fuel_type_group) |>
      summarise(stock = sum(vehicle_count)) |> ungroup() |> collect()
  } else {
    src <- if (y >= 2021) sprintf("/scratch/ayip/NREL_EVD_US_ZipCode_%dQ4_with_fuel_economy_data.csv", y) else
      sprintf("/scratch/ayip/NREL_EVD_US_%dQ4_with_fuel_economy_data.csv", y)
    header <- strsplit(readLines(src, n = 1), ",", fixed = TRUE)[[1]]
    sch <- schema(map(set_names(header), function(x) utf8()))
    ds <- open_dataset(src, format = "csv", schema = sch, skip = 1)
    io <- if ("indorg_flag" %in% header) "indorg_flag" else "ind_org_flag"
    fu <- if ("vehicle_fuel_type_group" %in% header) "vehicle_fuel_type_group" else "vehicle_fuel_type"
    cells <- ds |> rename(io = all_of(io), fuel = all_of(fu)) |>
      mutate(regtype = if_else(fleet_flag == "R" & io == "I", "indivnonflt", "orgorflt"),
             make_u = toupper(vehicle_make), model_u = toupper(vehicle_model), n = cast(vehicle_count, int64())) |>
      inner_join(arrow_table(nm), by = c("make_u", "model_u")) |>
      group_by(state_name, county_name, regtype, model_year = vehicle_model_year, make_u, model_u, fuel) |>
      summarise(stock = sum(n)) |> ungroup() |> collect()
  }
  cells <- cells |> mutate(across(where(is.character), str_trim)) |>
    summarise(stock = sum(stock, na.rm = TRUE), .by = c(state_name, county_name, regtype, model_year, make_u, model_u, fuel))
  write_csv(cells, file.path(out, sprintf("cells_%d.csv", y)))
  cat(y, ":", format(sum(cells$stock), big.mark = ","), "vehicles in", nrow(cells), "rows;", format(round(Sys.time() - t0, 1)), "\n")
  cells |> summarise(k = round(sum(stock) / 1e3, 1), .by = c(make_u, model_u)) |> arrange(make_u, model_u) |> as.data.frame() |> print()
}
cat("DONE\n")
