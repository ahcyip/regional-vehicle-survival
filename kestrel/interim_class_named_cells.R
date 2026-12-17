# For each year-end raw Experian file, write out the vehicles of a given list of
# make/model names (reclass_names_by_year.csv: year, make_raw, model_raw) by
# state, county, ownership, model year, make, model and fuel.
# RUN ON A COMPUTE NODE.  Rscript class_named_cells.R 2014 2015 ...
suppressPackageStartupMessages({library(arrow); library(dplyr); library(readr); library(purrr)})
years <- as.integer(commandArgs(trailingOnly = TRUE))
out <- path.expand("~/viod_reports/class_fix")
wanted <- read_csv(file.path(out, "reclass_names_by_year.csv"), show_col_types = FALSE, col_types = cols(year = "i", .default = "c"))
for (y in years) {
  t0 <- Sys.time()
  src <- if (y >= 2021) sprintf("/scratch/ayip/NREL_EVD_US_ZipCode_%dQ4_with_fuel_economy_data.csv", y) else
    sprintf("/scratch/ayip/NREL_EVD_US_%dQ4_with_fuel_economy_data.csv", y)
  nm <- wanted |> filter(year == y) |> transmute(IHS2018MAKE = make_raw, IHS2018MODEL = model_raw, wanted = 1L)
  header <- strsplit(readLines(src, n = 1), ",", fixed = TRUE)[[1]]
  sch <- schema(map(set_names(header), function(x) utf8()))
  cells <- open_dataset(src, format = "csv", schema = sch, skip = 1) |>
    mutate(regtype = if_else(fleet_flag == "R" & indorg_flag == "I", "indivnonflt", "orgorflt"),
           IHS2018MAKE = toupper(vehicle_make), IHS2018MODEL = toupper(vehicle_model),
           n = cast(vehicle_count, int64())) |>
    inner_join(arrow_table(nm), by = c("IHS2018MAKE", "IHS2018MODEL")) |>
    group_by(state_name, county_name, regtype, vehicle_model_year, IHS2018MAKE, IHS2018MODEL, vehicle_fuel_type) |>
    summarise(stock = sum(n)) |> ungroup() |> collect()
  write_csv(cells, file.path(out, sprintf("reclass_cells_%d.csv", y)))
  cat(y, ":", nrow(nm), "names;", format(sum(cells$stock), big.mark = ","), "vehicles in", nrow(cells), "rows;",
      format(round(Sys.time() - t0, 1)), "\n")
}
