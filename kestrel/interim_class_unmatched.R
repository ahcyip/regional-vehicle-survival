# For each year-end raw Experian file, find the vehicles whose make/model does
# not match the dictionary the older interim build used (they got no class),
# and write them out by state, county, ownership, model year, make, model, fuel.
# RUN ON A COMPUTE NODE.  Rscript class_unmatched.R 2021 2022 ...
suppressPackageStartupMessages({library(arrow); library(dplyr); library(readr); library(purrr)})
years <- as.integer(commandArgs(trailingOnly = TRUE))
out <- path.expand("~/viod_reports/class_fix"); dir.create(out, recursive = TRUE, showWarnings = FALSE)
dict <- read_csv("/projects/tempo/tmm-dsgrid/TEMPO.jl/calibration/exogenous tech shares/segment_make_model_full_dictionary_2023.csv",
                 show_col_types = FALSE)
cat("dictionary rows:", nrow(dict), "; duplicate keys:", sum(duplicated(dict[, c("IHS2018MAKE", "IHS2018MODEL")])), "\n")
dict <- dict |> distinct(IHS2018MAKE, IHS2018MODEL, .keep_all = TRUE) |> select(IHS2018MAKE, IHS2018MODEL, YipTEMPOClass)
for (y in years) {
  t0 <- Sys.time()
  src <- if (y >= 2021) sprintf("/scratch/ayip/NREL_EVD_US_ZipCode_%dQ4_with_fuel_economy_data.csv", y) else
    sprintf("/scratch/ayip/NREL_EVD_US_%dQ4_with_fuel_economy_data.csv", y)
  header <- strsplit(readLines(src, n = 1), ",", fixed = TRUE)[[1]]
  sch <- schema(map(set_names(header), function(x) utf8()))
  joined <- open_dataset(src, format = "csv", schema = sch, skip = 1) |>
    mutate(regtype = if_else(fleet_flag == "R" & indorg_flag == "I", "indivnonflt", "orgorflt"),
           IHS2018MAKE = toupper(vehicle_make), IHS2018MODEL = toupper(vehicle_model),
           n = cast(vehicle_count, int64())) |>
    group_by(state_name, county_name, regtype, vehicle_model_year, IHS2018MAKE, IHS2018MODEL, vehicle_fuel_type) |>
    summarise(stock = sum(n)) |> ungroup() |>
    left_join(arrow_table(dict), by = c("IHS2018MAKE", "IHS2018MODEL")) |>
    compute()
  tot <- joined |> group_by(YipTEMPOClass) |> summarise(stock = sum(stock)) |> collect() |> ungroup() |> arrange(YipTEMPOClass)
  write_csv(tot, file.path(out, sprintf("class_totals_%d.csv", y)))
  un <- joined |> filter(is.na(YipTEMPOClass)) |> select(-YipTEMPOClass) |> collect()
  write_csv(un, file.path(out, sprintf("unmatched_%d.csv", y)))
  cat(y, ": total", format(sum(tot$stock), big.mark = ","), "; no class", format(sum(un$stock), big.mark = ","),
      "in", nrow(un), "rows;", format(round(Sys.time() - t0, 1)), "\n")
}
