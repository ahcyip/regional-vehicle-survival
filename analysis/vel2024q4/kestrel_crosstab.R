# Run on a compute node. Cross-tabulates the delivered VIO+D Parquet snapshots by Experian segment,
# body style, GVW class and the survival pipeline's make/model-based class (dictionary 2026).
# Output: ~/viod_reports/vel2024q4/
suppressPackageStartupMessages({library(arrow); library(dplyr); library(readr); library(stringr)})
out <- path.expand("~/viod_reports/vel2024q4"); dir.create(out, showWarnings = FALSE, recursive = TRUE)
dict <- read_csv(file.path(out, "segment_make_model_full_dictionary_2026.csv"), show_col_types = FALSE) |>
  filter(!is.na(IHS2018MAKE), !is.na(IHS2018MODEL)) |> distinct(IHS2018MAKE, IHS2018MODEL, .keep_all = TRUE) |>
  rename(make_u = IHS2018MAKE, model_u = IHS2018MODEL, yip = YipTEMPOClass)
ds <- open_dataset("/scratch/ayip/viod_parquet")
print(names(ds))
for (s in c("2024Q2", "2024Q4", "2025Q4")) {
  t0 <- Sys.time()
  base <- ds |> filter(snapshot == s) |>
    select(state_name, category, segmentation, body_style, gvw_class, make, model, model_year, fuel_type_group, ind_org_type, fleet_type, vehicle_count) |>
    mutate(make_u = toupper(str_trim(make)), model_u = toupper(str_trim(model))) |>
    left_join(dict, by = c("make_u", "model_u"))
  x <- base |> group_by(state_name, category, segmentation, body_style, gvw_class, yip, fuel_type_group, model_year, ind_org_type, fleet_type) |>
    summarise(vehicles = sum(vehicle_count), .groups = "drop") |> collect()
  x |> mutate(across(where(is.character), str_trim)) |>
    summarise(vehicles = sum(vehicles), .by = c(state_name, category, segmentation, body_style, gvw_class, yip, fuel_type_group, model_year, ind_org_type, fleet_type)) |>
    mutate(snapshot = s) |> write_csv(file.path(out, paste0("crosstab_state_", s, ".csv")))
  m <- base |> group_by(make, model, yip, segmentation, body_style, fuel_type_group, model_year) |>
    summarise(vehicles = sum(vehicle_count), .groups = "drop") |> collect()
  m |> mutate(across(where(is.character), str_trim)) |>
    summarise(vehicles = sum(vehicles), .by = c(make, model, yip, segmentation, body_style, fuel_type_group, model_year)) |>
    mutate(snapshot = s) |> write_csv(file.path(out, paste0("crosstab_mm_", s, ".csv")))
  cat(s, "state rows", nrow(x), "vehicles", sum(x$vehicles), "mm rows", nrow(m), "vehicles", sum(m$vehicles),
      "minutes", round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1), "\n")
}
cat("DONE\n")
