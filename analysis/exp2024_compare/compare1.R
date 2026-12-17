suppressPackageStartupMessages(library(tidyverse))
d <- commandArgs(trailingOnly = TRUE)[1]
rd <- \(f) read_csv(file.path(d, f), show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e6)
fips <- tibble(state_fips = c(1,2,4,5,6,8,9,10,11,12,13,15,16,17,18,19,20,21,22,23,24,25,26,27,28,29,30,31,32,33,34,35,36,37,38,39,40,41,42,44,45,46,47,48,49,50,51,53,54,55,56),
               state_name = c("Alabama","Alaska","Arizona","Arkansas","California","Colorado","Connecticut","Delaware","District of Columbia","Florida","Georgia","Hawaii","Idaho","Illinois","Indiana","Iowa","Kansas","Kentucky","Louisiana","Maine","Maryland","Massachusetts","Michigan","Minnesota","Mississippi","Missouri","Montana","Nebraska","Nevada","New Hampshire","New Jersey","New Mexico","New York","North Carolina","North Dakota","Ohio","Oklahoma","Oregon","Pennsylvania","Rhode Island","South Carolina","South Dakota","Tennessee","Texas","Utah","Vermont","Virginia","Washington","West Virginia","Wisconsin","Wyoming"))
vel <- bind_rows(rd("velocity_2024Q2_agg.csv"), rd("velocity_2024Q4_agg.csv")) |> left_join(fips, by = join_by(state_fips))
viod <- bind_rows(rd("viod_agg.csv"), rd("evd_2023Q4_agg.csv")) |>
  mutate(state_name = str_replace(state_name, "District Of Columbia", "District of Columbia"))

cat("== Velocity: state_fips not in the 50 states + DC ==\n")
vel |> filter(is.na(state_name)) |> summarise(vehicles = sum(vehicles), .by = c(snapshot, state_fips)) |> arrange(snapshot, desc(vehicles)) |> print(n = 30)
cat("\n== delivered files: state names not in the 50 states + DC ==\n")
viod |> filter(!state_name %in% fips$state_name) |> summarise(vehicles = sum(vehicles), .by = c(snapshot, state_name)) |> arrange(snapshot, desc(vehicles)) |> print(n = 40)

cat("\n== totals, 50 states + DC ==\n")
bind_rows(vel |> filter(!is.na(state_name)) |> summarise(vehicles = sum(vehicles), .by = snapshot) |> mutate(source = "Velocity"),
          viod |> filter(state_name %in% fips$state_name) |> summarise(vehicles = sum(vehicles), .by = snapshot) |> mutate(source = "delivered")) |>
  pivot_wider(names_from = source, values_from = vehicles) |> arrange(snapshot) |> mutate(diff = Velocity - delivered) |> print()

cat("\n== Velocity vehicle types (2024Q4) ==\n")
vel |> filter(snapshot == "2024Q4", !is.na(state_name)) |> summarise(vehicles = sum(vehicles), .by = c(vehicle_type)) |> arrange(desc(vehicles)) |> print(n = 30)
cat("\n== Velocity size classes by type (2024Q4) ==\n")
vel |> filter(snapshot == "2024Q4", !is.na(state_name)) |> summarise(vehicles = sum(vehicles), .by = c(vehicle_type, size_class)) |> arrange(vehicle_type, desc(vehicles)) |> print(n = 60)
cat("\n== delivered categories (2024Q4) ==\n")
viod |> filter(snapshot == "2024Q4", state_name %in% fips$state_name) |> summarise(vehicles = sum(vehicles), .by = c(category)) |> arrange(desc(vehicles)) |> print(n = 30)
cat("\n== delivered category x gvw (2024Q4) ==\n")
viod |> filter(snapshot == "2024Q4", state_name %in% fips$state_name) |> summarise(vehicles = sum(vehicles), .by = c(category, gvw_class)) |> arrange(category, gvw_class) |> print(n = 60)
cat("\n== delivered segmentation (2024Q4) ==\n")
viod |> filter(snapshot == "2024Q4", state_name %in% fips$state_name) |> summarise(vehicles = sum(vehicles), .by = c(category, segmentation)) |> arrange(category, desc(vehicles)) |> print(n = 80)
cat("\n== fuel types: Velocity vs delivered (2024Q4) ==\n")
vel |> filter(snapshot == "2024Q4", !is.na(state_name)) |> summarise(vehicles = sum(vehicles), .by = fuel_type) |> arrange(desc(vehicles)) |> print(n = 30)
viod |> filter(snapshot == "2024Q4", state_name %in% fips$state_name) |> summarise(vehicles = sum(vehicles), .by = fuel_type_group) |> arrange(desc(vehicles)) |> print(n = 30)
cat("\n== io / fleet flags ==\n")
vel |> filter(snapshot == "2024Q4", !is.na(state_name)) |> summarise(vehicles = sum(vehicles), .by = c(io, fleet)) |> print()
viod |> filter(snapshot == "2024Q4", state_name %in% fips$state_name) |> summarise(vehicles = sum(vehicles), .by = c(ind_org_type, fleet_type)) |> print()
