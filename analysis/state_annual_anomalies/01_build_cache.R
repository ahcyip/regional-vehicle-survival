# 01_build_cache.R
# Aggregate the 12 year-end interim stock files once, with the same filters as
# survival.qmd Phase 1 (doubled VA/MD/MO county copies dropped, class mapping,
# DC spelling, footer row dropped). Year-end 2024 uses the file the pipeline
# uses (snapshot_2024 = "alt_file"); the delivered 2024 file is cached as
# year 2024.1 for comparison only.
#
# Outputs (git-ignored):
#   cache_county.rds : year x state x county x model year x regtype x VehicleClass  (LDV classes only)
#   cache_state_tech.rds : year x state x model year x regtype x VehicleClass x Tech2
#   cache_state_allclass.rds : year x state x model year x regtype x yip_tempo_class (incl. CLT_2b / exclude / NA)
suppressPackageStartupMessages({library(tidyverse); library(data.table)})
setwd("C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/state_annual_anomalies")
dir_in <- "c:/users/ayip/OneDrive - NREL (1)/from eagle/experian/"

doubled_county_rows <- tribble(
  ~state_name, ~county_name,       ~Region,
  "Maryland",  "Baltimore",        "24510",
  "Maryland",  "Baltimore City",   "24005",
  "Missouri",  "Saint Louis",      "29510",
  "Missouri",  "Saint Louis City", "29189",
  "Virginia",  "Bedford",          "51515",
  "Virginia",  "Fairfax",          "51600",
  "Virginia",  "Fairfax City",     "51059",
  "Virginia",  "Franklin",         "51620",
  "Virginia",  "Franklin City",    "51067",
  "Virginia",  "Richmond",         "51760",
  "Virginia",  "Richmond City",    "51159",
  "Virginia",  "Roanoke",          "51770",
  "Virginia",  "Roanoke City",     "51161"
)

files <- tibble(year = c(2014:2025, 2024.1)) |>
  mutate(suffix = case_when(year == 2024 ~ "_alt_file", TRUE ~ ""),
         path = paste0(dir_in, "exp_", floor(year), "_stock_interim", suffix, ".csv"))

read_one <- function(year, path) {
  message(year, "  ", path)
  d <- fread(path, colClasses = list(character = intersect(c("Region", "FIPS_5"), names(fread(path, nrows = 1)))))
  d <- as_tibble(d)
  if ("Region" %in% names(d)) {
    n0 <- sum(d$stock)
    d <- d |> mutate(Region = as.character(Region)) |>
      anti_join(doubled_county_rows, by = join_by(state_name, county_name, Region))
    message("   doubled-county rows dropped: ", n0 - sum(d$stock))
  }
  d |>
    mutate(state_name = case_when(state_name %in% c("Dist. Of Columbia", "District Of Columbia") ~ "District of Columbia",
                                  TRUE ~ state_name)) |>
    filter(state_name != "(293838699 rows)", !is.na(state_name)) |>
    mutate(VehicleClass = case_when(yip_tempo_class %in% c("Compact", "Midsize") ~ "Car",
                                    yip_tempo_class == "SUV" ~ "SUV",
                                    yip_tempo_class == "Pickup" ~ "Pickup"),
           year = year)
}

county <- list(); stech <- list(); sall <- list()
for (i in seq_len(nrow(files))) {
  d <- read_one(files$year[i], files$path[i])
  sall[[i]] <- d |> summarise(stock = sum(stock), .by = c(year, state_name, vehicle_model_year, regtype, yip_tempo_class))
  d <- d |> filter(!is.na(VehicleClass))
  county[[i]] <- d |> summarise(stock = sum(stock), .by = c(year, state_name, county_name, vehicle_model_year, regtype, VehicleClass))
  stech[[i]] <- d |> summarise(stock = sum(stock), .by = c(year, state_name, vehicle_model_year, regtype, VehicleClass, Tech2))
  rm(d); gc()
}
saveRDS(list_rbind(county), "cache_county.rds")
saveRDS(list_rbind(stech), "cache_state_tech.rds")
saveRDS(list_rbind(sall), "cache_state_allclass.rds")
message("done")
