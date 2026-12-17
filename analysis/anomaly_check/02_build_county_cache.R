# Read the twelve repaired interim files once and keep two small tables for the anomaly checks:
#   state_my.rds  : state x owner type x class x model year x file year
#   county.rds    : state x county x owner type x class x file year, split by cohort group
#                   (model years up to 2013 exist in every file, so their counts should only fall)
# The doubled-county copies in the 2023-2025 files are dropped, as in survival.qmd.
#
# Usage (from repo root): Rscript "analysis/anomaly_check/02_build_county_cache.R"

suppressPackageStartupMessages(library(tidyverse))

out_dir <- "analysis/anomaly_check"
exp_dir <- "c:/users/ayip/OneDrive - NREL (1)/from eagle/experian/"

doubled <- tribble(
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

read_year <- function(year) {
  d <- read_csv(paste0(exp_dir, "exp_", year, "_stock_interim.csv"), show_col_types = FALSE,
                col_types = cols(.default = col_character(), stock = col_double(),
                                 vehicle_model_year = col_integer()))
  if ("Region" %in% names(d)) {
    d <- d |> anti_join(doubled, by = join_by(state_name, county_name, Region))
  }
  d |>
    filter(!is.na(state_name), !str_detect(state_name, "rows\\)")) |>
    mutate(year = year,
           state_name = str_replace(state_name, "Dist(\\.|rict) Of Columbia", "District of Columbia"),
           VehicleClass = case_when(yip_tempo_class %in% c("Compact", "Midsize") ~ "Car",
                                    yip_tempo_class == "SUV" ~ "SUV",
                                    yip_tempo_class == "Pickup" ~ "Pickup",
                                    .default = "Other or none"))
}

state_my <- list()
county <- list()
for (y in 2014:2025) {
  d <- read_year(y)
  state_my[[as.character(y)]] <- d |>
    summarise(stock = sum(stock), .by = c(year, state_name, regtype, VehicleClass, vehicle_model_year))
  county[[as.character(y)]] <- d |>
    mutate(cohort = if_else(!is.na(vehicle_model_year) & vehicle_model_year <= 2013, "MY2013 and older", "MY2014 and newer")) |>
    summarise(stock = sum(stock), .by = c(year, state_name, county_name, regtype, VehicleClass, cohort))
  message(y, ": ", format(sum(d$stock), big.mark = ","), " vehicles")
  rm(d)
  gc(verbose = FALSE)
}
saveRDS(list_rbind(state_my), file.path(out_dir, "state_my.rds"))
saveRDS(list_rbind(county), file.path(out_dir, "county.rds"))
