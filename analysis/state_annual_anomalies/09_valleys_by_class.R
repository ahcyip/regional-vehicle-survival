# 09_valleys_by_class.R
# Is the deep age 15-25 valley (Northeast, Great Lakes) present in every class and year-pair?
# valley = state rate at ages 15-25 minus national rate at the same ages (points), by class and pair.
suppressPackageStartupMessages(library(tidyverse))
setwd("C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/state_annual_anomalies")
options(width = 200, pillar.width = 200)
st <- read_csv("../../data/pipeline_state_survival_14to25.csv", show_col_types = FALSE) |>
  filter(!is.na(VehicleClass), county_name == "STATE", between(Age1, 15, 25)) |>
  mutate(state_name = str_replace(state_name, "District Of Columbia", "District of Columbia")) |>
  summarise(CY1 = sum(CY1, na.rm = TRUE), CY2 = sum(CY2, na.rm = TRUE), .by = c(year_pair, state_name, VehicleClass))
na <- st |> summarise(nCY1 = sum(CY1), nCY2 = sum(CY2), .by = c(year_pair, VehicleClass))
v <- st |> left_join(na, by = join_by(year_pair, VehicleClass)) |>
  mutate(d = 100 * (CY2 / CY1 - nCY2 / nCY1))
grp <- c("Maine", "Vermont", "New Hampshire", "Massachusetts", "Rhode Island", "Connecticut", "New York", "New Jersey",
         "Pennsylvania", "Michigan", "Wisconsin", "Ohio", "Illinois", "Minnesota",
         "California", "Oregon", "Washington", "Arizona", "Nevada", "Utah", "Colorado", "Idaho", "Wyoming", "Montana", "New Mexico")
tab <- v |> filter(state_name %in% grp) |>
  summarise(median = median(d), min = min(d), max = max(d), n_neg = sum(d < 0), n = n(), .by = c(state_name, VehicleClass)) |>
  mutate(state_name = factor(state_name, grp)) |> arrange(state_name, VehicleClass)
print(tab |> mutate(across(c(median, min, max), \(x) round(x, 1))), n = 80)
write_csv(tab, "valley_ages15to25_by_class.csv")
