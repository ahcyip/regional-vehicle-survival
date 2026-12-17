# Per-year individual-only vs all-owner rates for states whose volatility changes; org share by file
suppressPackageStartupMessages(library(tidyverse))
d <- read_csv("net_import_rate_by_year_owner.csv", show_col_types = FALSE)
print(distinct(d, owner))
d |> filter(VehicleClass == "LDV",
            state_name %in% c("Oklahoma", "New Mexico", "New Jersey", "Rhode Island", "District of Columbia", "Michigan")) |>
  mutate(rate = round(100 * rate, 1)) |> select(state_name, year, owner, rate) |>
  pivot_wider(names_from = owner, values_from = rate) |> arrange(state_name, year) |> print(n = 80)
o <- read_csv("check_org_share_age2to8_by_state_file.csv", show_col_types = FALSE)
print(names(o))
o |> filter(state_name %in% c("Oklahoma", "New Mexico", "New Jersey", "Rhode Island")) |> print(n = 60)
