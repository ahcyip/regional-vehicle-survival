# State-by-year safety inspection variable, 2014-2025, from state_safety_inspection_rules.csv.
# required_share = share of the calendar year in which periodic safety inspection of ordinary
# passenger vehicles was required. frequency is a coarse code read from the rules table.
suppressPackageStartupMessages(library(tidyverse))
rules <- read_csv("state_safety_inspection_rules.csv", show_col_types = FALSE, col_types = cols(.default = col_character()))

span <- rules |>
  transmute(
    state,
    from = case_when(required_2014_2025 == "none" ~ NA_Date_, TRUE ~ ymd("2014-01-01")),
    to = case_when(
      required_2014_2025 == "all_years" ~ ymd("2025-12-31"),
      str_starts(required_2014_2025, "part") ~ ymd(str_extract(required_2014_2025, "\\d{4}-\\d{2}-\\d{2}$")),
      TRUE ~ NA_Date_
    )
  )

freq <- function(state, year) {
  case_when(
    state == "West Virginia" & year >= 2024 ~ "biennial",
    state %in% c("Missouri", "Rhode Island", "Delaware") ~ "biennial",
    state == "Louisiana" ~ "annual or biennial (owner's choice)",
    state == "Utah" ~ "years 4 and 8, then annual from age 10",
    TRUE ~ "annual"
  )
}

out <- span |>
  cross_join(tibble(year = 2014:2025)) |>
  mutate(
    y0 = make_date(year, 1, 1), y1 = make_date(year, 12, 31),
    days_on = if_else(is.na(from), 0, pmax(0, as.numeric(pmin(to, y1) - pmax(from, y0)) + 1)),
    required_share = round(days_on / (as.numeric(y1 - y0) + 1), 3),
    frequency = if_else(required_share > 0, freq(state, year), NA_character_)
  ) |>
  select(state, year, required_share, frequency)

write_csv(out, "state_year_safety_inspection.csv")
out |> filter(required_share > 0) |> summarise(states = n(), .by = year) |> print()
out |> filter(required_share > 0, required_share < 1) |> print()
out |> filter(state %in% c("Mississippi", "Utah", "Texas", "West Virginia")) |>
  select(-frequency) |> pivot_wider(names_from = year, values_from = required_share) |> print()
