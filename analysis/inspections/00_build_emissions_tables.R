# Combine the two halves of the emissions-testing lookup (lookup_raw/) into:
#   county_emissions_testing.csv : one row per county tested at any time in 2014-2025
#   state_emissions_rules.csv    : one row per state with a programme in 2014-2025 (text rules, sources)
#   emissions_tested_ages.csv    : tested ages coded for the county comparison (my reading of the rules)
suppressPackageStartupMessages(library(tidyverse))
rd <- \(f) read_csv(f, show_col_types = FALSE, col_types = cols(.default = col_character()))

counties <- list.files("lookup_raw", "emissions_counties_part", full.names = TRUE) |> map(rd) |> list_rbind()
rules <- list.files("lookup_raw", "emissions_state_rules_part", full.names = TRUE) |> map(rd) |> list_rbind()

# coverage_class: whole / most / minor / ownership_only (see 01_emissions_county_comparison.R).
# "most" and "minor" are my judgement of where the county's vehicles are; they are not in the sources.
minor <- tribble(
  ~state, ~county,
  "Arizona", "Pinal",      # 9 townships on the northern edge
  "Arizona", "Yavapai",    # 5 townships on the southern edge
  "Oregon", "Columbia",    # one census tract
  "Oregon", "Yamhill",     # one census tract
  "Utah", "Cache"          # different rule (6 years and older only); left out to keep one rule per state
)
counties <- counties |>
  left_join(minor |> mutate(is_minor = TRUE), join_by(state, county)) |>
  mutate(
    cov = str_to_lower(coverage),
    coverage_class = case_when(
      county == "ALL" ~ "statewide",
      coalesce(is_minor, FALSE) ~ "minor",
      str_starts(cov, "change-of-ownership") ~ "ownership_only",
      str_starts(cov, "whole") | str_starts(cov, "biennial \\(whole") ~ "whole",
      str_starts(cov, "part") ~ "most",
      TRUE ~ "check"
    )
  ) |>
  select(state, county, coverage_class, coverage, start_date, end_date, source_url)
stopifnot(!any(counties$coverage_class == "check"))
write_csv(counties, "county_emissions_testing.csv", na = "")
write_csv(rules, "state_emissions_rules.csv", na = "")
counties |> count(state, coverage_class) |> pivot_wider(names_from = coverage_class, values_from = n, values_fill = 0) |> print(n = 40)

# Tested ages. A = test-year age = (first year of pair + 1) - model year. pair_from / pair_to are the
# first year of the year-pair. Blank = no limit of that kind. Statewide programmes are not coded.
ages <- tribble(
  ~state, ~pair_from, ~pair_to, ~first_tested_a, ~last_tested_a, ~oldest_tested_my, ~newest_tested_my, ~note,
  "Arizona",        2014, 2024, 5, NA, 1967, NA, "exempt before the sixth registration year",
  "California",     2014, 2017, 6, NA, 1976, NA, "six newest model years exempt until 2018",
  "California",     2018, 2024, 8, NA, 1976, NA, "eight newest model years exempt from 2019-01-01",
  "Colorado",       2014, 2024, 7, NA, NA,   NA, "seven newest model years exempt from January 2015; 1981 and older tested annually",
  "Georgia",        2014, 2024, 3, 24, NA,   NA, "three newest model years and 25 model years and older exempt",
  "Idaho",          2014, 2021, 5, NA, 1981, NA, "ended 2023-06-30; rules read for Ada County",
  "Illinois",       2014, 2024, 4, NA, 1996, NA, "first test in the fourth calendar year after the model year",
  "Indiana",        2014, 2024, 4, NA, 1976, NA, "four newest model years exempt",
  "Louisiana",      2014, 2024, NA, NA, 1980, NA, "new-vehicle exemption not confirmed",
  "Maine",          2014, 2024, NA, NA, 1996, NA, "on-board diagnostics check on 1996 and newer; no new-vehicle exemption found",
  "Maryland",       2014, 2016, 2, NA, 1977, NA, "first test 24 months after the model year; 1976 and older exempt",
  "Maryland",       2017, 2022, 3, NA, 1996, NA, "from 2018: first test at 36 months; 1995 and older exempt",
  "Maryland",       2023, 2024, 6, NA, 1996, NA, "from 2023-10-04: first test at 72 months",
  "Missouri",       2014, 2024, 5, NA, 1996, NA, "statute: four-year period after the model year; programme site says two years (conflict)",
  "Nevada",         2014, 2020, 2, NA, 1968, NA, "test at the third registration",
  "Nevada",         2021, 2024, 3, NA, 1968, NA, "test at the fourth registration from 2021-10-01",
  "New Mexico",     2014, 2024, 4, 34, NA,   NA, "new vehicles exempt four years; 35 years and older exempt",
  "North Carolina", 2014, 2018, 3, NA, 1996, NA, "three newest model years (under 70,000 miles) exempt from 2015-04-01; 1996 and newer tested",
  "North Carolina", 2019, 2024, 3, 20, NA,   NA, "from 2019-12-01: 20 most recent model years tested",
  "Ohio",           2014, 2024, 4, 25, NA,   NA, "four newest model years exempt (six from 2025-06-30); over 25 years exempt",
  "Oregon",         2014, 2024, 4, NA, NA,   NA, "new vehicles exempt four years; Portland 1975 and newer, Medford 20 years or less",
  "Pennsylvania",   2014, 2024, 1, NA, 1975, NA, "current model year exempt; 1975 and newer tested",
  "Tennessee",      2014, 2020, 1, NA, 1975, NA, "ended January and February 2022; first registration exempt",
  "Texas",          2014, 2024, 2, 24, NA,   NA, "ages 2 through 24 tested",
  "Utah",           2014, 2024, 2, NA, 1968, NA, "Davis, Salt Lake, Utah, Weber: under two years and 1967 and older exempt",
  "Virginia",       2014, 2024, 4, 24, NA,   NA, "first four years exempt; statute covers model years less than 25 calendar years before 1 January",
  "Washington",     2014, 2018, 5, 25, NA,   2008, "ended 2020-01-01; model year 2009 and newer never tested; over 25 years exempt",
  "Wisconsin",      2014, 2024, 4, NA, 1996, NA, "first test in the fourth year after the model year; 1996 and newer"
)
write_csv(ages, "emissions_tested_ages.csv", na = "")
cat("states coded for the county comparison:", n_distinct(ages$state), "\n")
