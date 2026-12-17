# Emissions-testing counties versus the rest of the same state: annual net survival by age.
#
# Rate = registrations of a model year at year-end y+1 / registrations at year-end y, all owners and
# light-duty classes, by county group. "Net" means it includes vehicles moving between counties and
# states as well as scrappage, so a vehicle re-registered from a testing county to a non-testing
# county lowers the testing group's rate and raises the other group's.
#
# Inputs (this folder): county_emissions_testing.csv, emissions_tested_ages.csv
# Run from this folder: Rscript 01_emissions_county_comparison.R [county_csv] [tested_ages_csv]
#
# Timing convention: a year-pair runs from year-end y to year-end y+1, so the tests that fall in it
# are those of calendar year y+1. A vehicle's test-year age is A = (y+1) - model year = Age1 + 1.
# Rules are coded on A. This is approximate: renewals are spread over the year and most programmes
# are biennial.
suppressPackageStartupMessages(library(tidyverse))
options(width = 220, pillar.sigfig = 4)

args <- commandArgs(trailingOnly = TRUE)
county_csv <- if (length(args) >= 1) args[1] else "county_emissions_testing.csv"
rules_csv  <- if (length(args) >= 2) args[2] else "emissions_tested_ages.csv"

norm_county <- function(s) {
  s |>
    str_to_lower() |>
    str_replace("^st\\.? ", "saint ") |>
    str_replace("^ste\\.? ", "sainte ") |>
    str_remove_all("[^a-z ]") |>
    str_squish()
}

# ---- registrations by county, year and model year ---------------------------------------------
stock <- readRDS("../state_annual_anomalies/cache_county.rds") |>
  filter(year != 2024.1) |>
  summarise(n = sum(stock), .by = c(year, state_name, county_name, vehicle_model_year)) |>
  mutate(key = norm_county(county_name))

# ---- rules ------------------------------------------------------------------------------------
# county file: state, county, coverage (text), coverage_class, start_date, end_date (blank = in force)
#   coverage_class: whole = whole county tested; most = most of the county's vehicles are in the
#   tested area; minor = only a small part is tested (left out of both groups);
#   ownership_only = tested only at change of ownership (counted with the rest of the state)
counties <- read_csv(county_csv, show_col_types = FALSE, col_types = cols(.default = col_character())) |>
  filter(county != "ALL") |>
  transmute(
    state_name = state, county, key = norm_county(county), coverage_class,
    part = coverage_class == "most",
    start = ymd(start_date, quiet = TRUE), end = ymd(end_date, quiet = TRUE)
  )

# tested-ages file, one row per state and span of year-pairs (pair_from, pair_to = first year of pair):
#   first_tested_a   : youngest test-year age tested (blank = no new-vehicle exemption known)
#   last_tested_a    : oldest test-year age tested (blank = no age ceiling)
#   oldest_tested_my : oldest model year tested (blank = no model-year floor)
#   newest_tested_my : newest model year tested (blank = no ceiling; Washington only)
rules <- read_csv(rules_csv, show_col_types = FALSE) |>
  select(state_name = state, pair_from, pair_to, first_tested_a, last_tested_a, oldest_tested_my, newest_tested_my)

unmatched <- counties |> anti_join(distinct(stock, state_name, key), join_by(state_name, key))
cat("Rule counties not found in the registration data:", nrow(unmatched), "\n")
if (nrow(unmatched) > 0) print(unmatched |> select(state_name, county), n = 100)

states <- intersect(unique(counties$state_name), unique(stock$state_name))

# ---- county status in each year-pair ----------------------------------------------------------
# testing  : required for the whole interval from year-end y to year-end y+1
# changing : the programme started or ended in that county during the interval (left out)
# rest     : not required during the interval
pairs <- tibble(year = 2014:2024) |>
  mutate(t0 = make_date(year, 12, 31), t1 = make_date(year + 1, 12, 31))

status <- counties |>
  filter(coverage_class %in% c("whole", "most")) |>
  cross_join(pairs) |>
  mutate(
    on_at_t0 = (is.na(start) | start <= t0) & (is.na(end) | end > t0),
    on_at_t1 = (is.na(start) | start <= t1) & (is.na(end) | end > t1),
    grp = case_when(on_at_t0 & on_at_t1 ~ "testing", !on_at_t0 & !on_at_t1 ~ "rest", TRUE ~ "changing")
  ) |>
  select(state_name, key, part, year, grp)

left_out <- counties |> filter(coverage_class == "minor") |> distinct(state_name, key)
# state-years where one file is out of line with its neighbours (same list as the main pipeline)
breaks <- read_csv("../../data/raw/state_year_coverage_breaks.csv", show_col_types = FALSE) |>
  distinct(state_name, year)
cy <- stock |>
  filter(state_name %in% states) |>
  anti_join(left_out, join_by(state_name, key)) |>
  anti_join(breaks, join_by(state_name, year)) |>
  inner_join(
    stock |> transmute(year = year - 1, state_name, key, vehicle_model_year, n2 = n),
    join_by(year, state_name, key, vehicle_model_year)
  ) |>
  left_join(status, join_by(state_name, key, year)) |>
  mutate(
    grp = coalesce(grp, "rest"), part = coalesce(part, FALSE),
    Age1 = year - vehicle_model_year
  ) |>
  filter(between(Age1, 1, 30), grp != "changing") |>
  left_join(rules, join_by(state_name, between(year, pair_from, pair_to))) |>
  mutate(
    A = Age1 + 1,
    tested_age = A >= coalesce(first_tested_a, 0) &
      vehicle_model_year >= coalesce(oldest_tested_my, 0) &
      vehicle_model_year <= coalesce(newest_tested_my, 9999) &
      A <= coalesce(last_tested_a, 99),
    age_class = case_when(
      is.na(pair_from) ~ "no rule coded",
      tested_age ~ "tested ages",
      A < coalesce(first_tested_a, 0) | vehicle_model_year > coalesce(newest_tested_my, 9999) ~ "exempt: new",
      TRUE ~ "exempt: old"
    )
  )

# keep state x pair cells where both groups exist (a state with testing ended has no "testing" group)
both <- cy |>
  summarise(groups = n_distinct(grp), .by = c(state_name, year)) |>
  filter(groups == 2)
cy <- cy |> semi_join(both, join_by(state_name, year))
cat("\nYear-pairs used per state (first year of pair):\n")
both |> summarise(pairs = n(), first = min(year), last = max(year), .by = state_name) |> arrange(state_name) |> print(n = 60)

rate <- function(d, by) {
  d |>
    summarise(CY1 = sum(n), CY2 = sum(n2), .by = all_of(by)) |>
    mutate(rate = 100 * CY2 / CY1)
}
wide_diff <- function(d, by) {
  d |>
    pivot_wider(id_cols = all_of(by), names_from = grp, values_from = c(rate, CY1)) |>
    mutate(diff = rate_testing - rate_rest)
}

# ---- by single age, pooled over pairs ----------------------------------------------------------
by_age <- rate(cy, c("state_name", "grp", "Age1")) |> wide_diff(c("state_name", "Age1"))
write_csv(by_age, "emissions_county_rates_by_age.csv")

# ---- by age class: tested ages against exempt ages ---------------------------------------------
by_class <- rate(cy, c("state_name", "grp", "age_class")) |> wide_diff(c("state_name", "age_class"))
summ <- by_class |>
  select(state_name, age_class, diff) |>
  pivot_wider(names_from = age_class, values_from = diff) |>
  mutate(tested_minus_new_exempt = `tested ages` - `exempt: new`) |>
  left_join(
    rate(cy |> filter(tested_age), c("state_name", "grp")) |>
      pivot_wider(id_cols = state_name, names_from = grp, values_from = c(rate, CY1)),
    join_by(state_name)
  ) |>
  mutate(share_of_state_in_testing = 100 * CY1_testing / (CY1_testing + CY1_rest)) |>
  arrange(tested_minus_new_exempt)
cat("\nDifference in annual net survival, testing counties minus rest of state (points), pooled over pairs:\n")
summ |>
  transmute(state_name,
    tested_ages = round(`tested ages`, 2), exempt_new = round(`exempt: new`, 2),
    exempt_old = round(`exempt: old`, 2), tested_minus_new_exempt = round(tested_minus_new_exempt, 2),
    rate_testing = round(rate_testing, 2), rate_rest = round(rate_rest, 2),
    share_in_testing = round(share_of_state_in_testing, 1)
  ) |>
  print(n = 60)
write_csv(summ, "emissions_county_summary_by_state.csv")

# ---- same, whole-county programmes only (part-county rows dropped from both groups) ------------
part_keys <- counties |> filter(coverage_class == "most") |> distinct(state_name, key)
if (nrow(part_keys) > 0) {
  cy_whole <- cy |> anti_join(part_keys, join_by(state_name, key))
  s2 <- rate(cy_whole, c("state_name", "grp", "age_class")) |>
    wide_diff(c("state_name", "age_class")) |>
    select(state_name, age_class, diff) |>
    pivot_wider(names_from = age_class, values_from = diff)
  cat("\nSame differences with part-covered counties left out:\n")
  s2 |> mutate(across(where(is.numeric), \(v) round(v, 2))) |> arrange(state_name) |> print(n = 60)
  write_csv(s2, "emissions_county_summary_whole_counties_only.csv")
}

# ---- all states pooled, by age: each state's difference weighted by its testing-county vehicles -
pooled <- by_age |>
  filter(!is.na(diff)) |>
  summarise(diff = weighted.mean(diff, CY1_testing), states = n(), .by = Age1) |>
  arrange(Age1)
cat("\nAll states pooled: testing minus rest, by age (points):\n")
print(pooled |> mutate(diff = round(diff, 2)), n = 40)

# ---- around the exemption thresholds -----------------------------------------------------------
# rel_old: years past the last tested age or model year (<= 0 tested, > 0 exempt as too old)
# rel_new: years since the first tested age (>= 0 tested, < 0 exempt as too new)
# Urban and rural counties differ at every age, so the informative number is the change in the
# testing-minus-rest difference across a threshold, not its level.
thr <- cy |>
  mutate(
    rel_old = case_when(
      !is.na(last_tested_a) ~ A - last_tested_a,
      !is.na(oldest_tested_my) ~ oldest_tested_my - vehicle_model_year
    ),
    rel_new = if_else(coalesce(first_tested_a, 0) > 0 & is.na(newest_tested_my), A - first_tested_a, NA_real_)
  )
threshold_table <- function(d, rel, window) {
  d |>
    filter(!is.na(.data[[rel]]), between(.data[[rel]], -window, window)) |>
    rate(c("state_name", "grp", rel)) |>
    wide_diff(c("state_name", rel)) |>
    select(state_name, all_of(rel), diff, CY1_testing)
}
old_thr <- threshold_table(thr, "rel_old", 6)
new_thr <- threshold_table(thr, "rel_new", 4)
write_csv(old_thr, "emissions_county_diff_around_old_exemption.csv")
write_csv(new_thr, "emissions_county_diff_around_new_exemption.csv")
cat("\nOld-vehicle exemption: testing minus rest (points) by years past the last tested age or model year (<= 0 tested, > 0 exempt):\n")
old_thr |>
  select(-CY1_testing) |>
  mutate(diff = round(diff, 2)) |>
  arrange(rel_old) |>
  pivot_wider(names_from = rel_old, values_from = diff) |>
  arrange(state_name) |>
  print(n = 60)
cat("\nStep at the old-vehicle exemption: mean difference at 1 to 4 years past, minus mean at 0 to 3 years before:\n")
old_thr |>
  filter(!is.na(diff)) |>
  summarise(
    before = mean(diff[rel_old %in% -3:0]), after = mean(diff[rel_old %in% 1:4]),
    vehicles_after = sum(CY1_testing[rel_old %in% 1:4]), .by = state_name
  ) |>
  mutate(step = round(after - before, 2), before = round(before, 2), after = round(after, 2)) |>
  arrange(desc(step)) |>
  print(n = 60)
cat("\nNew-vehicle exemption: testing minus rest (points) by years since the first tested age (>= 0 tested, < 0 exempt):\n")
new_thr |>
  select(-CY1_testing) |>
  mutate(diff = round(diff, 2)) |>
  arrange(rel_new) |>
  pivot_wider(names_from = rel_new, values_from = diff) |>
  arrange(state_name) |>
  print(n = 60)

# ---- after a programme ended: do the former testing counties still differ at the old threshold? --
# Former testing counties against the rest of the state, in year-pairs that start after the end date.
# Only states where the whole programme ended (Washington, Tennessee, Idaho); where only some
# counties were dropped (North Carolina, Missouri) the rest of the state still holds testing counties.
ended <- counties |>
  filter(coverage_class %in% c("whole", "most")) |>
  filter(all(!is.na(end)), .by = state_name) |>
  distinct(state_name, key, end)
after_end <- stock |>
  semi_join(ended, join_by(state_name)) |>
  inner_join(
    stock |> transmute(year = year - 1, state_name, key, vehicle_model_year, n2 = n),
    join_by(year, state_name, key, vehicle_model_year)
  ) |>
  anti_join(left_out, join_by(state_name, key)) |>
  anti_join(breaks, join_by(state_name, year)) |>
  left_join(ended, join_by(state_name, key)) |>
  mutate(Age1 = year - vehicle_model_year, grp = if_else(is.na(end), "rest", "testing")) |>
  filter(between(Age1, 15, 30)) |>
  filter(make_date(year, 12, 31) > max(end, na.rm = TRUE), .by = state_name)
cat("\nAfter the programme ended: former testing counties minus rest (points), by age:\n")
rate(after_end, c("state_name", "grp", "Age1")) |>
  wide_diff(c("state_name", "Age1")) |>
  transmute(state_name, Age1, diff = round(diff, 1)) |>
  arrange(desc(Age1)) |>
  pivot_wider(names_from = Age1, values_from = diff) |>
  print(n = 20)
after_end |> summarise(first_pair = min(year), last_pair = max(year), .by = state_name) |> print()

cat("\nBefore and after the programme ended, ages 10 to 23: testing (or former testing) counties minus rest (points):\n")
bind_rows(
  cy |> semi_join(ended, join_by(state_name)) |> filter(between(Age1, 10, 23)) |> mutate(period = "testing in force"),
  after_end |> filter(between(Age1, 10, 23)) |> mutate(period = "after it ended")
) |>
  rate(c("state_name", "period", "grp")) |>
  pivot_wider(id_cols = c(state_name, period), names_from = grp, values_from = rate) |>
  mutate(diff = round(testing - rest, 2), testing = round(testing, 2), rest = round(rest, 2)) |>
  arrange(state_name, desc(period)) |>
  print()

# ---- control for the before/after table: the same gap by period where testing stayed in force ---
cat("\nStates with testing in force throughout: gap at ages 10 to 23 by period (points):\n")
gap_by_pair <- cy |>
  filter(between(Age1, 10, 23)) |>
  rate(c("state_name", "year", "grp")) |>
  wide_diff(c("state_name", "year"))
write_csv(gap_by_pair, "emissions_county_gap_by_pair_ages10to23.csv")
gap_by_pair |>
  anti_join(ended, join_by(state_name)) |>
  mutate(period = case_when(year <= 2019 ~ "2014/15-2019/20", year >= 2022 ~ "2022/23-2024/25", TRUE ~ "2020/21-2021/22")) |>
  summarise(diff = round(mean(diff), 2), .by = c(state_name, period)) |>
  pivot_wider(names_from = period, values_from = diff) |>
  mutate(change_late_minus_early = `2022/23-2024/25` - `2014/15-2019/20`) |>
  arrange(state_name) |>
  print(n = 30)

# ---- figure ------------------------------------------------------------------------------------
tested_band <- cy |>
  filter(tested_age) |>
  summarise(lo = min(Age1), hi = max(Age1), .by = state_name)
p <- by_age |>
  filter(!is.na(diff)) |>
  ggplot(aes(Age1, diff)) +
  geom_rect(
    data = tested_band, inherit.aes = FALSE,
    aes(xmin = lo - 0.5, xmax = hi + 0.5, ymin = -Inf, ymax = Inf), fill = "grey90"
  ) +
  geom_hline(yintercept = 0, colour = "grey40", linewidth = 0.3) +
  geom_line(colour = "#1f5a99", linewidth = 0.6) +
  facet_wrap(vars(state_name), ncol = 5) +
  coord_cartesian(ylim = c(-8, 8)) +
  labs(
    title = "Annual net survival: emissions-testing counties minus the rest of the same state",
    subtitle = "Percentage points by vehicle age, all year-pairs with testing in force pooled. Grey band: ages tested in at least one year-pair.",
    x = "Vehicle age at the start of the year-pair", y = "Difference in annual rate (points)"
  ) +
  theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(), plot.title.position = "plot")
ggsave("../../docs/figures/inspections/emissions_county_diff_by_age.png", p, width = 12, height = 8, dpi = 150, bg = "white")
cat("\nFigure written: docs/figures/inspections/emissions_county_diff_by_age.png\n")
