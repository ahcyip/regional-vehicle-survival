# Spot check of named anomalies on the repaired data (and the original, for what the repairs changed).
# Uses state_totals_by_year.csv from 01_screen.R (state x class x owner type stock by file year, all ages).
# Run from the repo root: Rscript "analysis/anomaly_check/03_spot_check.R"
suppressPackageStartupMessages(library(tidyverse))
out <- "analysis/anomaly_check"
tot <- read_csv(file.path(out, "state_totals_by_year.csv"), show_col_types = FALSE)
print(distinct(tot, data, regtype))

# all-class, all-owner stock growth relative to national, repaired; flag |rel growth| > 4%
g <- tot |> filter(regtype == "ALL_OWNERS") |>
  summarise(n = sum(n), .by = c(data, state_name, year)) |>
  arrange(data, state_name, year) |>
  mutate(growth = n / lag(n) - 1, .by = c(data, state_name)) |>
  mutate(nat = sum(n), .by = c(data, year)) |>
  mutate(nat_growth = nat / lag(nat) - 1, .by = c(data, state_name)) |>
  mutate(rel = growth - nat_growth)
cat("--- state-years whose total LDV stock (all ages) moves more than 4 points off national, repaired data\n")
g |> filter(data == "repaired", abs(rel) > 0.04) |> mutate(across(c(growth, rel), \(x) round(100 * x, 1))) |>
  select(state_name, year, n, growth, rel) |> arrange(year, state_name) |> print(n = 60)
cat("--- same flags in the original data that the repairs removed\n")
anti_join(g |> filter(data == "original", abs(rel) > 0.04), g |> filter(data == "repaired", abs(rel) > 0.04),
          by = join_by(state_name, year)) |> mutate(rel = round(100 * rel, 1)) |> select(state_name, year, rel) |> print(n = 30)

# owner-type split of those jumps
cat("--- individual vs organization stock growth for the flagged state-years (repaired)\n")
flag <- g |> filter(data == "repaired", abs(rel) > 0.04) |> select(state_name, year)
tot |> filter(data == "repaired", regtype != "ALL_OWNERS") |> summarise(n = sum(n), .by = c(regtype, state_name, year)) |>
  arrange(regtype, state_name, year) |> mutate(growth = round(100 * (n / lag(n) - 1), 1), .by = c(regtype, state_name)) |>
  semi_join(flag, by = join_by(state_name, year)) |> select(state_name, year, regtype, n, growth) |>
  pivot_wider(names_from = regtype, values_from = c(n, growth)) |> arrange(year, state_name) |> print(n = 60)

# Tennessee: counts by age, 2013-2016 files, and survival 2014/15 by age vs neighbours
st <- read_csv("data/pipeline_state_survival_14to25.csv", show_col_types = FALSE) |> filter(!is.na(VehicleClass), !is.na(Age1))
stf <- read_csv("data/pipeline_state_survival_fleetsep_14to25.csv", show_col_types = FALSE) |> filter(!is.na(VehicleClass), !is.na(Age1))
nat <- read_csv("data/pipeline_national_survival_14to25.csv", show_col_types = FALSE) |> filter(!is.na(VehicleClass), !is.na(Age1))
tn <- st |> filter(state_name %in% c("Tennessee", "Kentucky", "Georgia", "Alabama"), year_pair %in% c(20142015, 20152016, 20162017), Age1 >= 1, Age1 <= 30) |>
  summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(state_name, year_pair, Age1)) |> mutate(s = CY2 / CY1) |>
  left_join(nat |> filter(Age1 >= 1, Age1 <= 30) |> summarise(n1 = sum(CY1), n2 = sum(CY2), .by = c(year_pair, Age1)) |> mutate(s_nat = n2 / n1) |> select(year_pair, Age1, s_nat),
            by = join_by(year_pair, Age1)) |> mutate(diff = s - s_nat)
cat("--- Tennessee vs neighbours: state minus national annual survival, mean over age bands\n")
tn |> mutate(band = cut(Age1, c(0, 1, 8, 15, 30), labels = c("1", "2-8", "9-15", "16-30"))) |>
  summarise(diff = round(100 * mean(diff), 1), .by = c(state_name, year_pair, band)) |>
  pivot_wider(names_from = band, values_from = diff) |> arrange(state_name, year_pair) |> print(n = 20)
cat("--- Tennessee 2014/15 by owner type and class, ages 2-8 and 9-30: survival minus national\n")
stf |> filter(state_name == "Tennessee", year_pair %in% c(20142015, 20152016), Age1 >= 2, Age1 <= 30) |>
  mutate(band = if_else(Age1 <= 8, "2-8", "9-30")) |>
  summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(year_pair, regtype, VehicleClass, band)) |>
  mutate(s = round(CY2 / CY1, 3)) |> select(year_pair, regtype, VehicleClass, band, CY1, s) |> arrange(year_pair, regtype, VehicleClass, band) |> print(n = 30)
p <- tn |> filter(state_name == "Tennessee" | state_name == "Kentucky") |>
  mutate(pair = paste0(str_sub(year_pair, 1, 4), "/", str_sub(year_pair, 7, 8))) |>
  ggplot(aes(Age1, s, colour = pair)) + geom_line(linewidth = 0.9) +
  geom_line(aes(y = s_nat, group = pair), colour = "grey50", linetype = "dashed") +
  facet_wrap(~state_name) + geom_hline(yintercept = 1, colour = "grey70") +
  labs(title = "Annual net survival, all light-duty vehicles; dashed = national for the same year-pair",
       x = "Vehicle age", y = "Net survival", colour = "Year-pair") +
  theme_minimal(base_size = 11) + theme(plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(out, "fig_tennessee_2014_15.png"), p, width = 10, height = 4.2, dpi = 170)

# named one-off pairs: rate by year for the cases in notes, all LDV (pipeline old-method rates, repaired vs original)
rates <- function(dir) read_csv(file.path(dir, "net_imports_long.csv"), show_col_types = FALSE) |> filter(method == "old")
r <- bind_rows(repaired = rates("data"),
               original = rates("C:/Users/ayip/AppData/Local/Temp/claude/8ef86cb7ded986c2/6ac933b5-4e1c-401d-923b-24c03eb17887/scratchpad/baseline_before_county_fix/data"), .id = "data")
cases <- tribble(~statename, ~year, ~VehicleClass,
  "Tennessee", 2014, "Car", "Tennessee", 2014, "SUV", "Tennessee", 2014, "Pickup",
  "District of Columbia", 2016, "Pickup", "District of Columbia", 2016, "SUV", "Michigan", 2016, "Car",
  "Alaska", 2022, "Car", "Alaska", 2022, "SUV", "Alaska", 2022, "Pickup",
  "Oklahoma", 2024, "Car", "Rhode Island", 2024, "Car", "Rhode Island", 2024, "SUV",
  "Mississippi", 2024, "Car", "South Dakota", 2024, "Car", "New Mexico", 2015, "Car", "New Mexico", 2016, "Car",
  "Virginia", 2022, "Car", "Maryland", 2022, "SUV", "Missouri", 2022, "Car")
cat("--- named cases: net import rate (%), repaired vs original, with the state's median over other years\n")
r |> semi_join(cases, by = join_by(statename, year, VehicleClass)) |>
  mutate(value = round(100 * value, 1)) |> select(data, statename, VehicleClass, year, value) |>
  pivot_wider(names_from = data, values_from = value) |>
  left_join(r |> filter(data == "repaired") |> summarise(med_other = round(100 * median(value, na.rm = TRUE), 1), .by = c(statename, VehicleClass)),
            by = join_by(statename, VehicleClass)) |> print(n = 30)
