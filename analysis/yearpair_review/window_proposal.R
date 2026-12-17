# Year-pair window proposal: per-pair quality of state net import rates once known state-year breaks are
# set aside, and the proposed windows compared with the current ones.
# Run from the repo root: Rscript "analysis/yearpair_review/window_proposal.R"
suppressPackageStartupMessages(library(tidyverse))
out <- "analysis/yearpair_review"
long <- read_csv("data/net_imports_long.csv", show_col_types = FALSE) |> filter(method == "old")
agemix <- read_csv("data/net_imports_agemix_counts.csv", show_col_types = FALSE)
# state-year coverage or coding breaks found in the stock screen (all-owner stock moves > 4 points off national,
# or a one-file owner-type swap), plus Oklahoma's fleet registrations from 2021
breaks <- tribble(~statename, ~year, ~why,
  "Tennessee", 2014, "2014 file missing 27% of TN vehicles",
  "New Mexico", 2015, "2016 file dips 5% (org/indiv coding swap)", "New Mexico", 2016, "2016 file dips, 2017 recovers",
  "Alaska", 2022, "2023 file +18% at every age", "Mississippi", 2023, "2024 file -4%, recovers 2025",
  "South Dakota", 2023, "2024 file +6%", "South Dakota", 2024, "2025 file -5%",
  "Rhode Island", 2024, "2025 file -10% (individual)")
clean <- long |> anti_join(breaks, by = join_by(statename, year))
base <- clean |> filter(year %in% 2015:2019) |> summarise(base = mean(value, na.rm = TRUE), .by = c(VehicleClass, statename))
cat("--- per pair: slope and correlation of state rates on the 2015-2019 mean, all vs without breaks (Oklahoma also dropped)\n")
q <- function(d) d |> left_join(base, by = join_by(VehicleClass, statename)) |>
  summarise(slope = round(coef(lm(value ~ base))[2], 2), r = round(cor(value, base, use = "complete.obs"), 2), .by = year)
bind_rows(all = q(long |> filter(!(statename == "Tennessee" & year == 2014))),
          clean = q(clean |> filter(statename != "Oklahoma")), .id = "set") |>
  pivot_wider(names_from = set, values_from = c(slope, r)) |>
  mutate(pair = paste0(year, "/", (year + 1) %% 100)) |> select(pair, slope_all, slope_clean, r_all, r_clean) |> print(n = 20)

# windows: current vs proposed; Average of the old-method rate, and age-mix counts
windows <- list(
  yrs1519 = list(years = 2015:2019, drop = tibble(statename = "Tennessee", year = 2014)),
  yrs_excl = list(years = setdiff(2014:2024, c(2020, 2022)), drop = tibble(statename = "Tennessee", year = 2014)),
  yrs_all = list(years = 2014:2024, drop = tibble(statename = "Tennessee", year = 2014)),
  proposed_A = list(years = setdiff(2014:2024, 2023), drop = select(breaks, statename, year)),
  proposed_B = list(years = 2014:2022, drop = select(breaks, statename, year)))
avg <- imap(windows, \(w, nm) long |> filter(year %in% w$years) |> anti_join(w$drop, by = join_by(statename, year)) |>
  left_join(agemix, by = join_by(VehicleClass, statename, year)) |>
  summarise(rate = mean(value, na.rm = TRUE), count = mean(count_agemix), n = n(), .by = c(VehicleClass, statename)) |>
  mutate(window = nm)) |> list_rbind()
cmp <- avg |> select(window, VehicleClass, statename, rate) |> pivot_wider(names_from = window, values_from = rate)
cat("--- proposed windows vs current: Spearman rank correlation, max and mean abs change in rate (points), sign flips\n")
crossing(cur = c("yrs1519", "yrs_excl", "yrs_all"), prop = c("proposed_A", "proposed_B")) |>
  pmap(\(cur, prop) cmp |> summarise(spearman = cor(.data[[cur]], .data[[prop]], method = "spearman", use = "complete.obs"),
                                     max_abs = 100 * max(abs(.data[[cur]] - .data[[prop]]), na.rm = TRUE),
                                     mean_abs = 100 * mean(abs(.data[[cur]] - .data[[prop]]), na.rm = TRUE),
                                     flips = sum(sign(.data[[cur]]) != sign(.data[[prop]]), na.rm = TRUE), .by = VehicleClass) |>
         mutate(current = cur, proposed = prop)) |> list_rbind() |>
  mutate(across(c(spearman, max_abs, mean_abs), \(x) round(x, 3))) |> print(n = 30)
cat("--- biggest movers, proposed_A vs yrs_all\n")
cmp |> mutate(d = 100 * (proposed_A - yrs_all)) |> slice_max(abs(d), n = 10) |>
  mutate(across(where(is.numeric), \(x) round(x, 4))) |> select(VehicleClass, statename, yrs_all, proposed_A, d) |> print()
write_csv(avg, file.path(out, "window_averages_current_vs_proposed.csv"))
write_csv(breaks, file.path(out, "state_year_breaks.csv"))
