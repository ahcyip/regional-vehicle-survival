# Numbers quoted in the TRB paper's data and anomaly paragraphs, on the current data/ (2024 from the second 2024 Q4 file),
# beside the Velocity-based and delivered-2024 versions. Run from the repo root.
suppressPackageStartupMessages(library(tidyverse)); options(width = 230)
dirs <- c(delivered = "analysis/vel2024q4/data_with_delivered_2024", velocity = "analysis/vel2024q4/data_with_velocity_2024", alt = "data")
rd3 <- \(f) imap(dirs, \(d, s) read_csv(file.path(d, f), show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e6)) |> list_rbind(names_to = "src")
nat <- rd3("pipeline_national_survival_14to25.csv") |> filter(!is.na(VehicleClass)) |>
  mutate(paper_year = as.integer(str_sub(year_pair, 1, 4)) + 1L, CY1 = coalesce(CY1, 0), CY2 = coalesce(CY2, 0))
cat("== new-vehicle additions by paper year (millions): sum of CY2 - CY1 over Age1 <= 0\n")
nat |> filter(Age1 <= 0) |> summarise(entrants = round(sum(CY2 - CY1) / 1e6, 1), .by = c(src, paper_year)) |> pivot_wider(names_from = src, values_from = entrants) |> arrange(paper_year) |> print(n = 12)
band <- \(a) cut(a, c(1, 8, 15, 22, 35), labels = c("2-8", "9-15", "16-22", "23-35"))
nb <- nat |> filter(Age1 >= 2, Age1 <= 35) |> mutate(b = band(Age1 - 0.5)) |> summarise(loss = 1 - sum(CY2) / sum(CY1), .by = c(src, paper_year, b)) |>
  mutate(ratio = loss / mean(loss[paper_year %in% 2016:2019]), .by = c(src, b))
cat("\n== national loss rate (%) by paper year and age band\n")
nb |> filter(src == "alt" | paper_year >= 2024) |> transmute(src, paper_year, b, loss = round(100 * loss, 2)) |> pivot_wider(names_from = b, values_from = loss) |> arrange(paper_year, src) |> print(n = 30)
cat("\n== loss relative to the 2016-2019 mean\n")
nb |> filter(src == "alt" | paper_year >= 2024) |> transmute(src, paper_year, b, ratio = round(ratio, 3)) |> pivot_wider(names_from = b, values_from = ratio) |> arrange(paper_year, src) |> print(n = 30)
cat("\n== delivered 2024 file: loss in paper year 2024 relative to 2016-2019, by single age (range over ages 2-30)\n")
nat |> filter(Age1 >= 2, Age1 <= 30) |> summarise(loss = 1 - sum(CY2) / sum(CY1), .by = c(src, paper_year, Age1)) |>
  mutate(ratio = loss / mean(loss[paper_year %in% 2016:2019]), .by = c(src, Age1)) |> filter(paper_year == 2024) |>
  summarise(min = round(min(ratio), 2), p10 = round(quantile(ratio, .1), 2), median = round(median(ratio), 2), p90 = round(quantile(ratio, .9), 2), max = round(max(ratio), 2), .by = src) |> print()
cat("\n== loss rate (%) at ages 2-8 by single age, mean of paper years 2016-2019 (alt)\n")
nat |> filter(src == "alt", Age1 >= 2, Age1 <= 8, paper_year %in% 2016:2019) |> summarise(loss = 1 - sum(CY2) / sum(CY1), .by = c(paper_year, Age1)) |>
  summarise(loss = round(100 * mean(loss), 2), .by = Age1) |> arrange(Age1) |> print()
st <- rd3("pipeline_state_survival_14to25.csv") |> filter(!is.na(VehicleClass), Age1 >= 2, Age1 <= 30) |> mutate(paper_year = as.integer(str_sub(year_pair, 1, 4)) + 1L)
cat("\n== states: loss relative to own 2016-2019 mean, ages 2-30, all classes\n")
st |> summarise(loss = 1 - sum(CY2, na.rm = TRUE) / sum(CY1, na.rm = TRUE), .by = c(src, state_name, paper_year)) |>
  mutate(ratio = loss / mean(loss[paper_year %in% 2016:2019]), .by = c(src, state_name)) |> filter(paper_year >= 2023) |>
  summarise(median_ratio = round(median(ratio), 2), p10 = round(quantile(ratio, .1), 2), p90 = round(quantile(ratio, .9), 2), states_below_0.9 = sum(ratio < 0.9), .by = c(src, paper_year)) |> arrange(paper_year, src) |> print()
sm <- rd3("net_imports_summary.csv") |> filter(method == "old")
cat("\n== Oklahoma, production method, by window: rate %\n")
sm |> filter(statename == "Oklahoma", src != "delivered") |> transmute(src, year_set, VehicleClass, rate = round(100 * Average, 2)) |> pivot_wider(names_from = c(VehicleClass, src), values_from = rate) |> print()
cat("\n== largest net exporters by count (age-mix), window excluding 2023/24, by class\n")
sm |> filter(year_set == "yrs_no2324") |> slice_min(Average_agemix, n = 7, by = c(src, VehicleClass)) |>
  summarise(top = paste0(statename, " ", round(Average_agemix / 1e3, 1), "k", collapse = "; "), .by = c(VehicleClass, src)) |> arrange(VehicleClass, src) |> print(width = 400)
cat("\n== largest net importers\n")
sm |> filter(year_set == "yrs_no2324", src == "alt") |> slice_max(Average_agemix, n = 6, by = c(src, VehicleClass)) |>
  summarise(top = paste0(statename, " ", round(Average_agemix / 1e3, 1), "k", collapse = "; "), .by = c(VehicleClass, src)) |> print(width = 400)
cat("\n== share of gross exports from the top 5 exporters\n")
sm |> filter(year_set == "yrs_no2324", Average_agemix < 0) |> arrange(Average_agemix) |>
  summarise(top5_share = round(sum(head(Average_agemix, 5)) / sum(Average_agemix), 2), gross_k = round(-sum(Average_agemix) / 1e3), .by = c(src, VehicleClass)) |> arrange(VehicleClass, src) |> print()
cat("\n== Oklahoma organization-registered vehicles aged 2-8 by file year\n")
read_csv("est net flows/individual_only/check_org_share_age2to8_by_state_file.csv", show_col_types = FALSE) |> filter(state_name == "Oklahoma") |> print(n = 30)
cat("\n== Oklahoma cars: all owners vs individual only (all year-pairs)\n")
read_csv("est net flows/individual_only/state_table_all_vs_individual.csv", show_col_types = FALSE) |> filter(state_name == "Oklahoma", window == "all_pairs") |>
  transmute(VehicleClass, rate_all = round(100 * rate_mean_all, 2), rate_indiv = round(100 * rate_mean_indiv, 2)) |> print()
