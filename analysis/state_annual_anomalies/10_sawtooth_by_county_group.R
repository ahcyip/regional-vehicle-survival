# Sawtooth (even-age minus odd-age second difference of the annual rate, ages 3-30) by county group:
# Indiana and Illinois counties with biennial emissions testing by model-year parity versus the rest of each state.
suppressPackageStartupMessages(library(tidyverse)); options(width = 200, pillar.sigfig = 3)
x <- readRDS("cache_county.rds") |> filter(year != 2024.1, state_name %in% c("Indiana", "Illinois"))
il_test <- c("Cook", "Dupage", "DuPage", "Lake", "Kane", "Kendall", "Mchenry", "McHenry", "Will", "Madison", "St. Clair", "St Clair", "Saint Clair", "Monroe")
x <- x |> mutate(grp = case_when(
  state_name == "Indiana" & county_name %in% c("Lake", "Porter") ~ "IN: Lake + Porter (emissions test)",
  state_name == "Indiana" ~ "IN: rest of state",
  county_name %in% il_test ~ "IL: Chicago + Metro East test counties",
  TRUE ~ "IL: rest of state"))
cat("Illinois counties matched:", paste(sort(unique(x$county_name[x$grp == "IL: Chicago + Metro East test counties"])), collapse = ", "), "\n")
g <- x |> summarise(n = sum(stock), .by = c(grp, year, vehicle_model_year))
r <- g |> inner_join(g |> mutate(year = year - 1) |> rename(n2 = n), join_by(grp, year, vehicle_model_year)) |>
  mutate(Age1 = year - vehicle_model_year, s = n2 / n) |> filter(between(Age1, 2, 31)) |> arrange(grp, year, Age1) |>
  mutate(d2 = s - (lag(s) + lead(s)) / 2, .by = c(grp, year)) |> filter(between(Age1, 3, 30))
saw <- r |> summarise(even_minus_odd = 100 * (mean(d2[Age1 %% 2 == 0]) - mean(d2[Age1 %% 2 == 1])), stock_m = sum(n) / 1e6, .by = c(grp, year))
saw |> mutate(pair = paste0(year, "/", (year + 1) %% 100), even_minus_odd = round(even_minus_odd, 2)) |> select(grp, pair, even_minus_odd) |>
  pivot_wider(names_from = pair, values_from = even_minus_odd) |> print()
saw |> summarise(median_pts = round(median(even_minus_odd), 2), pairs_positive = sum(even_minus_odd > 0), stock_m_ages3to30 = round(mean(stock_m), 2), .by = grp) |> print()
write_csv(saw, "sawtooth_by_county_group_IN_IL.csv")
