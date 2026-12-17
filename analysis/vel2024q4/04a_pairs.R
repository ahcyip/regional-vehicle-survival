# Year-pairs around 2024 with the delivered 2024 file and with the Velocity-based replacement.
suppressPackageStartupMessages(library(tidyverse)); options(width = 230)
I <- "c:/users/ayip/OneDrive - NREL (1)/from eagle/experian/"
doubled <- tribble(~state_name, ~county_name, ~Region,
  "Maryland","Baltimore","24510", "Maryland","Baltimore City","24005", "Missouri","Saint Louis","29510", "Missouri","Saint Louis City","29189",
  "Virginia","Bedford","51515", "Virginia","Fairfax","51600", "Virginia","Fairfax City","51059", "Virginia","Franklin","51620",
  "Virginia","Franklin City","51067", "Virginia","Richmond","51760", "Virginia","Richmond City","51159", "Virginia","Roanoke","51770", "Virginia","Roanoke City","51161")
old <- readRDS("interim_state_agg_2023_2025.rds") |> mutate(year = as.integer(year))
new24 <- read_csv(paste0(I, "exp_2024_stock_interim_velocity.csv"), show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 5e5, col_types = cols(Region = "c")) |>
  anti_join(doubled, by = join_by(state_name, county_name, Region)) |>
  mutate(state_name = if_else(state_name %in% c("Dist. Of Columbia", "District Of Columbia"), "District of Columbia", state_name)) |>
  filter(!is.na(state_name), !str_detect(state_name, "rows")) |>
  summarise(stock = sum(stock, na.rm = TRUE), .by = c(state_name, regtype, yip_tempo_class, vehicle_model_year, tempo_fuel_type_with_range, Tech)) |> mutate(year = 2024L)
cls3 <- \(y) case_when(y %in% c("Compact", "Midsize") ~ "Car", y == "SUV" ~ "SUV", y == "Pickup" ~ "Pickup")
S <- list(delivered = old, velocity = bind_rows(old |> filter(year != 2024), new24)) |>
  map(\(d) d |> mutate(cls = cls3(yip_tempo_class)) |> filter(!is.na(cls)) |> rename(my = vehicle_model_year) |> summarise(n = sum(stock), .by = c(year, state_name, cls, Tech, my))) |>
  list_rbind(names_to = "src")
saveRDS(S, "pairs_state_cls_my.rds")
cat("totals (millions, three classes)\n"); S |> summarise(m = round(sum(n) / 1e6, 3), .by = c(src, year)) |> pivot_wider(names_from = year, values_from = m) |> print()
breaks <- read_csv("C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/data/raw/state_year_coverage_breaks.csv", show_col_types = FALSE)
pair <- function(y, drop_breaks = TRUE) {
  d <- S |> filter(year %in% c(y, y + 1))
  if (drop_breaks) d <- d |> anti_join(breaks |> filter(year == y), by = join_by(state_name))
  d |> mutate(k = if_else(year == y, "n1", "n2"), age = y - my) |> summarise(n = sum(n), .by = c(src, cls, age, k)) |>
    pivot_wider(names_from = k, values_from = n, values_fill = 0) |> mutate(pair = paste0(y, "/", (y + 1) %% 100))
}
P <- bind_rows(pair(2023), pair(2024))
band <- \(a) cut(a, c(-Inf, 0, 1, 5, 10, 15, 20, 30, Inf), labels = c("new", "1", "2-5", "6-10", "11-15", "16-20", "21-30", "31+"))
cat("\n== national loss rate (%) by pair, source of the 2024 snapshot and age band, all three classes\n")
P |> filter(age >= 1) |> mutate(b = band(age)) |> summarise(loss = round(100 * (1 - sum(n2) / sum(n1)), 2), .by = c(pair, src, b)) |>
  pivot_wider(names_from = b, values_from = loss) |> arrange(pair, src) |> print()
cat("\n== same by class, ages 2-8 and 9-20\n")
P |> filter(age >= 2, age <= 20) |> mutate(b = if_else(age <= 8, "2-8", "9-20")) |> summarise(loss = round(100 * (1 - sum(n2) / sum(n1)), 2), .by = c(pair, src, cls, b)) |>
  pivot_wider(names_from = c(cls, b), values_from = loss) |> arrange(pair, src) |> print()
cat("\n== new-model-year net additions (millions; vehicles of age <= 0 at the first snapshot, growth to the second)\n")
P |> filter(age <= 0) |> summarise(entries_m = round(sum(n2 - n1) / 1e6, 2), .by = c(pair, src)) |> print()
cat("\n== ages with survival above 1 (ages 2-30), count\n")
P |> filter(age >= 2, age <= 30) |> summarise(n_over_1 = sum(n2 > n1), .by = c(pair, src)) |> print()
cat("\n== state totals: change over each pair minus the national change, points (ages 1+ at first snapshot); largest\n")
st <- S |> summarise(n = sum(n), .by = c(src, year, state_name, my))
dev <- map(c(2023, 2024), \(y) st |> filter(year %in% c(y, y + 1), y - my >= 1) |> mutate(k = if_else(year == y, "n1", "n2")) |>
  summarise(n = sum(n), .by = c(src, state_name, k)) |> pivot_wider(names_from = k, values_from = n) |>
  mutate(chg = n2 / n1 - 1, nat = sum(n2) / sum(n1) - 1, .by = src) |> mutate(dev_pts = round(100 * (chg - nat), 2), pair = paste0(y, "/", (y + 1) %% 100))) |> list_rbind()
dev |> select(pair, src, state_name, dev_pts) |> pivot_wider(names_from = c(pair, src), values_from = dev_pts) |>
  arrange(desc(pmax(abs(`2023/24_velocity`), abs(`2024/25_velocity`), abs(`2023/24_delivered`), abs(`2024/25_delivered`)))) |> head(14) |> print()
cat("\ncoverage-break list entries for 2023-2025:\n"); breaks |> filter(year >= 2023) |> print()
