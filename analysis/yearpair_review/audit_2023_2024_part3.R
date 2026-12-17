# 2023/24 audit, part 3: next-model-year arrivals, and the size of state net flows by year-pair.
# Run from the repo root: Rscript "analysis/yearpair_review/audit_2023_2024_part3.R"
suppressPackageStartupMessages(library(tidyverse))
out <- "analysis/yearpair_review"

panel <- read_csv("analysis/viod/mm_panel/national_mm_panel.csv",
                  col_types = cols(snapshot = "c", snap_time = "d", model_year = "i", vehicles = "d", .default = "c"))
raw_my <- panel |> filter(!is.na(model_year)) |> summarise(raw = sum(vehicles), .by = c(snapshot, snap_time, model_year))

cat("--- newest model years in each snapshot (millions): MY = calendar year and MY = calendar year + 1\n")
raw_my |> mutate(cal = floor(snap_time - 0.01), rel = model_year - cal) |> filter(rel %in% c(-1, 0, 1)) |>
  mutate(rel = recode(as.character(rel), `-1` = "MY_prev", `0` = "MY_same", `1` = "MY_next"), raw = round(raw / 1e6, 2)) |>
  select(snapshot, rel, raw) |> pivot_wider(names_from = rel, values_from = raw) |> print(n = 20)

cat("--- entrants by model year between consecutive snapshots (millions)\n")
snaps <- raw_my |> distinct(snapshot, snap_time) |> arrange(snap_time) |> mutate(next_snap = lead(snapshot)) |> filter(!is.na(next_snap))
snaps |> left_join(raw_my |> select(next_snap = snapshot, model_year, n1 = raw), by = join_by(next_snap), relationship = "many-to-many") |>
  left_join(raw_my |> select(snapshot, model_year, n0 = raw), by = join_by(snapshot, model_year)) |>
  mutate(cal = floor(snap_time - 0.01), n0 = coalesce(n0, 0)) |> filter(model_year >= cal) |>
  summarise(entrants = round(sum(n1 - n0) / 1e6, 2), .by = c(snapshot, next_snap)) |> print(n = 20)

cat("--- state net flows, ages 2-8, by year-pair: gross flow and spread of state rates\n")
agemix <- read_csv("data/net_imports_agemix_counts.csv", show_col_types = FALSE)
long <- read_csv("data/net_imports_long.csv", show_col_types = FALSE) |> filter(method == "old")
stock <- read_csv("data/state_vehtype_stock_by_year.csv", show_col_types = FALSE)
flows <- agemix |> summarise(gross_flow_k = sum(abs(count_agemix)) / 2 / 1e3, .by = year) |>
  left_join(stock |> summarise(stock = sum(stock), .by = year), by = join_by(year)) |>
  mutate(gross_pct_of_stock = round(100 * gross_flow_k * 1e3 / stock, 3), gross_flow_k = round(gross_flow_k)) |>
  left_join(long |> filter(!(statename == "Tennessee" & year == 2014)) |>
              summarise(sd_rate_pct = round(100 * sd(value, na.rm = TRUE), 2), mad_rate_pct = round(100 * mad(value, na.rm = TRUE), 2), .by = year),
            by = join_by(year)) |>
  mutate(pair = paste0(year, "/", (year + 1) %% 100)) |> select(pair, gross_flow_k, gross_pct_of_stock, sd_rate_pct, mad_rate_pct)
print(flows, n = 20)
write_csv(flows, file.path(out, "state_net_flow_size_by_pair.csv"))

cat("--- does each state's 2023/24 rate look like a scaled-down copy of its usual rate? slope of rate on the state's 2015-2019 mean rate\n")
base <- long |> filter(year %in% 2015:2019) |> summarise(base = mean(value, na.rm = TRUE), .by = c(VehicleClass, statename))
long |> left_join(base, by = join_by(VehicleClass, statename)) |> filter(!(statename == "Tennessee" & year == 2014)) |>
  summarise(slope = round(coef(lm(value ~ base))[2], 2), r = round(cor(value, base, use = "complete.obs"), 2), .by = year) |>
  mutate(pair = paste0(year, "/", (year + 1) %% 100)) |> select(pair, slope, r) |> print(n = 20)
