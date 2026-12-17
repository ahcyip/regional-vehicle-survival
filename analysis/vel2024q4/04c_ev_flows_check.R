# Re-run of ev_survival.qmd section 3 (state net flows of used EVs) with
# (1) 2023/24 left out and (2) the state-year coverage breaks applied.
# Usage: Rscript ev_flows_rerun.R <repo_dir> <out_dir>
suppressPackageStartupMessages(library(tidyverse))

args <- commandArgs(trailingOnly = TRUE)
repo <- args[1]
out_dir <- args[2]
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

techs <- c("BEV", "PHEV", "ICEV_Gasoline")
tech_labels <- c(BEV = "BEV", PHEV = "PHEV", ICEV_Gasoline = "ICE")

read_tech <- function(file) {
  read_csv(file.path(repo, "data", file), show_col_types = FALSE, num_threads = 1, lazy = FALSE) |>
    filter(Tech %in% techs, !is.na(VehicleClass), Age1 >= 1) |>
    transmute(year = as.integer(str_sub(as.character(year_pair), 1, 4)),
              Tech = factor(tech_labels[Tech], levels = tech_labels),
              statename = state_name, VehicleClass, age = Age1,
              n_t = coalesce(CY1, 0), n_t1 = coalesce(CY2, 0))
}
nat <- read_tech("pipeline_national_survival_tech_14to25.csv") |> select(-statename)
st <- read_tech("pipeline_state_survival_tech_14to25.csv")
breaks <- read_csv(file.path(repo, "data/raw/state_year_coverage_breaks.csv"), show_col_types = FALSE) |>
  filter(is.na(only_with_2024_file)) |> transmute(statename = state_name, year)

# does the national file equal the pooled states, with and without the break state-years?
pool_cmp <- function(df, label) {
  df |>
    summarise(s_t = sum(n_t), s_t1 = sum(n_t1), .by = c(year, Tech, VehicleClass, age)) |>
    inner_join(nat, by = join_by(year, Tech, VehicleClass, age)) |>
    summarise(max_abs_diff = max(abs(s_t - n_t), abs(s_t1 - n_t1)), .by = year) |>
    mutate(pooling = label)
}
cat("\n== national file vs pooled states ==\n")
bind_rows(pool_cmp(st, "all states"),
          pool_cmp(anti_join(st, breaks, by = join_by(statename, year)), "breaks left out")) |>
  pivot_wider(names_from = pooling, values_from = max_abs_diff) |>
  arrange(year) |> print(n = 20)

# label consistency: pooled age 2-8 survival by pair and powertrain
cat("\n== national age 2-8 survival by pair (national file) ==\n")
nat |>
  filter(age >= 2, age <= 8) |>
  summarise(survival = sum(n_t1) / sum(n_t), stock = sum(n_t), .by = c(year, Tech)) |>
  mutate(survival = round(100 * survival, 1)) |>
  pivot_wider(names_from = Tech, values_from = c(survival, stock)) |>
  arrange(year) |> print(n = 20, width = 200)

# flows: rule = "old" (all states, national = pooled states) or "breaks" (break
# state-years left out of national survival and of the state's own averages)
make_flows <- function(rule) {
  st_use <- if (rule == "breaks") anti_join(st, breaks, by = join_by(statename, year)) else st
  nat_s <- st_use |>
    filter(age >= 2, age <= 8) |>
    summarise(n_t = sum(n_t), n_t1 = sum(n_t1), .by = c(year, Tech, VehicleClass, age)) |>
    filter(n_t > 0) |>
    transmute(year, Tech, VehicleClass, age, S_nat = n_t1 / n_t)
  st_use |>
    filter(age >= 2, age <= 8) |>
    inner_join(nat_s, by = join_by(year, Tech, VehicleClass, age)) |>
    summarise(count = sum(n_t1 - S_nat * n_t), stock = sum(n_t), .by = c(year, Tech, statename)) |>
    mutate(rate = if_else(stock > 0, count / stock, NA_real_), rule = rule)
}
flows <- bind_rows(make_flows("old"), make_flows("breaks"))
stopifnot(flows |> summarise(net = sum(count), .by = c(rule, year, Tech)) |> pull(net) |> abs() |> max() < 1e-3)

windows <- list(
  `old: 2021/22, 2023/24, 2024/25` = list(rule = "old", years = c(2021, 2023, 2024)),
  `A: 2021/22, 2024/25` = list(rule = "breaks", years = c(2021, 2024)),
  `B: 2021/22, 2022/23, 2024/25` = list(rule = "breaks", years = c(2021, 2022, 2024)),
  `C: 2020/21, 2021/22, 2022/23, 2024/25` = list(rule = "breaks", years = c(2020, 2021, 2022, 2024))
)
flows_win <- imap(windows, \(w, nm) {
  flows |>
    filter(rule == w$rule, year %in% w$years) |>
    summarise(count = mean(count), stock = mean(stock), n_pairs = n(), .by = c(Tech, statename)) |>
    mutate(rate = if_else(stock > 0, count / stock, NA_real_), window = nm)
}) |> list_rbind()

write_csv(flows, file.path(out_dir, "ev_flows_by_year_both_rules.csv"))
write_csv(flows_win, file.path(out_dir, "ev_flows_window_variants.csv"))

for (nm in names(windows)) {
  cat("\n==", nm, ": BEV ==\n")
  d <- flows_win |> filter(window == nm, Tech == "BEV") |> arrange(count)
  d |> slice(c(1:8, (n() - 9):n())) |>
    transmute(statename, count = round(count, -1), rate = round(100 * rate, 1), stock = round(stock, -2), n_pairs) |>
    print(n = 20)
  ev_ice <- flows_win |> filter(window == nm) |>
    select(Tech, statename, rate, stock) |>
    pivot_wider(names_from = Tech, values_from = c(rate, stock)) |>
    filter(stock_BEV >= 1000)
  cat("Spearman BEV vs ICE rate (states with >= 1,000 BEVs, n =", nrow(ev_ice), "):",
      round(cor(ev_ice$rate_ICE, ev_ice$rate_BEV, method = "spearman"), 2), "\n")
  cat("Gross BEV flow (sum of positive counts):", round(sum(d$count[d$count > 0]), -2), "\n")
}

# how closely do the window variants agree, state by state (BEV)?
cat("\n== BEV rate agreement between windows (Spearman, states with >= 1,000 BEVs) ==\n")
wide <- flows_win |> filter(Tech == "BEV", stock >= 1000) |>
  select(statename, window, rate) |> pivot_wider(names_from = window, values_from = rate) |> drop_na()
print(round(cor(wide[-1], method = "spearman"), 2))

cat("\n== BEV by year, selected states (rule = breaks): count and rate % ==\n")
flows |>
  filter(rule == "breaks", Tech == "BEV", year >= 2019,
         statename %in% c("California", "New York", "New Jersey", "Utah", "Washington", "Georgia",
                          "Texas", "Arizona", "Nevada", "Florida", "Colorado", "Oregon")) |>
  transmute(statename, year, cell = paste0(round(count, -1), " (", round(100 * rate, 1), "%)")) |>
  pivot_wider(names_from = year, values_from = cell) |> print(width = 250)
