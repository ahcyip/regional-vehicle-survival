suppressPackageStartupMessages(library(tidyverse)); options(width = 220)
new <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/est net flows"
# Since 2026-12-09 the current report outputs are split: net-flow outputs in est net flows/, the others
# (makemodel/, cohort/, survival by powertrain in ev/) in docs/figures/. cur() finds a file in either place.
FIG <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/docs/figures"
cur <- function(...) { a <- file.path(new, ...); b <- file.path(FIG, ...); if (!file.exists(a) && file.exists(b)) b else a }
ls_cur <- function(d, ...) union(list.files(file.path(new, d), ...), list.files(file.path(FIG, d), ...))
m <- read_csv(cur("makemodel/mm_survival_all_models.csv"), show_col_types = FALSE, guess_max = 1e5)
cat("== exact age-10 values\n")
m |> filter(age_reached == 10, (make == "FIAT" & model == "500E") | (make == "NISSAN" & model == "LEAF") | (make == "TOYOTA" & model == "AVALON" & powertrain == "ICE") | (make == "DODGE" & model == "RAM 1500") | (make == "RAM" & model == "1500")) |>
  transmute(make, model, powertrain, cum = round(100 * cum_survival, 3)) |> print()
g <- read_csv(cur("makemodel/generation_curves.csv"), show_col_types = FALSE)
cat("== Leaf groups: annual loss % by age reached (ages reached 5+)\n")
g |> filter(str_detect(set, "Leaf")) |> filter(age_reached >= 5) |> transmute(gen = str_trunc(gen, 28), age_reached, loss = round(100 * (1 - survival), 1)) |>
  pivot_wider(names_from = age_reached, values_from = loss) |> print(width = 220)
cat("== Leaf groups: lowest annual survival\n")
g |> filter(str_detect(set, "Leaf")) |> slice_min(survival, n = 2, by = gen) |> transmute(gen = str_trunc(gen, 28), age, age_reached, s = round(100 * survival, 1)) |> print()
cat("== Bolt: annual survival % by age (age = start of step)\n")
g |> filter(set == "Chevrolet Bolt") |> transmute(gen = str_trunc(gen, 20), age, s = round(100 * survival, 1)) |> pivot_wider(names_from = age, values_from = s) |> print()
cat("== Fusion Energi and i3, e-Golf annual survival by age\n")
g |> filter(set %in% c("Ford Fusion Energi", "BMW i3", "Volkswagen e-Golf")) |> transmute(gen = str_trunc(gen, 24), age, s = round(100 * survival, 1)) |> pivot_wider(names_from = age, values_from = s) |> print(width = 220)
y <- read_csv(cur("ev/state_net_flows_by_powertrain_by_year.csv"), show_col_types = FALSE) |> filter(Tech == "BEV")
win <- list(three = c(2021, 2022, 2024), four = c(2021, 2022, 2023, 2024), five = c(2020, 2021, 2022, 2023, 2024), two = c(2021, 2024))
r <- imap(win, \(yrs, nm) y |> filter(year %in% yrs) |> summarise(count = mean(count), stock = mean(stock), .by = statename) |> transmute(statename, window = nm, rate = count / stock, stock)) |> list_rbind() |>
  filter(stock >= 1000) |> select(-stock) |> pivot_wider(names_from = window, values_from = rate) |> drop_na()
cat("== Spearman of the four-pair window (2021/22 to 2024/25) with others; n =", nrow(r), "\n")
print(round(cor(r |> select(-statename), method = "spearman"), 3))
b <- read_csv(cur("makemodel/benchmark_survival.csv"), show_col_types = FALSE)
cat("== benchmark ends\n"); b |> slice_max(age_reached, n = 1, by = series) |> transmute(series, age_reached, cum = round(100 * cum_survival, 1)) |> print()
write_csv(b |> filter(series %in% c("BEV", "HEV", "ICE", "PHEV"), age_reached <= 25) |> transmute(pt = series, age = age_reached, cum = round(cum_survival, 4)), "chart1_rows.csv")
cat("== pair diagnostic\n"); s <- read_csv(cur("makemodel/screening_summary.csv"), show_col_types = FALSE); print(s)
