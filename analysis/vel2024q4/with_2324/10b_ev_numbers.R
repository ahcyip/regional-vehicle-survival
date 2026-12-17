suppressPackageStartupMessages(library(tidyverse)); options(width = 250)
old <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/vel2024q4/outputs_without_2023_24_2026-12-08"
new <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/est net flows"
# Since 2026-12-09 the current report outputs are split: net-flow outputs in est net flows/, the others
# (makemodel/, cohort/, survival by powertrain in ev/) in docs/figures/. cur() finds a file in either place.
FIG <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/docs/figures"
cur <- function(...) { a <- file.path(new, ...); b <- file.path(FIG, ...); if (!file.exists(a) && file.exists(b)) b else a }
ls_cur <- function(d, ...) union(list.files(file.path(new, d), ...), list.files(file.path(FIG, d), ...))
rd2 <- \(sub, f) bind_rows(old = read_csv(file.path(old, sub, f), show_col_types = FALSE), new = read_csv(cur(sub, f), show_col_types = FALSE), .id = "src")
w <- rd2("ev", "state_net_flows_by_powertrain_window.csv")
x <- w |> select(src, Tech, statename, rate, count, stock) |> pivot_wider(names_from = Tech, values_from = c(rate, count, stock))
cat("== states: BEV count, BEV rate %, ICE rate %\n")
x |> filter(statename %in% c("California", "New York", "New Jersey", "Utah", "Washington", "Texas", "Georgia", "Nevada", "Maryland", "Florida", "Arizona")) |>
  transmute(src, statename, bev_count = round(count_BEV, -1), bev_rate = round(100 * rate_BEV, 1), ice_rate = round(100 * rate_ICE, 1), bev_stock = round(stock_BEV, -2)) |> arrange(statename, src) |> print(n = 30)
cat("== Spearman BEV vs ICE rate, states with 1,000+ BEVs\n")
x |> filter(stock_BEV >= 1000) |> summarise(n = n(), rho = round(cor(rate_BEV, rate_ICE, method = "spearman"), 2), .by = src) |> print()
cat("== largest BEV exporters and importers (new)\n")
x |> filter(src == "new") |> arrange(count_BEV) |> transmute(statename, bev_count = round(count_BEV, -1), bev_rate = round(100 * rate_BEV, 1)) |> slice(c(1:6, (n() - 8):n())) |> print()
y <- rd2("ev", "state_net_flows_by_powertrain_by_year.csv"); cat("== by-year columns:", names(y), "\n")
# rank correlation of BEV rates between windows of two, three and four year-pairs (coverage breaks as in the report's by-year file)
yy <- y |> filter(Tech == "BEV")
win <- list(two = c(2021, 2024), three = c(2021, 2022, 2024), four = c(2020, 2021, 2022, 2024))
r <- map(c(old = "old", new = "new"), \(s) imap(win, \(yrs, nm) yy |> filter(src == s, year %in% yrs) |> summarise(count = mean(count), stock = mean(stock), .by = statename) |>
                                                  transmute(statename, window = nm, rate = count / stock, stock)) |> list_rbind() |>
           filter(stock >= 1000) |> select(-stock) |> pivot_wider(names_from = window, values_from = rate) |> drop_na() |>
           summarise(n = n(), two_three = round(cor(two, three, method = "spearman"), 2), three_four = round(cor(three, four, method = "spearman"), 2), two_four = round(cor(two, four, method = "spearman"), 2))) |> list_rbind(names_to = "src")
print(r)
p <- rd2("makemodel", "age2to8_survival_by_pair.csv")
cat("== age 2-8 annual survival by pair, consistent powertrain version (%), BEV and ICE\n"); print(unique(p$version))
p |> filter(pt %in% c("BEV", "ICE"), !str_detect(version, "labelled")) |> transmute(src, version, year, pt, s = round(100 * survival, 1)) |>
  pivot_wider(names_from = c(pt, src), values_from = s) |> mutate(gap_new = BEV_new - ICE_new, gap_old = BEV_old - ICE_old) |> arrange(version, year) |> print(n = 30)
