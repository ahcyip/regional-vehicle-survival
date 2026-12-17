# ev_survival.qmd outputs before and after the consistency repair of the interim files (EV window 2021/22-2024/25).
suppressPackageStartupMessages(library(tidyverse)); options(width = 230, pillar.sigfig = 4)
B <- "analysis/pt_owner_fix/ev_before"; rd <- \(f) read_csv(f, show_col_types = FALSE, guess_max = 1e5)
both <- \(fb, fa) bind_rows(rd(fb) |> mutate(v = "before"), rd(fa) |> mutate(v = "after"))
cat("== national annual survival at ages 2-8 by year-pair (percent) and flagged pairs\n")
lc <- both(file.path(B, "docs_figures_ev/label_consistency_by_yearpair.csv"), "docs/figures/ev/label_consistency_by_yearpair.csv")
lc |> filter(Tech != "ICE") |> mutate(s = round(100 * survival, 1)) |> select(v, Tech, year, s) |> pivot_wider(names_from = year, values_from = s) |> arrange(Tech, desc(v)) |> print()
cat("flagged pairs before:", lc |> filter(v == "before", flag) |> transmute(x = paste(Tech, year)) |> pull(x) |> paste(collapse = ", "),
    "\nflagged pairs after: ", lc |> filter(v == "after", flag) |> transmute(x = paste(Tech, year)) |> pull(x) |> paste(collapse = ", "), "\n")
cat("\n== window (2021/22-2024/25): pooled annual survival at ages 2-8 and cumulative survival from age 1, by powertrain\n")
ns <- both(file.path(B, "docs_figures_ev/national_survival_by_powertrain.csv"), "docs/figures/ev/national_survival_by_powertrain.csv")
ns |> summarise(n_t = sum(n_t), n_t1 = sum(n_t1), .by = c(v, Tech, age)) |> mutate(s = n_t1 / n_t) |> arrange(v, Tech, age) |>
  mutate(cum = cumprod(s), .by = c(v, Tech)) |>
  summarise(ages2to8 = round(100 * sum(n_t1[between(age, 2, 8)]) / sum(n_t[between(age, 2, 8)]), 2),
            cum_to_8 = round(100 * cum[age == 8], 1), cum_to_10 = round(100 * cum[age == 10], 1), cum_to_13 = round(100 * cum[age == 13], 1),
            stock_age2to8_k = round(sum(n_t[between(age, 2, 8)]) / 1e3), .by = c(v, Tech)) |> arrange(Tech, desc(v)) |> print()
cat("\n== state net flows of used vehicles, window average: largest BEV flows, before and after\n")
fl <- both(file.path(B, "est_net_flows_ev/state_net_flows_by_powertrain_window.csv"), "est net flows/ev/state_net_flows_by_powertrain_window.csv")
w <- fl |> filter(Tech == "BEV") |> select(v, statename, count, rate) |> pivot_wider(names_from = v, values_from = c(count, rate))
w |> arrange(count_after) |> head(6) |> bind_rows(w |> arrange(desc(count_after)) |> head(6)) |>
  mutate(across(starts_with("count"), round), across(starts_with("rate"), \(x) round(100 * x, 1))) |> print()
cat("largest change in a state's BEV rate (points):", round(100 * max(abs(w$rate_after - w$rate_before), na.rm = TRUE), 2),
    "; in count:", round(max(abs(w$count_after - w$count_before), na.rm = TRUE)), "\n")
cat("Spearman, state BEV rate before vs after:", round(cor(w$rate_before, w$rate_after, method = "spearman", use = "complete.obs"), 3), "\n")
for (t in c("BEV", "PHEV")) {
  z <- fl |> filter(Tech %in% c(t, "ICE")) |> select(v, Tech, statename, rate, stock) |> pivot_wider(names_from = Tech, values_from = c(rate, stock))
  for (vv in c("before", "after")) { q <- z |> filter(v == vv, .data[[paste0("stock_", t)]] >= 5000)
    cat(t, "vs ICE state rates,", vv, ": Spearman", round(cor(q[[paste0("rate_", t)]], q$rate_ICE, method = "spearman", use = "complete.obs"), 2), "over", nrow(q), "states\n") }
}
p <- fl |> filter(Tech == "PHEV") |> select(v, statename, count, rate) |> pivot_wider(names_from = v, values_from = c(count, rate))
cat("PHEV: largest change in a state's rate (points):", round(100 * max(abs(p$rate_after - p$rate_before), na.rm = TRUE), 2), "; Spearman before vs after:",
    round(cor(p$rate_before, p$rate_after, method = "spearman", use = "complete.obs"), 3), "\n")
