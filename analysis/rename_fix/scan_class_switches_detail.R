# Raw names behind the class-mix jumps that cross the groups the survival analysis uses
# (Car = Compact + Midsize; SUV; Pickup; outside = CLT_2b, exclude, no class). Run from the repo root.
suppressMessages(library(tidyverse)); options(width = 260)
grp <- function(x) case_when(x %in% c("Compact", "Midsize") ~ "Car", x %in% c("SUV", "Pickup") ~ x, TRUE ~ "outside")
n <- readRDS("analysis/vel2024q4/names_class_all_years.rds") |> filter(!is.na(model_year), model_year >= 1967) |> mutate(g = grp(final))
mix <- n |> summarise(v = sum(vehicles), .by = c(make, model, model_year, year, g))
tot <- mix |> summarise(tot = sum(v), .by = c(make, model, model_year, year))
full <- tot |> cross_join(tibble(g = c("Car", "SUV", "Pickup", "outside"))) |> left_join(mix, by = join_by(make, model, model_year, year, g)) |> mutate(v = coalesce(v, 0), share = v / tot)
pair <- full |> inner_join(full |> transmute(make, model, model_year, g, year = year - 1, tot2 = tot, share2 = share), by = join_by(make, model, model_year, year, g)) |>
  filter(year + 1 - model_year >= 2) |> mutate(d = share2 - share)
sw <- pair |> summarise(moved = sum(pmax(d, 0)) * first(pmin(tot, tot2)), share_moved = sum(pmax(d, 0)),
                        from = paste(g[d < -0.01], collapse = "+"), to = paste(g[d > 0.01], collapse = "+"), .by = c(make, model, model_year, year)) |>
  filter(share_moved >= 0.03, moved >= 100)
cat("== cross-group cases (3+ points and 100+ vehicles):", nrow(sw), "\n== by file-pair (thousands)\n")
sw |> summarise(cases = n(), k = round(sum(moved) / 1e3, 1), .by = year) |> arrange(year) |> print()
fam <- sw |> summarise(k = round(sum(moved) / 1e3, 1), my_lo = min(model_year), my_hi = max(model_year), pairs = paste(sort(unique(paste0(year, "/", (year + 1) %% 100))), collapse = " "),
                       .by = c(make, model, from, to)) |> arrange(desc(k))
cat("\n== by family and direction\n"); print(fam, n = 80)
saveRDS(sw, "analysis/rename_fix/class_switch_scan_groups.rds")
cat("\n== raw names of each family, model years involved: thousands by raw name, class and file year\n")
keys <- sw |> summarise(my_lo = min(model_year), my_hi = max(model_year), k = sum(moved), .by = c(make, model)) |> arrange(desc(k))
for (i in seq_len(nrow(keys))) {
  k <- keys[i, ]
  cat("\n--", k$make, k$model, "model years", k$my_lo, "-", k$my_hi, "\n")
  n |> filter(make == k$make, model == k$model, model_year >= k$my_lo, model_year <= k$my_hi) |>
    summarise(v = round(sum(vehicles) / 1e3, 1), .by = c(make_raw, model_raw, final, year)) |> arrange(year) |>
    pivot_wider(names_from = year, values_from = v, values_fill = 0) |> arrange(desc(rowSums(across(where(is.numeric))))) |> as.data.frame() |> print()
}
