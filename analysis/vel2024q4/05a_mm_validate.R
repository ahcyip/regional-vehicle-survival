# Can a make/model snapshot be extrapolated one quarter ahead when only class x model-year x powertrain
# totals are known for the target date? Tested on triples of delivered snapshots where the target is known.
suppressPackageStartupMessages(library(tidyverse))
options(width = 250)
P <- "C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/viod/mm_panel/national_mm_panel.csv"
dict <- read_csv("c:/users/ayip/documents/github/tempo-data/preprocessing/ldv-experian/segment_make_model_full_dictionary_2026.csv", show_col_types = FALSE) |>
  filter(!is.na(IHS2018MAKE), !is.na(IHS2018MODEL)) |> distinct(IHS2018MAKE, IHS2018MODEL, .keep_all = TRUE) |>
  rename(make_raw = IHS2018MAKE, model_raw = IHS2018MODEL, cls = YipTEMPOClass)
panel <- read_csv(P, show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 4e5)
cat("snapshots:", paste(sort(unique(panel$snapshot)), collapse = " "), "\n")
p <- panel |> filter(snapshot >= "2023Q4") |>
  mutate(make_raw = str_to_upper(make_raw), model_raw = str_to_upper(model_raw)) |>
  left_join(dict, by = join_by(make_raw, model_raw)) |>
  mutate(cls = coalesce(cls, "(none)")) |>
  summarise(n = sum(vehicles), .by = c(snapshot, make, model, model_year, powertrain_fixed, cls)) |>
  rename(pt = powertrain_fixed)
cat("== class totals by snapshot (millions)\n")
p |> summarise(m = round(sum(n) / 1e6, 2), .by = c(snapshot, cls)) |> pivot_wider(names_from = snapshot, values_from = m, names_sort = TRUE) |> print()

triple <- function(s0, s1, s2, cy) {
  w <- p |> filter(snapshot %in% c(s0, s1, s2)) |>
    mutate(k = c("n0", "n1", "n2")[match(snapshot, c(s0, s1, s2))]) |> select(-snapshot) |>
    pivot_wider(names_from = k, values_from = n, values_fill = 0) |>
    mutate(age = cy - model_year, cell = paste(cls, model_year, pt))
  w |> mutate(triple = paste(s0, s1, s2, sep = " > "))
}
tr <- bind_rows(triple("2025Q4", "2026Q1", "2026Q2", 2026), triple("2023Q4", "2024Q2", "2024Q4", 2024))

predict_q <- function(w, theta, k = 50) {
  w |> mutate(r = (n1 + k) / (n0 + k),                      # the cell's own change over the earlier quarter (shrunk for small cells)
              M0 = sum(n0), M1 = sum(n1), M2 = sum(n2), .by = c(triple, cell)) |>
    mutate(rbar = (M1 + k) / (M0 + k),
           raw = n1 * (r / rbar)^theta,                     # keep theta of the cell's deviation from its margin cell
           pred = raw * M2 / sum(raw), .by = c(triple, cell)) |>
    mutate(pred = if_else(is.finite(pred), pred, n1))
}
score <- function(d) d |> filter(n1 >= 2000, n2 > 0) |>
  mutate(grp = case_when(age <= 1 ~ "age <=1 (new)", age <= 8 ~ "age 2-8", age <= 15 ~ "age 9-15", TRUE ~ "age 16+")) |>
  summarise(cells = n(), veh_m = sum(n1) / 1e6,
            actual_chg_pct = 100 * (sum(n2) / sum(n1) - 1),
            # error in the quarter's change, in points of the starting count, vehicle-weighted
            mae_pts = 100 * sum(abs(pred - n2)) / sum(n1),
            rmse_pts = 100 * sqrt(weighted.mean(((pred - n2) / n1)^2, n1)),
            p90_abs_pts = 100 * quantile(abs(pred - n2) / n1, 0.9), .by = c(triple, grp))
cat("\n== error of the predicted quarter-ahead count, by method (cells with >= 2,000 vehicles)\n")
res <- map(c(carry = NA, margin = 0, t25 = 0.25, t50 = 0.5, t75 = 0.75, t100 = 1), \(th) {
  d <- if (is.na(th)) tr |> mutate(pred = n1) else predict_q(tr, th)
  score(d)
}) |> list_rbind(names_to = "method")
res |> select(triple, grp, method, cells, veh_m, actual_chg_pct, mae_pts, rmse_pts, p90_abs_pts) |>
  mutate(across(where(is.double), \(x) round(x, 3))) |> arrange(triple, grp, method) |> print(n = 60)

cat("\n== persistence: does a cell's deviation from its margin cell in one quarter repeat in the next? (age 2+, >= 5,000 vehicles)\n")
dev <- tr |> mutate(M0 = sum(n0), M1 = sum(n1), M2 = sum(n2), .by = c(triple, cell)) |>
  filter(age >= 2, n0 >= 5000, n1 > 0, n2 > 0) |>
  mutate(d1 = log(n1 / n0) - log(M1 / M0), d2 = log(n2 / n1) - log(M2 / M1))
dev |> summarise(cells = n(), cor = cor(d1, d2), slope = coef(lm(d2 ~ d1, weights = n1))[2],
                 sd_d1_pts = 100 * sd(d1), sd_d2_pts = 100 * sd(d2), .by = triple) |> print()
cat("\n== same, by model (all model years of a make/model/powertrain together, >= 20,000 vehicles)\n")
tr |> filter(age >= 2) |> summarise(across(c(n0, n1, n2), sum), .by = c(triple, make, model, pt, cls)) |>
  mutate(M0 = sum(n0), M1 = sum(n1), M2 = sum(n2), .by = c(triple, cls, pt)) |> filter(n0 >= 20000) |>
  mutate(d1 = log(n1 / n0) - log(M1 / M0), d2 = log(n2 / n1) - log(M2 / M1)) |>
  summarise(models = n(), cor = cor(d1, d2), slope = coef(lm(d2 ~ d1, weights = n1))[2], sd_d1_pts = 100 * sd(d1), sd_d2_pts = 100 * sd(d2), .by = triple) |> print()
saveRDS(tr, "mm_triples.rds")
