# cohort_survival.qmd outputs before (rendered 2026-11-23: delivered 2024 file, files before the renamed-model and
# consistency repairs) and after (2026-12-11: second 2024 Q4 file, repaired files).
suppressPackageStartupMessages(library(tidyverse)); options(width = 230, pillar.sigfig = 4)
B <- "analysis/pt_owner_fix/cohort_before/docs_figures_cohort"; A <- "docs/figures/cohort"
rd <- \(d, f) read_csv(file.path(d, f), show_col_types = FALSE, guess_max = 1e5)
both <- \(f) bind_rows(rd(B, f) |> mutate(v = "before"), rd(A, f) |> mutate(v = "after"))
cat("== screened cells (steps treated as file changes, not survival): count by stratum\n")
sc <- both("screened_cells.csv"); print(names(sc))
sc |> count(v, stratum) |> pivot_wider(names_from = v, values_from = n, values_fill = 0) |> arrange(desc(before)) |> print(n = 40)
cat("\n== EV retention at fixed ages\n"); er <- both("ev_retention_at_fixed_ages.csv"); print(names(er)); print(er |> filter(v == "after") |> head(4))
cat("\n== relabel offsets\n"); print(as.data.frame(rd(B, "relabel_offsets_bev_phev_hev.csv"))); print(as.data.frame(rd(A, "relabel_offsets_bev_phev_hev.csv")))
cat("\n== pooled survival by pair and age band\n"); pp <- both("pooled_survival_by_pair_ageband.csv"); print(names(pp)); print(head(pp, 3))
cat("\n== vintage comparison fixed age spans\n"); vc <- both("vintage_comparison_fixed_age_spans.csv"); print(names(vc)); print(head(vc, 3))
cat("\n\n================ summary tables ================\n")
cat("== share of the cohort left at age 5 (observed, percent), by model year\n")
er |> filter(age == 5, stratum %in% c("BEV", "PHEV", "ICE")) |> mutate(s = round(100 * observed, 1)) |> select(v, stratum, model_year, s) |>
  pivot_wider(names_from = model_year, values_from = s, names_sort = TRUE) |> arrange(stratum, desc(v)) |> print()
cat("\n== same, with screened steps bridged\n")
er |> filter(age == 5, stratum %in% c("BEV", "PHEV")) |> mutate(s = round(100 * bridged, 1)) |> select(v, stratum, model_year, s) |>
  pivot_wider(names_from = model_year, values_from = s, names_sort = TRUE) |> arrange(stratum, desc(v)) |> print()
cat("\n== pooled annual survival by pair, all vehicles (percent): the 2023/24 and 2024/25 pairs use a different 2024 file now\n")
pp |> filter(stratum == "All vehicles") |> mutate(s = round(100 * survival, 1)) |> select(v, band, pair, s) |> pivot_wider(names_from = pair, values_from = s) |> arrange(band, desc(v)) |> print()
cat("\n== five-year survival, age 8 to 13, by class (range over model years, percent)\n")
vc |> filter(set == "Class", str_detect(span, "8 to 13")) |> summarise(lo = round(100 * min(S_raw), 1), hi = round(100 * max(S_raw), 1), .by = c(v, stratum)) |> arrange(stratum, desc(v)) |> print()
