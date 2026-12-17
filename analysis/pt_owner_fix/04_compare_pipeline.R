# Pipeline outputs before and after the consistency repair: what differs.
suppressPackageStartupMessages(library(tidyverse)); options(width = 220, pillar.sigfig = 5)
A <- "analysis/pt_owner_fix/data_after"; B <- "data"
rd <- \(d, f) read_csv(file.path(d, f), show_col_types = FALSE, guess_max = 1e6)
f <- "state_vehtype_stock_by_year.csv"; b <- rd(B, f); a <- rd(A, f)
cat("== state_vehtype_stock_by_year: columns", names(b), "\n")
keys <- setdiff(names(b), names(b)[map_lgl(b, is.numeric) & !names(b) %in% c("year")])
num <- setdiff(names(b), keys)
cmp <- full_join(b, a, by = keys, suffix = c("_b", "_a"))
for (v in num) { d <- cmp |> mutate(diff = .data[[paste0(v, "_a")]] - .data[[paste0(v, "_b")]]) |> filter(is.na(diff) | diff != 0)
  cat(v, ": rows that differ", nrow(d), "\n"); print(head(d |> arrange(desc(abs(diff))), 12)) }
cat("\n== national survival by powertrain, ages 2-8 pooled, by year-pair\n")
tk <- \(d) rd(d, "pipeline_national_survival_tech_14to25.csv")
print(names(tk(B)))
