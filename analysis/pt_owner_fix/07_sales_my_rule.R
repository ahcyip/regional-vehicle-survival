# Which model years do the "sales" extracts hold? Compare raw counts of model year == file year and >= file year
# with the totals of the existing files (exp14 14,908,446 ... exp22 13,365,959; 2023-2025 from the county-fix branch).
suppressPackageStartupMessages(library(tidyverse)); options(width = 200)
o <- readRDS("analysis/pt_owner_fix/owner_flags_all_years.rds")
o |> filter(!is.na(my)) |> summarise(eq = sum(vehicles[my == year]), ge = sum(vehicles[my >= year]), .by = year) |>
  mutate(existing = c(14908446, 16405784, 15973829, 16695316, 15690451, 15763852, 13265328, 13798602, 13365959, 20401160, 17650928, 17735249),
         eq_ratio = round(existing / eq, 4), ge_ratio = round(existing / ge, 4)) |> print()
