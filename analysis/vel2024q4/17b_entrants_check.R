suppressPackageStartupMessages(library(tidyverse)); options(width = 200)
dirs <- c(original = "analysis/rename_fix/data_original", rep_delivered = "analysis/rename_fix/data_repaired_delivered", deliv_backup = "analysis/vel2024q4/data_with_delivered_2024", alt = "data")
dirs <- dirs[dir.exists(dirs)]
x <- imap(dirs, \(d, s) read_csv(file.path(d, "pipeline_national_survival_14to25.csv"), show_col_types = FALSE, guess_max = 1e6)) |> list_rbind(names_to = "src") |>
  mutate(paper_year = as.integer(str_sub(year_pair, 1, 4)) + 1L, CY1 = coalesce(CY1, 0), CY2 = coalesce(CY2, 0), cls = coalesce(VehicleClass, "none"))
cat("== entrants (Age1 <= 0), millions, by version\n")
x |> filter(Age1 <= 0, cls != "none") |> summarise(e = round(sum(CY2 - CY1) / 1e6, 2), .by = c(src, paper_year)) |> pivot_wider(names_from = src, values_from = e) |> arrange(paper_year) |> print(n = 12)
cat("== entrants by class, alt vs original, paper years 2019 and 2024\n")
x |> filter(Age1 <= 0, paper_year %in% c(2019, 2024)) |> summarise(e = round(sum(CY2 - CY1) / 1e6, 2), .by = c(src, paper_year, cls)) |> pivot_wider(names_from = src, values_from = e) |> arrange(paper_year, cls) |> print(n = 20)
cat("== Age1 values <= 0 present\n"); print(x |> filter(Age1 <= 0) |> count(src, Age1))
