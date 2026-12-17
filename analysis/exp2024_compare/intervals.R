suppressPackageStartupMessages(library(tidyverse))
p <- read_csv("analysis/viod/mm_panel/national_mm_panel.csv", show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e6) |>
  summarise(v = sum(vehicles), .by = c(snapshot, model_year))
vel <- read_csv("analysis/exp2024_compare/all_sources_state_cls_my.csv", show_col_types = FALSE, num_threads = 1, lazy = FALSE) |>
  filter(source == "Velocity", snapshot == "2024Q4") |> summarise(v = sum(vehicles), .by = model_year) |> mutate(snapshot = "2024Q4 Velocity")
# put the panel on the same scope as Velocity is not needed for rates; panel includes ~75k blank-state vehicles
p <- bind_rows(p, vel)
iv <- tribble(~from, ~to, ~nominal_q,
  "2018Q4", "2019Q4", 4, "2019Q4", "2020Q4", 4, "2020Q4", "2021Q4", 4, "2021Q4", "2022Q4", 4, "2022Q4", "2023Q4", 4,
  "2023Q4", "2024Q2", 2, "2024Q2", "2024Q4", 2, "2024Q2", "2024Q4 Velocity", 2, "2023Q4", "2024Q4", 4, "2023Q4", "2024Q4 Velocity", 4,
  "2024Q4", "2025Q4", 4, "2024Q4 Velocity", "2025Q4", 4, "2025Q4", "2026Q1", 1, "2026Q1", "2026Q2", 1, "2025Q4", "2026Q2", 2)
res <- pmap(iv, \(from, to, nominal_q) {
  y0 <- as.integer(str_sub(from, 1, 4))
  a <- p |> filter(snapshot == from) |> select(model_year, v0 = v)
  b <- p |> filter(snapshot == to) |> select(model_year, v1 = v)
  j <- full_join(a, b, by = join_by(model_year)) |> mutate(across(c(v0, v1), \(x) coalesce(x, 0)), age = y0 - model_year)
  tibble(interval = paste(from, "->", to), nominal_q,
         entries_m = sum((j$v1 - j$v0)[j$age <= 1]) / 1e6,
         loss_2_5 = 1 - sum(j$v1[j$age %in% 2:5]) / sum(j$v0[j$age %in% 2:5]),
         loss_6_10 = 1 - sum(j$v1[j$age %in% 6:10]) / sum(j$v0[j$age %in% 6:10]),
         loss_11_15 = 1 - sum(j$v1[j$age %in% 11:15]) / sum(j$v0[j$age %in% 11:15]),
         loss_16_20 = 1 - sum(j$v1[j$age %in% 16:20]) / sum(j$v0[j$age %in% 16:20]),
         loss_21_30 = 1 - sum(j$v1[j$age %in% 21:30]) / sum(j$v0[j$age %in% 21:30]))
}) |> list_rbind()
cat("== entries (millions) and loss (%) per interval, as labelled ==\n")
print(as.data.frame(res |> mutate(entries_m = round(entries_m, 2), across(starts_with("loss"), \(x) round(100 * x, 2)))))
write_csv(res, "analysis/exp2024_compare/interval_losses.csv")
