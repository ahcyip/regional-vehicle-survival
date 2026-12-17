suppressPackageStartupMessages(library(tidyverse))
p <- read_csv("analysis/viod/mm_panel/national_mm_panel.csv", show_col_types = FALSE, num_threads = 1, lazy = FALSE, guess_max = 1e6) |>
  summarise(v = sum(vehicles), .by = c(snapshot, snap_time, model_year))
final <- p |> summarise(final = max(v), .by = model_year)
res <- p |> mutate(Y = as.integer(str_sub(snapshot, 1, 4))) |> left_join(final, by = join_by(model_year)) |>
  summarise(total_m = sum(v)/1e6, next_my_m = sum(v[model_year == Y + 1])/1e6, cur_my_m = sum(v[model_year == Y])/1e6,
            cur_my_share_of_peak = sum(v[model_year == Y]) / sum(final[model_year == Y]),
            next_my_share_of_peak = sum(v[model_year == Y + 1]) / sum(final[model_year == Y + 1]), .by = c(snapshot, snap_time)) |>
  arrange(snap_time) |> mutate(across(where(is.double), \(x) round(x, 3)))
print(as.data.frame(res))
cat("\npeak count by model year (millions)\n")
print(as.data.frame(final |> filter(model_year >= 2013) |> arrange(model_year) |> mutate(final = round(final/1e6, 2))))
