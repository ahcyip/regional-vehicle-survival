# National cumulative curve under candidate averaging windows (Tennessee left out of national 2014/15).
# Run from the repo root: Rscript "analysis/yearpair_review/national_windows.R"
suppressPackageStartupMessages(library(tidyverse))
st <- read_csv("data/pipeline_state_survival_14to25.csv", show_col_types = FALSE) |>
  filter(!is.na(VehicleClass), !is.na(Age1), Age1 >= 1, Age1 <= 40)
nat <- st |> filter(!(state_name == "Tennessee" & year_pair == 20142015)) |>
  summarise(s = sum(CY2) / sum(CY1), .by = c(year_pair, Age1))
med <- function(pairs) {
  a <- nat |> filter(year_pair %in% pairs) |> summarise(s = mean(s), .by = Age1) |> arrange(Age1) |>
    mutate(c = cumprod(s), age = Age1 + 1)
  tibble(age_at_75 = approx(c(1, a$c), c(1, a$age), 0.75)$y, median = approx(c(1, a$c), c(1, a$age), 0.5)$y,
         pct_at_40 = 100 * tail(a$c, 1))
}
yp <- \(y) as.numeric(paste0(y, y + 1))
sets <- list(`2015/16-2019/20 (current)` = yp(2015:2019),
             `2014/15-2022/23` = yp(2014:2022),
             `2015/16-2022/23` = yp(2015:2022),
             `all except 2023/24` = yp(setdiff(2014:2024, 2023)),
             `all 11` = yp(2014:2024))
res <- imap(sets, \(p, nm) med(p) |> mutate(window = nm, .before = 1)) |> list_rbind() |> mutate(across(where(is.numeric), \(x) round(x, 2)))
print(res)
write_csv(res, "analysis/yearpair_review/national_curve_by_window.csv")
