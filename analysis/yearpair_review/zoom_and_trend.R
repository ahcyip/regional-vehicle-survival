# Zoomed slide-10 curves (ages 0-15, 75-100%), trend across year-pairs, and per-pair state-rate diagnostics.
# Run from the repo root: Rscript "analysis/yearpair_review/zoom_and_trend.R"
suppressPackageStartupMessages({ library(tidyverse); library(patchwork) })
out <- "analysis/yearpair_review"
lab <- \(yp) paste0(str_sub(yp, 1, 4), "/", str_sub(yp, 7, 8))

nat <- read_csv("data/pipeline_national_survival_14to25.csv", show_col_types = FALSE) |>
  filter(!is.na(VehicleClass), !is.na(Age1), Age1 >= 1, Age1 <= 40)
nat_orig <- read_csv("C:/Users/ayip/AppData/Local/Temp/claude/8ef86cb7ded986c2/6ac933b5-4e1c-401d-923b-24c03eb17887/scratchpad/baseline_before_county_fix/data/pipeline_national_survival_14to25.csv",
                     show_col_types = FALSE) |> filter(!is.na(VehicleClass), !is.na(Age1), Age1 >= 1, Age1 <= 40)

cum_curves <- function(d, ...) {
  d |> summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(year_pair, Age1, ...)) |>
    arrange(year_pair, ..., Age1) |>
    mutate(s = CY2 / CY1, cum = cumprod(s), age = Age1 + 1, .by = c(year_pair, ...)) |>
    bind_rows(distinct(d, year_pair, pick(...)) |> mutate(age = 1, cum = 1, s = NA)) |>
    mutate(pair = lab(year_pair))
}
cc <- cum_curves(nat)
avg <- cc |> filter(year_pair %in% c(20152016, 20162017, 20172018, 20182019, 20192020), age > 1) |>
  summarise(s = mean(s), .by = Age1) |> arrange(Age1) |> mutate(cum = cumprod(s), age = Age1 + 1) |>
  bind_rows(tibble(age = 1, cum = 1))
pairs <- sort(unique(cc$pair))
pal <- setNames(scales::viridis_pal(option = "turbo", begin = 0.08, end = 0.92)(length(pairs)), pairs)
lty <- setNames(if_else(pairs %in% c("2020/21", "2022/23"), "dashed", "solid"), pairs)

zoom_plot <- function(d, a, title) {
  ggplot(d |> filter(age <= 16), aes(age, cum, colour = pair, linetype = pair)) +
    geom_line(linewidth = 0.75) +
    geom_line(data = a |> filter(age <= 16), aes(age, cum), inherit.aes = FALSE, colour = "black", linewidth = 1.4) +
    scale_colour_manual(values = pal, name = "Year-pair") + scale_linetype_manual(values = lty, name = "Year-pair") +
    scale_x_continuous(breaks = seq(0, 15, 5), limits = c(0, 15)) +
    scale_y_continuous(labels = scales::label_percent(accuracy = 1), breaks = seq(0.75, 1, 0.05)) +
    coord_cartesian(ylim = c(0.75, 1.0), xlim = c(0, 15)) +
    labs(title = title, x = "Vehicle age (years)", y = "Share still registered (relative to age 1)") +
    theme_minimal(base_size = 11) +
    theme(panel.grid.minor = element_blank(), plot.background = element_rect(fill = "white", colour = NA))
}
avg_orig <- cum_curves(nat_orig) |> filter(year_pair %in% c(20152016, 20162017, 20172018, 20182019, 20192020), age > 1) |>
  summarise(s = mean(s), .by = Age1) |> arrange(Age1) |> mutate(cum = cumprod(s), age = Age1 + 1) |> bind_rows(tibble(age = 1, cum = 1))
p_zoom <- zoom_plot(cc, avg, "Repaired data") + labs(subtitle = "Black = 2015-2019 average; dashed = 2020/21, 2022/23")
ggsave(file.path(out, "fig_slide10_zoom_repaired.png"), p_zoom, width = 7.6, height = 4.9, dpi = 200)
p_both <- (zoom_plot(cum_curves(nat_orig), avg_orig, "Original data") + theme(legend.position = "none")) + p_zoom +
  plot_annotation(title = "Cumulative net survival by year-pair, ages 0-15, all light-duty vehicles")
ggsave(file.path(out, "fig_slide10_zoom_before_after.png"), p_both, width = 13, height = 5, dpi = 180)

# ranking of pairs at ages 5, 10, 15 and a linear trend in survival over the period
at <- cc |> filter(age %in% c(5, 10, 15)) |> select(pair, year_pair, age, cum)
cat("--- cumulative survival at ages 5, 10, 15 by year-pair (repaired), with rank (1 = highest)\n")
at |> mutate(rank = rank(-cum), cum = round(100 * cum, 2), .by = age) |>
  pivot_wider(id_cols = pair, names_from = age, values_from = c(cum, rank)) |> print(n = 20)
yr <- \(yp) as.integer(str_sub(yp, 1, 4))
fit_trend <- function(d, drop) {
  d |> filter(!pair %in% drop) |> mutate(t = yr(year_pair)) |>
    summarise(slope_pts_per_yr = round(100 * coef(lm(cum ~ t))[2], 3),
              p = round(summary(lm(cum ~ t))$coefficients[2, 4], 3), n = n(), .by = age)
}
cat("--- linear trend in cumulative survival, points per year\n")
cat("all pairs except 2023/24:\n"); print(fit_trend(at, "2023/24"))
cat("excluding 2023/24 and 2024/25:\n"); print(fit_trend(at, c("2023/24", "2024/25")))
cat("2014/15-2019/20 only:\n"); print(fit_trend(at, c("2020/21", "2021/22", "2022/23", "2023/24", "2024/25")))
# 2023/24 and 2024/25 combined into one two-year step, annualised (geometric mean of the two ratios)
comb <- nat |> filter(year_pair %in% c(20232024, 20242025)) |>
  summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(year_pair, Age1)) |> mutate(s = CY2 / CY1) |>
  summarise(s = sqrt(prod(s)), .by = Age1) |> arrange(Age1) |> mutate(cum = cumprod(s), age = Age1 + 1)
cat("--- 2023/24 and 2024/25 combined (annualised two-year), cumulative at ages 5, 10, 15:\n")
print(comb |> filter(age %in% c(5, 10, 15)) |> mutate(cum = round(100 * cum, 2)) |> select(age, cum))

# z-score of each pair at each age band vs the other pairs (leave-one-out), all LDV annual loss
cat("--- annual survival by age band and pair; z-score vs the other 2014/15-2021/22 pairs\n")
band_s <- nat |> mutate(band = cut(Age1, c(1, 5, 8, 14, 21, 30), labels = c("2-5", "6-8", "9-14", "15-21", "22-30"))) |>
  filter(!is.na(band)) |> summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(year_pair, band)) |> mutate(s = CY2 / CY1, pair = lab(year_pair))
ref <- c("2014/15", "2015/16", "2016/17", "2017/18", "2018/19", "2019/20", "2020/21", "2021/22")
z <- band_s |> group_by(band) |>
  mutate(z = map_dbl(pair, \(p) { r <- s[pair %in% ref & pair != p]; (s[pair == p] - mean(r)) / sd(r) })) |> ungroup()
z |> mutate(z = round(z, 1)) |> select(pair, band, z) |> pivot_wider(names_from = band, values_from = z) |> print(n = 20)
write_csv(z, file.path(out, "annual_survival_zscores_by_band.csv"))
