# Audit of the 2023/24 year-pair: is the low loss a pipeline error or in the raw Experian files?
# Run from the repo root: Rscript "analysis/yearpair_review/audit_2023_2024.R"
suppressPackageStartupMessages(library(tidyverse))
out <- "analysis/yearpair_review"

panel <- read_csv("analysis/viod/mm_panel/national_mm_panel.csv",
                  col_types = cols(snapshot = "c", snap_time = "d", model_year = "i", vehicles = "d",
                                   .default = "c")) |>
  filter(!is.na(model_year), model_year >= 1960)
raw_my <- panel |> summarise(raw = sum(vehicles), .by = c(snapshot, snap_time, model_year))

interim <- read_csv("docs/figures/cohort/cache_national_cohort_counts_raw.csv",
                    col_types = cols(year = "i", dup_row = "l", vehicle_model_year = "i", stock = "d",
                                     .default = "c")) |>
  filter(!is.na(vehicle_model_year), vehicle_model_year >= 1960)
int_my <- interim |>
  summarise(interim_all = sum(stock), interim_dedup = sum(stock[!dup_row]),
            interim_classed = sum(stock[!dup_row & !is.na(yip_tempo_class)]),
            .by = c(year, vehicle_model_year)) |>
  rename(model_year = vehicle_model_year)

# ---- A. which raw snapshot does each interim file match? -------------------------------------
snaps <- raw_my |> distinct(snapshot, snap_time) |> arrange(snap_time)
match_tbl <- crossing(year = 2021:2025, snapshot = snaps$snapshot) |>
  left_join(int_my, by = join_by(year), relationship = "many-to-many") |>
  left_join(raw_my, by = join_by(snapshot, model_year)) |>
  summarise(interim_dedup = sum(interim_dedup), raw = sum(raw, na.rm = TRUE),
            mean_abs_pct_by_my = mean(abs(interim_dedup / raw - 1)[model_year >= 1990 & !is.na(raw)]),
            .by = c(year, snapshot)) |>
  mutate(total_ratio = interim_dedup / raw) |>
  slice_min(mean_abs_pct_by_my, n = 2, by = year)
cat("--- A. best-matching raw snapshot per interim file (model years 1990+)\n")
print(match_tbl, n = 20)

# ---- B. annualised loss by age band and interval, raw panel ------------------------------------
iv <- snaps |> mutate(next_snap = lead(snapshot), next_time = lead(snap_time)) |> filter(!is.na(next_snap))
loss <- iv |>
  left_join(raw_my |> select(snapshot, model_year, n0 = raw), by = join_by(snapshot), relationship = "many-to-many") |>
  left_join(raw_my |> select(next_snap = snapshot, model_year, n1 = raw), by = join_by(next_snap, model_year)) |>
  mutate(age = floor(snap_time - 1 - model_year),
         band = cut(age, c(1, 5, 8, 14, 21, 30), right = TRUE,
                    labels = c("2-5", "6-8", "9-14", "15-21", "22-30"))) |>
  filter(!is.na(band), !is.na(n1)) |>
  summarise(n0 = sum(n0), n1 = sum(n1), .by = c(snapshot, next_snap, snap_time, next_time, band)) |>
  mutate(dt = next_time - snap_time,
         annual_loss = 1 - (n1 / n0)^(1 / dt),
         interval = paste0(snapshot, " to ", next_snap))
loss_wide <- loss |> select(interval, dt, band, annual_loss) |>
  mutate(annual_loss = round(100 * annual_loss, 2)) |>
  pivot_wider(names_from = band, values_from = annual_loss)
cat("--- B. annualised loss (% per year) by age band, raw panel\n")
print(loss_wide, n = 30)
write_csv(loss_wide, file.path(out, "raw_panel_annualised_loss_by_interval.csv"))

# ---- C. same from interim files (class-free, doubled counties removed) -------------------------
int_loss <- int_my |>
  inner_join(int_my |> transmute(year = year - 1L, model_year, n1 = interim_dedup), by = join_by(year, model_year)) |>
  mutate(age = year - model_year,
         band = cut(age, c(1, 5, 8, 14, 21, 30), right = TRUE,
                    labels = c("2-5", "6-8", "9-14", "15-21", "22-30"))) |>
  filter(!is.na(band)) |>
  summarise(n0 = sum(interim_dedup), n1 = sum(n1), .by = c(year, band)) |>
  mutate(loss = round(100 * (1 - n1 / n0), 2), pair = paste0(year, "/", (year + 1) %% 100)) |>
  select(pair, band, loss) |> pivot_wider(names_from = band, values_from = loss)
cat("--- C. annual loss (% per year) by age band, interim files, all vehicles incl. no-class, doubled counties removed\n")
print(int_loss, n = 20)
write_csv(int_loss, file.path(out, "interim_annual_loss_by_pair.csv"))

# ---- D. cohort paths: old model years across snapshots (raw panel) -----------------------------
paths <- raw_my |>
  mutate(group = case_when(model_year %in% 2000:2004 ~ "MY 2000-2004", model_year %in% 2005:2009 ~ "MY 2005-2009",
                           model_year %in% 2010:2014 ~ "MY 2010-2014", model_year %in% 2015:2019 ~ "MY 2015-2019")) |>
  filter(!is.na(group)) |>
  summarise(n = sum(raw), .by = c(group, snapshot, snap_time)) |>
  arrange(group, snap_time)
write_csv(paths, file.path(out, "raw_panel_cohort_group_counts.csv"))

# expected 2025Q4 count if 2023Q4 -> 2025Q4 had followed the 2017-2022 average annual loss at the same ages
norm <- loss |> filter(snap_time >= 2018, next_time <= 2023) |> summarise(norm_loss = mean(annual_loss), .by = band)
two_year <- loss |> filter(snapshot %in% c("2023Q4", "2024Q2", "2024Q4")) |>
  summarise(surv_2023_2025 = prod(n1 / n0), .by = band) |>
  left_join(norm, by = join_by(band)) |>
  mutate(expected = (1 - norm_loss)^2, excess_survivors_pct = round(100 * (surv_2023_2025 / expected - 1), 2))
cat("--- D. two-year survival 2023Q4 to 2025Q4 vs two normal years (2017/18-2021/22 average loss)\n")
print(two_year)

p <- loss |>
  mutate(mid = (snap_time + next_time) / 2 - 1, flagged = interval %in% c("2023Q4 to 2024Q2", "2024Q2 to 2024Q4")) |>
  ggplot(aes(mid, annual_loss)) +
  geom_segment(aes(x = snap_time - 1, xend = next_time - 1, yend = annual_loss, colour = flagged), linewidth = 1.6) +
  facet_wrap(~paste("Ages", band), nrow = 1, scales = "free_y") +
  scale_colour_manual(values = c(`FALSE` = "grey35", `TRUE` = "#D55E00"), guide = "none") +
  scale_y_continuous(labels = scales::label_percent(accuracy = 1), limits = c(0, NA)) +
  scale_x_continuous(breaks = seq(2014, 2026, 4)) +
  labs(title = "Annualised loss rate between consecutive raw Experian snapshots, national, all light-duty vehicles",
       subtitle = "Each bar spans the dates of the two snapshots; orange = the two halves of calendar 2024",
       x = "Snapshot date (year-end = .0)", y = "Loss per year") +
  theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank(), plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(out, "fig_raw_loss_by_interval.png"), p, width = 13, height = 3.9, dpi = 170)
