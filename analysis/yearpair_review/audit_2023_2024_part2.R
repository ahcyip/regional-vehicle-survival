# 2023/24 audit, part 2: file match, totals, newest-model-year completeness, shape of the anomaly by age,
# and how uniform it is across states, classes and owner types.
# Run from the repo root: Rscript "analysis/yearpair_review/audit_2023_2024_part2.R"
suppressPackageStartupMessages(library(tidyverse))
out <- "analysis/yearpair_review"

panel <- read_csv("analysis/viod/mm_panel/national_mm_panel.csv",
                  col_types = cols(snapshot = "c", snap_time = "d", model_year = "i", vehicles = "d",
                                   .default = "c"))
raw_my <- panel |> filter(!is.na(model_year)) |> summarise(raw = sum(vehicles), .by = c(snapshot, snap_time, model_year))
interim <- read_csv("docs/figures/cohort/cache_national_cohort_counts_raw.csv",
                    col_types = cols(year = "i", dup_row = "l", vehicle_model_year = "i", stock = "d",
                                     .default = "c"))
int_my <- interim |> filter(!is.na(vehicle_model_year)) |>
  summarise(interim = sum(stock[!dup_row]), .by = c(year, vehicle_model_year)) |>
  rename(model_year = vehicle_model_year)

cat("--- A. interim file vs raw snapshot of the same year-end: totals and model-year agreement (MY 1990+)\n")
int_my |> mutate(snapshot = paste0(year, "Q4")) |>
  inner_join(raw_my, by = join_by(snapshot, model_year)) |>
  summarise(interim = sum(interim), raw = sum(raw),
            max_abs_pct_by_my = max(abs(interim / raw - 1)[model_year >= 1990]) * 100, .by = year) |>
  mutate(total_diff_pct = round(100 * (interim / raw - 1), 3), max_abs_pct_by_my = round(max_abs_pct_by_my, 3)) |>
  print(n = 20)

cat("--- B. total vehicles by raw snapshot, change, and newest-model-year completeness\n")
tot <- panel |> summarise(total = sum(vehicles), .by = c(snapshot, snap_time)) |> arrange(snap_time) |>
  mutate(change_annualised_pct = round(100 * ((total / lag(total))^(1 / (snap_time - lag(snap_time))) - 1), 2))
yr_end <- raw_my |> filter(str_ends(snapshot, "Q4")) |> mutate(y = as.integer(str_sub(snapshot, 1, 4)))
newest <- yr_end |> filter(model_year == y) |> select(y, n_first = raw) |>
  left_join(yr_end |> transmute(y = y - 1L, model_year, n_next = raw) |> filter(model_year == y), by = join_by(y)) |>
  mutate(share_seen_in_first_file = round(n_first / n_next, 3))
# entrants = vehicles of model years y-1 and newer added between year-ends; exits = older model years lost
flows <- yr_end |> inner_join(yr_end |> transmute(y = y - 1L, model_year, n1 = raw), by = join_by(y, model_year)) |>
  summarise(lost_older = sum((raw - n1)[model_year <= y - 1]), .by = y) |>
  left_join(yr_end |> summarise(tot = sum(raw), .by = y), by = join_by(y)) |>
  left_join(yr_end |> transmute(y = y - 1L, tot_next = raw) |> summarise(tot_next = sum(tot_next), .by = y), by = join_by(y)) |>
  mutate(pair = paste0(y, "/", (y + 1) %% 100), net_change = tot_next - tot, entrants = net_change + lost_older,
         across(c(lost_older, net_change, entrants), \(x) round(x / 1e6, 2)), exit_rate_pct = round(100 * lost_older * 1e6 / tot, 2))
print(tot, n = 20)
print(newest, n = 20)
cat("    year-end pairs: vehicles of older model years lost, net change, implied entrants (millions)\n")
print(flows |> select(pair, lost_older, entrants, net_change, exit_rate_pct), n = 20)
write_csv(flows |> select(pair, lost_older, entrants, net_change, exit_rate_pct), file.path(out, "national_exits_entrants_by_pair.csv"))

# ---- C. shape of the anomaly by single age (pipeline CSV, all LDV) -----------------------------
nat <- read_csv("data/pipeline_national_survival_14to25.csv", show_col_types = FALSE) |>
  filter(!is.na(VehicleClass), !is.na(Age1), Age1 >= 1, Age1 <= 30)
haz <- nat |> summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(year_pair, Age1)) |> mutate(loss = 1 - CY2 / CY1)
ref_pairs <- c(20172018, 20182019, 20192020, 20202021, 20212022)
ref <- haz |> filter(year_pair %in% ref_pairs) |> summarise(ref_loss = mean(loss), .by = Age1)
ratio <- haz |> left_join(ref, by = join_by(Age1)) |> mutate(ratio = loss / ref_loss, pair = paste0(str_sub(year_pair, 1, 4), "/", str_sub(year_pair, 7, 8)))
cat("--- C. loss rate relative to the 2017/18-2021/22 mean at the same age (all LDV)\n")
ratio |> mutate(band = cut(Age1, c(1, 5, 8, 14, 21, 30), labels = c("2-5", "6-8", "9-14", "15-21", "22-30"))) |> filter(!is.na(band)) |>
  summarise(ratio = round(mean(ratio), 2), .by = c(pair, band)) |> pivot_wider(names_from = band, values_from = ratio) |> print(n = 20)
p <- ratio |> filter(Age1 >= 2) |>
  mutate(kind = case_when(pair == "2023/24" ~ "2023/24", pair == "2022/23" ~ "2022/23", pair == "2024/25" ~ "2024/25",
                          pair %in% c("2020/21", "2021/22") ~ "2020/21, 2021/22", .default = "2014/15-2019/20")) |>
  ggplot(aes(Age1, ratio, group = pair, colour = kind, linewidth = kind)) + geom_hline(yintercept = 1, colour = "grey60") + geom_line() +
  scale_colour_manual(values = c(`2023/24` = "#D55E00", `2022/23` = "#E69F00", `2024/25` = "#0072B2", `2020/21, 2021/22` = "#009E73",
                                 `2014/15-2019/20` = "grey70"), name = NULL) +
  scale_linewidth_manual(values = c(`2023/24` = 1.4, `2022/23` = 1.1, `2024/25` = 1.1, `2020/21, 2021/22` = 0.9, `2014/15-2019/20` = 0.5), name = NULL) +
  coord_cartesian(ylim = c(0, 2.2)) +
  labs(title = "Annual loss rate by age, relative to the 2017/18-2021/22 mean at the same age",
       subtitle = "National, all light-duty vehicles, repaired data. A flat line below 1 means losses were cut by the same share at every age.",
       x = "Vehicle age", y = "Loss rate / reference loss rate") +
  theme_minimal(base_size = 11) + theme(panel.grid.minor = element_blank(), legend.position = "bottom", plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(out, "fig_loss_ratio_by_age.png"), p, width = 8.5, height = 4.8, dpi = 170)
write_csv(ratio |> select(pair, Age1, loss, ref_loss, ratio), file.path(out, "loss_ratio_by_age_and_pair.csv"))

# ---- D. by class and owner type ---------------------------------------------------------------
cat("--- D. loss ratio 2023/24 vs reference pairs, ages 9-21: by class, by owner type\n")
by_grp <- function(df, grp) {
  df |> filter(Age1 >= 9, Age1 <= 21) |>
    summarise(CY1 = sum(CY1, na.rm = TRUE), CY2 = sum(CY2, na.rm = TRUE), .by = c(year_pair, {{ grp }})) |>
    mutate(loss = 1 - CY2 / CY1) |>
    summarise(ref = mean(loss[year_pair %in% ref_pairs]), l2223 = loss[year_pair == 20222023], l2324 = loss[year_pair == 20232024],
              l2425 = loss[year_pair == 20242025], .by = {{ grp }}) |>
    mutate(across(c(ref, l2223, l2324, l2425), \(x) round(100 * x, 2)), ratio_2324 = round(l2324 / ref, 2))
}
print(by_grp(nat, VehicleClass))
natf <- read_csv("data/pipeline_national_survival_fleetsep_14to25.csv", show_col_types = FALSE) |> filter(!is.na(VehicleClass), !is.na(Age1))
print(by_grp(natf, regtype))

# ---- E. by state -----------------------------------------------------------------------------
st <- read_csv("data/pipeline_state_survival_14to25.csv", show_col_types = FALSE) |> filter(!is.na(VehicleClass), !is.na(Age1))
st_ratio <- st |> mutate(state_name = str_replace(state_name, "District Of Columbia", "District of Columbia")) |> by_grp(state_name) |> arrange(ratio_2324)
cat("--- E. states: loss at ages 9-21 (net of migration), 2023/24 vs reference; distribution and extremes\n")
print(summary(st_ratio$ratio_2324))
print(st_ratio |> slice_head(n = 8)); print(st_ratio |> slice_tail(n = 8))
write_csv(st_ratio, file.path(out, "state_loss_ratio_2023_24_ages9to21.csv"))
p2 <- st_ratio |> mutate(state_name = fct_reorder(state_name, ratio_2324)) |>
  ggplot(aes(ratio_2324, state_name)) + geom_vline(xintercept = 1, colour = "grey60") + geom_point(colour = "#D55E00") +
  labs(title = "2023/24 loss at ages 9-21 relative to each state's 2017/18-2021/22 mean", x = "Loss ratio (1 = normal)", y = NULL) +
  theme_minimal(base_size = 9) + theme(plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(out, "fig_state_loss_ratio_2023_24.png"), p2, width = 6, height = 7.5, dpi = 170)
