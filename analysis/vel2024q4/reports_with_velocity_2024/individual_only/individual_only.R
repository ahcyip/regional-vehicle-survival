# Individual-only vs all-owner state survival: which states' curves move towards the
# national curve once organization / fleet registrations are left out?
#
# Run from the repo root: Rscript "est net flows/individual_only/individual_only.R"
# Inputs: data/pipeline_state_survival_fleetsep_14to25.csv (owner type split) and
#         data/pipeline_state_survival_14to25.csv (all owners, for the adding-up check).
# Each state curve is compared with the national curve of the SAME owner set, because
# fleet-to-individual transfers lift individual-only survival above 1 at young ages everywhere.

suppressPackageStartupMessages({
  library(tidyverse)
  library(geofacet)
})

out_dir <- "est net flows/individual_only"
owner_labels <- c(all = "All owners", indiv = "Individual only", org = "Organization / fleet")
owner_cols <- c(`All owners` = "#D55E00", `Individual only` = "#0072B2", `Organization / fleet` = "#7F7F7F")
yp_label <- function(yp) paste0(str_sub(yp, 1, 4), "/", str_sub(yp, 7, 8))

# ---- load ------------------------------------------------------------------------------------
raw <- read_csv("data/pipeline_state_survival_fleetsep_14to25.csv", show_col_types = FALSE) |>
  filter(!is.na(VehicleClass), !is.na(Age1), Age1 >= 1) |>
  mutate(state_name = str_replace(state_name, "District Of Columbia", "District of Columbia"),
         owner = case_match(regtype, "indivnonflt" ~ "indiv", "orgorflt" ~ "org", .default = "unknown"),
         CY1 = replace_na(CY1, 0), CY2 = replace_na(CY2, 0))

all_file <- read_csv("data/pipeline_state_survival_14to25.csv", show_col_types = FALSE) |>
  filter(!is.na(VehicleClass), !is.na(Age1), Age1 >= 1) |>
  mutate(state_name = str_replace(state_name, "District Of Columbia", "District of Columbia"))

# ---- check 1: owner types add up to all owners ------------------------------------------------
# (rows with no owner type in the CSV are empty placeholders with no age and no vehicles,
# so "unknown" is zero unless a future file adds a third owner type)
adding_up <- raw |>
  mutate(owner = factor(owner, levels = c("indiv", "org", "unknown"))) |>
  summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(year_pair, owner)) |>
  complete(year_pair, owner, fill = list(CY1 = 0, CY2 = 0)) |>
  pivot_wider(names_from = owner, values_from = c(CY1, CY2), values_fill = 0) |>
  left_join(all_file |> summarise(CY1_allfile = sum(CY1, na.rm = TRUE), CY2_allfile = sum(CY2, na.rm = TRUE),
                                  .by = year_pair), by = join_by(year_pair)) |>
  mutate(CY1_gap = CY1_allfile - CY1_indiv - CY1_org - CY1_unknown,
         CY2_gap = CY2_allfile - CY2_indiv - CY2_org - CY2_unknown,
         unknown_share_CY1 = CY1_unknown / CY1_allfile,
         unknown_share_CY2 = CY2_unknown / CY2_allfile)
write_csv(adding_up, file.path(out_dir, "check_owner_types_add_up.csv"))

# ---- strata: owner set x class (LDV = three classes pooled) -----------------------------------
by_owner <- bind_rows(
  raw |> filter(owner %in% c("indiv", "org")) |> select(year_pair, owner, state_name, VehicleClass, Age1, CY1, CY2),
  raw |> mutate(owner = "all") |> summarise(CY1 = sum(CY1), CY2 = sum(CY2),
                                           .by = c(year_pair, owner, state_name, VehicleClass, Age1))
)
cells <- bind_rows(
  by_owner,
  by_owner |> summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(year_pair, owner, state_name, Age1)) |>
    mutate(VehicleClass = "LDV")
) |>
  mutate(year = as.integer(str_sub(year_pair, 1, 4)))

nat <- cells |>
  summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(year_pair, year, owner, VehicleClass, Age1)) |>
  mutate(s_nat = if_else(CY1 > 0, CY2 / CY1, NA_real_))

# ---- check 2: is owner-type coding stable across files? ---------------------------------------
# individual share of stock by snapshot year in fixed age bands (CY1 of each pair = that year's file;
# the last file's stock comes from CY2 of the last pair, at age + 1)
stock_by_file <- bind_rows(
  raw |> transmute(file_year = as.integer(str_sub(year_pair, 1, 4)), owner, age = Age1, n = CY1),
  raw |> filter(year_pair == max(year_pair)) |>
    transmute(file_year = as.integer(str_sub(year_pair, 5, 8)), owner, age = Age1 + 1, n = CY2)
) |>
  mutate(band = cut(age, c(0, 2, 5, 10, 20, 60), labels = c("1-2", "3-5", "6-10", "11-20", "21+"))) |>
  summarise(n = sum(n), .by = c(file_year, band, owner)) |>
  mutate(share = n / sum(n), .by = c(file_year, band)) |>
  filter(owner == "indiv") |>
  arrange(band, file_year) |>
  mutate(change_pts = 100 * (share - lag(share)), .by = band)
write_csv(stock_by_file, file.path(out_dir, "check_individual_share_by_file.csv"))

# ---- net import rate, the pipeline's way (national-cumprod weights, ages 2-8) -----------------
rate_cells <- cells |>
  filter(owner != "org", Age1 >= 2, Age1 <= 8) |>
  left_join(nat |> select(year_pair, owner, VehicleClass, Age1, s_nat),
            by = join_by(year_pair, owner, VehicleClass, Age1)) |>
  arrange(owner, VehicleClass, state_name, year_pair, Age1) |>
  mutate(w = cumprod(s_nat), .by = c(owner, VehicleClass, state_name, year_pair)) |>
  mutate(s_state = if_else(CY1 > 0, CY2 / CY1, NA_real_))

rates_year <- rate_cells |>
  summarise(rate = if (anyNA(s_state) || any(abs(s_state) >= 2)) NA_real_ else sum((s_state - s_nat) * w) / sum(w),
            stock = sum(CY1),
            count_agemix = sum(CY2 - s_nat * CY1),
            .by = c(owner, VehicleClass, state_name, year_pair, year)) |>
  # production rule: Tennessee's outlier 2014/15 is left out of averages
  mutate(use = !(state_name == "Tennessee" & year == 2014) & !is.na(rate))
write_csv(rates_year, file.path(out_dir, "net_import_rate_by_year_owner.csv"))

windows <- list(all_pairs = 2014:2024, yrs1519 = 2015:2019)
rate_summary <- imap(windows, \(yrs, nm) {
  rates_year |>
    filter(use, year %in% yrs) |>
    summarise(rate_mean = mean(rate), rate_sd = sd(rate), count_mean = mean(count_agemix),
              same_sign_share = mean(sign(rate) == sign(mean(rate))), n_pairs = n(),
              .by = c(owner, VehicleClass, state_name)) |>
    mutate(window = nm)
}) |> list_rbind()

# ---- shape deviation: pooled annual survival vs national, ages 2-15 ---------------------------
pooled <- cells |>
  filter(owner != "org") |>
  summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(owner, VehicleClass, state_name, Age1)) |>
  mutate(s_state = CY2 / CY1) |>
  left_join(nat |> filter(owner != "org") |>
              summarise(s_nat = sum(CY2) / sum(CY1), .by = c(owner, VehicleClass, Age1)),
            by = join_by(owner, VehicleClass, Age1))

shape_dev <- pooled |>
  filter(Age1 >= 2, Age1 <= 15) |>
  summarise(rms_log_ratio = sqrt(mean(log(s_state / s_nat)^2)),
            rms_log_ratio_2to8 = sqrt(mean(log(s_state[Age1 <= 8] / s_nat[Age1 <= 8])^2)),
            .by = c(owner, VehicleClass, state_name))

# organization share of young stock
org_share <- cells |>
  filter(Age1 >= 1, Age1 <= 5, owner %in% c("org", "all")) |>
  summarise(n = sum(CY1), .by = c(owner, VehicleClass, state_name)) |>
  pivot_wider(names_from = owner, values_from = n) |>
  transmute(VehicleClass, state_name, org_share_age1to5 = org / all)

# ---- state table ------------------------------------------------------------------------------
state_table <- rate_summary |>
  left_join(shape_dev, by = join_by(owner, VehicleClass, state_name)) |>
  pivot_wider(names_from = owner,
              values_from = c(rate_mean, rate_sd, count_mean, same_sign_share, n_pairs, rms_log_ratio, rms_log_ratio_2to8)) |>
  left_join(org_share, by = join_by(VehicleClass, state_name)) |>
  mutate(abs_rate_change = abs(rate_mean_indiv) - abs(rate_mean_all),
         rate_shift = rate_mean_indiv - rate_mean_all,
         sd_change = rate_sd_indiv - rate_sd_all,
         rms_change = rms_log_ratio_indiv - rms_log_ratio_all,
         sign_flip = sign(rate_mean_indiv) != sign(rate_mean_all)) |>
  arrange(window, VehicleClass, abs_rate_change)
write_csv(state_table, file.path(out_dir, "state_table_all_vs_individual.csv"))

# rank correlations between the two owner sets
rank_cor <- state_table |>
  summarise(spearman_rate = cor(rate_mean_all, rate_mean_indiv, method = "spearman"),
            pearson_rate = cor(rate_mean_all, rate_mean_indiv),
            spearman_count = cor(count_mean_all, count_mean_indiv, method = "spearman"),
            n_sign_flips = sum(sign_flip),
            gross_flow_all = sum(abs(count_mean_all)) / 2,
            gross_flow_indiv = sum(abs(count_mean_indiv)) / 2,
            mean_abs_rate_all = mean(abs(rate_mean_all)),
            mean_abs_rate_indiv = mean(abs(rate_mean_indiv)),
            mean_sd_all = mean(rate_sd_all), mean_sd_indiv = mean(rate_sd_indiv),
            .by = c(window, VehicleClass))
write_csv(rank_cor, file.path(out_dir, "rank_correlation_all_vs_individual.csv"))

# ---- cumulative curves (relative to age 1), pooled over year-pairs ----------------------------
cum_curves <- bind_rows(
  pooled |> transmute(owner, VehicleClass, state_name, Age1, s = s_state),
  pooled |> distinct(owner, VehicleClass, Age1, s = s_nat) |> mutate(state_name = "USA")
) |>
  filter(Age1 <= 30) |>
  arrange(owner, VehicleClass, state_name, Age1) |>
  mutate(cum = cumprod(s), .by = c(owner, VehicleClass, state_name)) |>
  mutate(owner_label = owner_labels[owner])
write_csv(cum_curves, file.path(out_dir, "cumulative_curves_pooled.csv"))

# per year-pair annual and cumulative curves, for the record
curves_year <- cells |>
  filter(owner != "org", Age1 <= 30) |>
  mutate(s = if_else(CY1 > 0, CY2 / CY1, NA_real_)) |>
  arrange(owner, VehicleClass, state_name, year_pair, Age1) |>
  mutate(cum = cumprod(s), .by = c(owner, VehicleClass, state_name, year_pair)) |>
  select(year_pair, owner, VehicleClass, state_name, Age1, CY1, CY2, s, cum)
write_csv(curves_year, file.path(out_dir, "curves_by_yearpair_owner.csv"))

# ---- figure (a): state grid, LDV --------------------------------------------------------------
grid_data <- cum_curves |> filter(VehicleClass == "LDV", state_name != "USA")
grid_nat <- cum_curves |> filter(VehicleClass == "LDV", state_name == "USA") |> select(-state_name)

fig_a <- ggplot(grid_data, aes(Age1, cum, colour = owner_label)) +
  geom_hline(yintercept = 1, colour = "grey85", linewidth = 0.3) +
  geom_line(data = grid_nat, linetype = "22", linewidth = 0.45) +
  geom_line(linewidth = 0.7) +
  scale_colour_manual(values = owner_cols, name = NULL) +
  scale_x_continuous(breaks = c(0, 10, 20, 30)) +
  coord_cartesian(ylim = c(0, 1.5)) +
  facet_geo(~state_name, grid = "us_state_grid1", label = "code") +
  labs(title = "Cumulative net survival by state: all owners vs individual-registered vehicles only",
       subtitle = "All light-duty vehicles, pooled over 2014/15-2024/25, relative to age 1. Solid = state; dashed = national curve of the same owner set.",
       x = "Vehicle age (years)", y = "Cumulative net survival (relative to age 1)") +
  theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        strip.text = element_text(size = 8, margin = margin(1, 0, 1, 0)),
        axis.text = element_text(size = 6),
        plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(out_dir, "fig_a_state_grid_cumulative_all_vs_individual.png"), fig_a, width = 13, height = 8.5, dpi = 170)

# same grid as a ratio to the national curve: 1 = the state looks like the country
ratio_data <- grid_data |>
  left_join(grid_nat |> select(owner, Age1, cum_nat = cum), by = join_by(owner, Age1)) |>
  mutate(ratio = cum / cum_nat)
fig_a2 <- ggplot(ratio_data |> filter(Age1 <= 15), aes(Age1, ratio, colour = owner_label)) +
  geom_hline(yintercept = 1, colour = "grey60", linewidth = 0.3) +
  geom_line(linewidth = 0.7) +
  scale_colour_manual(values = owner_cols, name = NULL) +
  scale_x_continuous(breaks = c(0, 5, 10, 15)) +
  coord_cartesian(ylim = c(0.5, 1.6)) +
  facet_geo(~state_name, grid = "us_state_grid1", label = "code") +
  labs(title = "State cumulative survival relative to the national curve of the same owner set, ages 1-15",
       subtitle = "All light-duty vehicles, pooled over 2014/15-2024/25. A flat line at 1 means the state loses vehicles at the national rate.",
       x = "Vehicle age (years)", y = "State / national cumulative survival") +
  theme_minimal(base_size = 10) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        strip.text = element_text(size = 8, margin = margin(1, 0, 1, 0)),
        axis.text = element_text(size = 6),
        plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(out_dir, "fig_a2_state_grid_ratio_to_national.png"), fig_a2, width = 13, height = 8.5, dpi = 170)

# ---- figure (b): net import rate, all owners vs individual only -------------------------------
dumbbell <- state_table |>
  filter(window == "all_pairs", VehicleClass == "LDV") |>
  mutate(state_name = fct_reorder(state_name, rate_shift))
fig_b <- ggplot(dumbbell) +
  geom_vline(xintercept = 0, colour = "grey50", linewidth = 0.3) +
  geom_segment(aes(x = rate_mean_all, xend = rate_mean_indiv, y = state_name, yend = state_name),
               colour = "grey55", linewidth = 0.6,
               arrow = arrow(length = unit(0.07, "inches"), type = "closed")) +
  geom_point(aes(rate_mean_all, state_name, colour = "All owners"), size = 2.2) +
  geom_point(aes(rate_mean_indiv, state_name, colour = "Individual only"), size = 2.2) +
  scale_colour_manual(values = owner_cols, name = NULL) +
  scale_x_continuous(labels = scales::label_percent(accuracy = 1)) +
  labs(title = "Net import rate at ages 2-8: all owners vs individual-registered vehicles only",
       subtitle = "All light-duty vehicles, average of 11 year-pairs (Tennessee 2014/15 left out). States ordered by the shift.",
       x = "Net import rate (share of own age 2-8 stock per year)", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_line(linewidth = 0.2),
        legend.position = "bottom", plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(out_dir, "fig_b_net_import_rate_all_vs_individual.png"), fig_b, width = 8.5, height = 10, dpi = 170)

# volatility version: SD of the yearly rate
vol <- state_table |>
  filter(window == "all_pairs", VehicleClass == "LDV") |>
  mutate(state_name = fct_reorder(state_name, sd_change))
fig_b2 <- ggplot(vol) +
  geom_segment(aes(x = rate_sd_all, xend = rate_sd_indiv, y = state_name, yend = state_name),
               colour = "grey55", linewidth = 0.6) +
  geom_point(aes(rate_sd_all, state_name, colour = "All owners"), size = 2.2) +
  geom_point(aes(rate_sd_indiv, state_name, colour = "Individual only"), size = 2.2) +
  scale_colour_manual(values = owner_cols, name = NULL) +
  scale_x_continuous(labels = scales::label_percent(accuracy = 0.1)) +
  labs(title = "Year-to-year spread of the net import rate: all owners vs individual only",
       subtitle = "Standard deviation across 11 year-pairs, all light-duty vehicles, ages 2-8. States ordered by the change.",
       x = "Standard deviation of the yearly net import rate", y = NULL) +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(out_dir, "fig_b2_rate_volatility_all_vs_individual.png"), fig_b2, width = 8.5, height = 10, dpi = 170)

# ---- figure (c): close-up of the most affected states -----------------------------------------
most_affected <- state_table |>
  filter(window == "all_pairs", VehicleClass == "LDV") |>
  slice_max(abs(rate_shift), n = 6) |>
  pull(state_name)
closeup_states <- union(c("Oklahoma", "Delaware"), most_affected)[1:6]

closeup <- pooled |>
  filter(VehicleClass == "LDV", state_name %in% closeup_states, Age1 <= 20) |>
  mutate(owner_label = owner_labels[owner], state_name = factor(state_name, levels = closeup_states))
fig_c <- ggplot(closeup, aes(Age1, colour = owner_label)) +
  geom_hline(yintercept = 1, colour = "grey80", linewidth = 0.3) +
  geom_line(aes(y = s_nat), linetype = "22", linewidth = 0.5) +
  geom_line(aes(y = s_state), linewidth = 0.9) +
  scale_colour_manual(values = owner_cols, name = NULL) +
  facet_wrap(~state_name, nrow = 2) +
  coord_cartesian(ylim = c(0.7, 1.15)) +
  labs(title = "Annual net survival by age in the most affected states",
       subtitle = "All light-duty vehicles, pooled over 2014/15-2024/25. Solid = state; dashed = national curve of the same owner set.",
       x = "Vehicle age (years)", y = "Annual net survival rate") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(out_dir, "fig_c_closeup_annual_survival.png"), fig_c, width = 11, height = 6.5, dpi = 170)

closeup_rates <- rates_year |>
  filter(VehicleClass == "LDV", state_name %in% closeup_states) |>
  mutate(owner_label = owner_labels[owner], state_name = factor(state_name, levels = closeup_states),
         yp = yp_label(as.character(year_pair)))
fig_c2 <- ggplot(closeup_rates, aes(year, rate, colour = owner_label)) +
  geom_hline(yintercept = 0, colour = "grey50", linewidth = 0.3) +
  geom_line(linewidth = 0.8) + geom_point(size = 1.5) +
  scale_colour_manual(values = owner_cols, name = NULL) +
  scale_x_continuous(breaks = c(2014, 2019, 2024), labels = c("14/15", "19/20", "24/25")) +
  scale_y_continuous(labels = scales::label_percent(accuracy = 1)) +
  facet_wrap(~state_name, nrow = 2, scales = "free_y") +
  labs(title = "Net import rate by year-pair in the most affected states",
       subtitle = "All light-duty vehicles, ages 2-8, national-survival weights, each owner set against its own national curve.",
       x = "Year-pair", y = "Net import rate") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.minor = element_blank(), legend.position = "bottom",
        plot.background = element_rect(fill = "white", colour = NA))
ggsave(file.path(out_dir, "fig_c2_closeup_rate_by_year.png"), fig_c2, width = 11, height = 6.5, dpi = 170)

# ---- national individual-only survival at young ages (the transfer effect) --------------------
nat_young <- nat |>
  filter(VehicleClass == "LDV", Age1 <= 8, owner != "org") |>
  select(year_pair, owner, Age1, s_nat) |>
  pivot_wider(names_from = owner, values_from = s_nat)
write_csv(nat_young, file.path(out_dir, "national_survival_young_ages_by_owner.csv"))

# ---- console summary --------------------------------------------------------------------------
options(width = 220, pillar.sigfig = 3)
cat("\n== adding up (gap should be 0; unknown share)\n")
print(adding_up |> select(year_pair, CY1_gap, CY2_gap, CY1_unknown, CY2_unknown, unknown_share_CY1, unknown_share_CY2))
cat("\n== individual share of stock by file and age band (percent) and change in points\n")
print(stock_by_file |> mutate(share = round(100 * share, 2), change_pts = round(change_pts, 2)) |>
        select(band, file_year, share, change_pts) |> pivot_wider(names_from = band, values_from = c(share, change_pts)), n = 20)
cat("\n== rank correlation and totals\n")
print(rank_cor)
cat("\n== LDV, all pairs: 15 largest shifts in net import rate (percent)\n")
show <- state_table |> filter(window == "all_pairs", VehicleClass == "LDV") |>
  transmute(state_name, org_share = round(100 * org_share_age1to5, 1),
            rate_all = round(100 * rate_mean_all, 2), rate_indiv = round(100 * rate_mean_indiv, 2),
            shift = round(100 * rate_shift, 2), sd_all = round(100 * rate_sd_all, 2), sd_indiv = round(100 * rate_sd_indiv, 2),
            rms_all = round(100 * rms_log_ratio_all, 2), rms_indiv = round(100 * rms_log_ratio_indiv, 2),
            count_all = round(count_mean_all, -2), count_indiv = round(count_mean_indiv, -2), sign_flip)
print(show |> arrange(desc(abs(shift))), n = 51)
cat("\n== national LDV survival ages 1-4 by owner set, mean over year-pairs\n")
print(nat_young |> summarise(all = mean(all), indiv = mean(indiv), .by = Age1))
