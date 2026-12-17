# 08_rank_and_figures.R
# Size of each anomaly (vehicles per year-pair) and the diagnostic figures.
suppressPackageStartupMessages({library(tidyverse); library(patchwork)})
setwd("C:/Users/ayip/Documents/GitHub/regional-vehicle-survival/analysis/state_annual_anomalies")
options(width = 200, pillar.width = 200)
st_my <- readRDS("cache_state_my.rds") |> filter(year != 2024.1)
sall <- readRDS("cache_state_allclass.rds") |> filter(year != 2024.1)
cells <- read_csv("screen_cells.csv", show_col_types = FALSE)   # pipeline state x pair x age, national = pipeline national

pair_rates <- function(d, by, years = 2014:2024) {
  map(years, function(y1) {
    d1 <- d |> filter(year == y1) |> summarise(CY1 = sum(stock), .by = all_of(c(by, "vehicle_model_year")))
    d2 <- d |> filter(year == y1 + 1) |> summarise(CY2 = sum(stock), .by = all_of(c(by, "vehicle_model_year")))
    full_join(d1, d2, by = c(by, "vehicle_model_year")) |> mutate(y1 = y1, Age1 = y1 - vehicle_model_year)
  }) |> list_rbind() |> mutate(across(c(CY1, CY2), \(x) replace_na(x, 0)))
}

# ---------------- sizes ----------------
size_ages <- function(stn, ages) cells |> filter(state_name == stn, Age1 %in% ages) |>
  summarise(veh = sum(CY1 * (s - s_nat)), pts = 100 * sum(CY1 * (s - s_nat)) / sum(CY1), CY1 = sum(CY1), .by = y1) |>
  summarise(veh_per_pair = mean(veh), pts_mean = mean(pts), pts_min = min(pts), pts_max = max(pts), CY1_per_pair = mean(CY1))
young <- tribble(~state_name, ~ages,
  "New York", 1:4, "New Jersey", 1:4, "Michigan", 0:2, "Florida", 1:3, "California", 1:3, "Massachusetts", 1:4,
  "Missouri", 1:3, "Maryland", 1:3, "Virginia", 2:3, "Georgia", 2:3, "Oklahoma", 1:3) |>
  mutate(ages = map(ages, \(a) a[a >= 1])) |>
  mutate(res = map2(state_name, ages, size_ages)) |> unnest(res) |> mutate(ages = map_chr(ages, \(a) paste(range(a), collapse = "-")))
cat("== young-age departures from national (all owners), mean over pairs ==\n"); print(young |> mutate(across(where(is.double), \(x) round(x, 1))))

ca_flat <- cells |> filter(state_name == "California") |>
  mutate(band = case_when(between(Age1, 15, 25) ~ "15-25", between(Age1, 26, 33) ~ "26-33")) |> filter(!is.na(band)) |>
  summarise(veh = sum(CY1 * (s - s_nat)), pts = 100 * sum(CY1 * (s - s_nat)) / sum(CY1), .by = c(y1, band)) |>
  summarise(veh_per_pair = mean(veh), pts_mean = mean(pts), pts_min = min(pts), pts_max = max(pts), .by = band)
cat("\n== California above national ==\n"); print(ca_flat)

# California model-year floor: expected MY<=1984 stock if CA held the same share of them as of MY1986-1990
fl <- sall |> filter(yip_tempo_class %in% c("Compact", "Midsize", "SUV", "Pickup"), year %in% c(2014, 2019, 2025)) |>
  mutate(b = case_when(vehicle_model_year <= 1984 ~ "le1984", between(vehicle_model_year, 1986, 1990) ~ "8690")) |> filter(!is.na(b)) |>
  summarise(CA = sum(stock[state_name == "California"]), nat = sum(stock), .by = c(year, b)) |>
  pivot_wider(names_from = b, values_from = c(CA, nat)) |>
  mutate(ca_share_8690 = CA_8690 / nat_8690, ca_share_le84 = CA_le1984 / nat_le1984,
         implied_missing_lo = (nat_le1984 - CA_le1984) * 0.11 / (1 - 0.11) - CA_le1984,   # if CA held its new-car share (~11%)
         implied_missing_hi = (nat_le1984 - CA_le1984) * ca_share_8690 / (1 - ca_share_8690) - CA_le1984)
cat("\n== California model-year floor ==\n"); print(fl)

# ---------------- figures ----------------
theme_set(theme_minimal(base_size = 10) + theme(panel.grid.minor = element_blank(), strip.text = element_text(face = "bold"),
                                                 plot.background = element_rect(fill = "white", colour = NA)))
pal_pairs <- scale_colour_viridis_d(option = "turbo", name = "Year-pair")
cells <- cells |> mutate(yp = factor(yp))

# Fig 1: fixed-age steps, rate relative to national, with rule age
rules <- tribble(~state_name, ~rule_age, ~lab,
  "Montana", 11, "permanent reg. from 11 yrs",
  "Mississippi", 25, "antique plate at 25 yrs",
  "Kansas", 35, "antique plate at 35 yrs",
  "North Dakota", 40, "antique at 40 yrs")
f1 <- cells |> filter(state_name %in% rules$state_name) |> left_join(rules, by = join_by(state_name)) |>
  filter(between(Age1, rule_age - 8, rule_age + 8)) |>
  mutate(state_name = factor(state_name, rules$state_name))
p1 <- ggplot(f1, aes(Age1, 100 * (s - s_nat), colour = yp, group = yp)) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_vline(data = rules |> mutate(state_name = factor(state_name, rules$state_name)), aes(xintercept = rule_age), linetype = 2) +
  geom_line(linewidth = 0.5) +
  geom_text(data = rules |> mutate(state_name = factor(state_name, rules$state_name)), aes(x = rule_age + 0.3, y = 9, label = lab),
            inherit.aes = FALSE, hjust = 0, size = 2.8) +
  facet_wrap(~state_name, scales = "free_x", nrow = 1) + pal_pairs +
  coord_cartesian(ylim = c(-30, 12)) +
  labs(x = "Age at the first year-end (Age1)", y = "State rate minus national rate (points)",
       title = "Fixed-age steps sit at the ages where these states stop requiring annual renewal",
       subtitle = "All owners and classes. Dashed line: statutory age of permanent or antique registration. Same dip in all 11 year-pairs.")
ggsave("fig1_fixed_age_steps.png", p1, width = 13, height = 4, dpi = 150)

# Fig 2: young-age departures, small multiples (all owners) + NY/NJ/MI age-2 rate by county (individual owners)
ys <- c("New York", "New Jersey", "Michigan", "Massachusetts", "Florida", "California", "Missouri", "Maryland")
f2 <- cells |> filter(state_name %in% ys, Age1 <= 10) |> mutate(state_name = factor(state_name, ys))
natl <- cells |> distinct(yp, Age1, s_nat) |> filter(Age1 <= 10) |> summarise(s_nat = mean(s_nat), .by = Age1)
p2a <- ggplot(f2, aes(Age1, 100 * s, colour = yp, group = yp)) +
  geom_hline(yintercept = 100, colour = "grey70") + geom_line(linewidth = 0.5) +
  geom_line(data = natl, aes(Age1, 100 * s_nat), inherit.aes = FALSE, linetype = 2, linewidth = 0.8) +
  facet_wrap(~state_name, nrow = 2) + pal_pairs + scale_x_continuous(breaks = c(1, 2, 3, 5, 10)) +
  labs(x = "Age1", y = "Annual net survival (%)", title = "Young-age steps: dips at the lease-return ages (NY, NJ, MI, MA, FL, CA) and fleet-hub steps (MO, MD)",
       subtitle = "Dashed: national mean over pairs. NY/NJ/MI dips are in individually registered vehicles; MO/MD steps come from organisation/fleet registrations at ages 0-1.")
cty <- readRDS("cache_county.rds") |> filter(year != 2024.1)
cc <- pair_rates(cty |> filter(state_name %in% c("New York", "New Jersey", "Michigan"), regtype == "indivnonflt"), c("state_name", "county_name")) |>
  filter(Age1 == 2) |> summarise(CY1 = sum(CY1), CY2 = sum(CY2), .by = c(state_name, county_name, y1)) |>
  summarise(s = sum(CY2) / sum(CY1), CY1 = sum(CY1) / 11, .by = c(state_name, county_name)) |>
  filter(CY1 >= 3000)
p2b <- ggplot(cc, aes(100 * s, reorder(county_name, s), size = CY1)) +
  geom_vline(xintercept = 101, linetype = 2) + geom_point(alpha = 0.6, colour = "#3b6ea8") +
  facet_wrap(~state_name, scales = "free_y", nrow = 1) + scale_size_area(max_size = 4, guide = "none") +
  labs(x = "Age-2 annual net survival, individual owners, pooled 2014/15-2024/25 (%) - dashed: national individual", y = NULL,
       title = "Where the age-2 dip is: NYC suburbs and Detroit metro, not upstate NY or western Michigan (counties >= 3,000 age-2 vehicles a year)") +
  theme(axis.text.y = element_text(size = 6))
ggsave("fig2_young_age_steps.png", p2a / p2b + plot_layout(heights = c(1.1, 1.4)), width = 13, height = 11, dpi = 150)

# Fig 3: Missouri sawtooth vs model-year parity
mo <- cells |> filter(state_name == "Missouri", between(Age1, 3, 26)) |>
  mutate(MY_parity = if_else(MY %% 2 == 0, "even model year", "odd model year"))
sel <- c("2016/17", "2017/18", "2019/20", "2020/21", "2023/24", "2024/25")
p3a <- ggplot(mo |> filter(yp %in% sel), aes(Age1, 100 * (s - s_nat))) +
  geom_hline(yintercept = 0, colour = "grey60") + geom_line(colour = "grey50") +
  geom_point(aes(colour = MY_parity), size = 2) + facet_wrap(~yp, nrow = 2) +
  scale_colour_manual(values = c("even model year" = "#d9534f", "odd model year" = "#2f6db5"), name = NULL) +
  labs(x = "Age1", y = "Missouri minus national (points)",
       title = "Missouri: high and low ages follow model-year parity; the parity that loses vehicles matches the calendar year of the second file",
       subtitle = "Two-year registration: even model years in even calendar years, odd in odd. Usually odd Age1 is low; 2019/20 and 2020/21 reverse; 2023/24 is about 4x the usual size.")
saw <- read_csv("sawtooth_parity_by_pair.csv", show_col_types = FALSE) |>
  filter(state_name %in% c("Missouri", "Oregon", "Alaska", "Indiana", "Illinois"))
p3b <- ggplot(saw, aes(y1 + 1, 100 * even_age_minus_odd, colour = state_name)) +
  geom_hline(yintercept = 0) + geom_line() + geom_point() +
  scale_x_continuous(breaks = 2015:2025, labels = paste0(2014:2024, "/", 15:25)) +
  labs(x = NULL, y = "Even-age minus odd-age\nsecond difference (points)", colour = NULL,
       title = "Sawtooth amplitude by year-pair (ages 3-30): fixed in age in most pairs; Missouri flips in 2019/20-2020/21")
ggsave("fig3_missouri_sawtooth.png", p3a / p3b + plot_layout(heights = c(2, 1)), width = 12, height = 9, dpi = 150)

# Fig 4: snapshot jumps (old model years), California floor, and young-age state shares
old <- st_my |> filter(vehicle_model_year <= 1990) |> summarise(stock = sum(stock), .by = c(year, state_name)) |>
  mutate(per10k = 1e4 * stock / sum(stock), .by = year) |>
  filter(state_name %in% c("Colorado", "West Virginia", "Idaho", "Oregon", "Illinois", "Washington", "Wyoming")) |>
  mutate(idx = per10k / per10k[year == 2018], .by = state_name)
p4a <- ggplot(old, aes(year, idx, colour = state_name)) + geom_line() + geom_point() +
  geom_hline(yintercept = 1, colour = "grey60") + scale_x_continuous(breaks = 2014:2025) +
  labs(x = "Snapshot (year-end file)", y = "Share of national MY<=1990 stock\n(index, 2018 = 1)", colour = NULL,
       title = "Old-age runaways come from single files: CO 2020 (reverses), WV 2023-2024 (reverses in 2025), ID 2017 (level shift), OR 2025")
camy <- sall |> filter(yip_tempo_class %in% c("Compact", "Midsize", "SUV", "Pickup"), year %in% c(2014, 2019, 2025), between(vehicle_model_year, 1970, 2005)) |>
  summarise(CA = sum(stock[state_name == "California"]), nat = sum(stock), .by = c(year, vehicle_model_year)) |>
  mutate(share = 100 * CA / nat)
p4b <- ggplot(camy, aes(vehicle_model_year, share, colour = factor(year))) + geom_line() + geom_point(size = 1) +
  geom_vline(xintercept = 1985, linetype = 2) +
  scale_colour_manual(values = c("2014" = "#2f6db5", "2019" = "#5cb85c", "2025" = "#d9534f"), name = "Snapshot") +
  labs(x = "Model year", y = "California share of national (%)",
       title = "California files hold almost no light-duty vehicles of MY1984 and older (0.2% of national, vs 22% of MY1986-1991)")
yshare <- st_my |> filter(year - vehicle_model_year >= 2, year - vehicle_model_year <= 20) |>
  summarise(stock = sum(stock), .by = c(year, state_name)) |> mutate(sh = stock / sum(stock), .by = year) |>
  filter(state_name %in% c("Texas", "Maryland", "Minnesota", "Michigan", "Pennsylvania", "New Jersey", "Oregon")) |>
  mutate(idx = sh / sh[year == 2014], .by = state_name)
p4c <- ggplot(yshare, aes(year, idx, colour = state_name)) + geom_line() + geom_point() +
  geom_hline(yintercept = 1, colour = "grey60") + scale_x_continuous(breaks = 2014:2025) +
  labs(x = "Snapshot", y = "Share of national stock aged 2-20\n(index, 2014 = 1)", colour = NULL,
       title = "Whole-curve offsets: TX low in the 2016-2017 files, up in 2019-2020; MD up 2020-2021; MN down 2022; PA, NJ down 2015")
ggsave("fig4_snapshot_jumps.png", p4a / p4b / p4c, width = 12, height = 13, dpi = 150)

# Fig 5: heatmap of whole-curve offsets (ages 2-20) and old-age offsets (28-47)
offy <- read_csv("offsets_ages2to20_by_state_pair.csv", show_col_types = FALSE) |> mutate(band = "Ages 2-20")
offo <- read_csv("offsets_ages28to47_by_state_pair.csv", show_col_types = FALSE) |> mutate(band = "Ages 28-47")
brk <- read_csv("../../data/raw/state_year_coverage_breaks.csv", show_col_types = FALSE) |>
  filter(is.na(only_with_2024_file)) |> transmute(state_name, y1 = year, brk = TRUE)
hm <- bind_rows(offy, offo) |> left_join(brk, by = join_by(state_name, y1)) |>
  mutate(v = pmax(pmin(100 * off_rel, if_else(band == "Ages 2-20", 4, 15)), if_else(band == "Ages 2-20", -4, -15)),
         ab = state.abb[match(state_name, state.name)], ab = replace_na(ab, "DC"),
         lab = paste0(y1, "/", str_sub(y1 + 1, 3, 4)))
mk_hm <- function(b, lim) ggplot(hm |> filter(band == b), aes(lab, fct_rev(ab), fill = v)) + geom_tile() +
  geom_point(data = hm |> filter(band == b, brk), shape = 4, size = 1.5) +
  scale_fill_gradient2(low = "#b2182b", mid = "white", high = "#2166ac", limits = c(-lim, lim), name = "points") +
  labs(x = NULL, y = NULL, title = paste0(b, ": state minus national, state's usual level removed"), subtitle = "x = documented coverage break") +
  theme(axis.text.y = element_text(size = 6), axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("fig5_offset_heatmap.png", mk_hm("Ages 2-20", 4) | mk_hm("Ages 28-47", 15), width = 14, height = 9, dpi = 150)
cat("figures written\n")
