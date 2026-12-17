# Analysis of the 2024Q4 -> 2025Q4 survival / migration / scrappage
# decomposition tables written by kestrel/viod_decompose.R.
#
# Run from the repository root:
#   Rscript "analysis/viod/decomp_2024Q4_2025Q4/analyze_decomp.R"
# Reads the aggregate CSVs in this folder (git-ignored, licensed Experian
# aggregates) and data/net_imports_agemix_counts.csv; writes out_*.csv summary
# tables and fig_*.png figures next to them.
#
# Notation (see viod_decompose.R):
#   resid_fine   = n2 - expected                    (make x model x MY key)
#   resid_coarse = n2 + appeared - expected_coarse  (category x MY key)
#   composition  = resid_coarse - resid_fine        (part of the coarse-key
#                  residual that national make/model survival explains)

suppressPackageStartupMessages({
  library(tidyverse); library(ggrepel); library(scales); library(broom)
})

dir <- Sys.getenv("VIOD_DECOMP_DIR", "analysis/viod/decomp_2024Q4_2025Q4")
pipeline_file <- "data/net_imports_agemix_counts.csv"
rd  <- \(f, ...) read_csv(file.path(dir, f), show_col_types = FALSE, ...)
wr  <- \(x, f) write_csv(x, file.path(dir, f))
sav <- \(p, f, w = 9, h = 6) ggsave(file.path(dir, f), p, width = w, height = h, dpi = 150, bg = "white")
hdr <- \(x) cat("\n==== ", x, " ====\n", sep = "")
show <- \(x, n = 60) print(x, n = n, width = 200)
theme_set(theme_minimal(base_size = 11))

verified <- c(`2024Q4` = 289442179, `2025Q4` = 293838699)
dbl_count_states <- c("Virginia", "Maryland", "Missouri")
states <- tibble(state_name = c(state.name, "Dist. Of Columbia"), abb = c(state.abb, "DC"))

national  <- rd("national_components.csv")
state_age <- rd("state_age.csv") |> mutate(state_name = coalesce(state_name, "(blank)"))
state_new <- rd("state_new.csv") |> mutate(state_name = coalesce(state_name, "(blank)"))
county    <- rd("county.csv", col_types = cols(state_name = "c", county_name = "c")) |>
  mutate(state_name = coalesce(state_name, "(blank)"))
zip       <- rd("zip.csv", col_types = cols(state_name = "c", zip5 = "c")) |>
  mutate(state_name = coalesce(state_name, "(blank)"))
demog     <- rd("demog_levels.csv", col_types = cols(level = "c", age_band = "c"))
totals    <- rd("totals_by_snapshot_cls.csv")

add_resid <- function(df) {
  df |> mutate(resid_fine   = n2 - expected,
               resid_coarse = n2 + appeared - expected_coarse,
               composition  = resid_coarse - resid_fine,
               pct_fine     = resid_fine / n1,
               pct_coarse   = resid_coarse / n1)
}
sum_cols <- c("n1", "expected", "expected_coarse", "n2", "appeared")

## A. checks ---------------------------------------------------------------
hdr("A. checks")
cat("Totals vs verified snapshot totals\n")
totals |>
  summarise(vehicles = sum(vehicles), .by = snapshot) |>
  mutate(verified = verified[snapshot], diff = vehicles - verified) |> show()
show(totals)

zero_sum <- bind_rows(
  state_age |> summarise(across(all_of(sum_cols), sum)) |> mutate(table = "state_age (state x age x powertrain x owner)"),
  county |> select(ends_with("_all")) |> rename_with(\(x) str_remove(x, "_all$")) |>
    summarise(across(all_of(sum_cols), sum)) |> mutate(table = "county, all used"),
  county |> select(ends_with("_a2_8")) |> rename_with(\(x) str_remove(x, "_a2_8$")) |>
    summarise(across(all_of(sum_cols), sum)) |> mutate(table = "county, ages 2-8"),
  zip |> select(ends_with("_all")) |> rename_with(\(x) str_remove(x, "_all$")) |>
    summarise(across(all_of(sum_cols), sum)) |> mutate(table = "zip, all used"),
  zip |> select(ends_with("_a2_8")) |> rename_with(\(x) str_remove(x, "_a2_8$")) |>
    summarise(across(all_of(sum_cols), sum)) |> mutate(table = "zip, ages 2-8"),
  demog |> filter(age_band != "new") |>
    summarise(across(all_of(sum_cols), sum), .by = field) |>
    mutate(table = paste("demog:", field)) |> select(-field)
) |>
  mutate(sum_resid_fine = n2 - expected, sum_resid_coarse = n2 + appeared - expected_coarse) |>
  select(table, n1, n2, appeared, sum_resid_fine, sum_resid_coarse)
show(zero_sum)
wr(zero_sum, "out_checks_zero_sum.csv")
cat("rows: state_age", nrow(state_age), " county", nrow(county), " zip", nrow(zip),
    " demog", nrow(demog), "\n")

## B. national components and survival by age ------------------------------------
hdr("B. national components")
show(national)

nat_age <- state_age |>
  summarise(across(all_of(sum_cols), sum), .by = age) |>
  mutate(survival = n2 / n1, hazard = 1 - survival) |>
  arrange(age)
wr(nat_age, "out_national_by_age.csv")
show(nat_age |> select(age, n1, n2, survival, hazard))

nat_pt_owner <- state_age |>
  summarise(across(all_of(sum_cols), sum), .by = c(powertrain, owner_type)) |>
  add_resid() |> arrange(powertrain, owner_type)
cat("\nNational net transfers by powertrain x owner type (all used ages)\n")
show(nat_pt_owner |> select(powertrain, owner_type, n1, n2, resid_fine, pct_fine, resid_coarse, pct_coarse))

## C. state residuals ----------------------------------------------------------------
hdr("C. state residuals: fine vs coarse key")
state_res <- bind_rows(
  `2-8`      = state_age |> filter(between(age, 2, 8)) |> summarise(across(all_of(sum_cols), sum), .by = state_name),
  `all used` = state_age |> summarise(across(all_of(sum_cols), sum), .by = state_name),
  .id = "age_set") |>
  add_resid() |>
  left_join(states, by = join_by(state_name)) |>
  arrange(age_set, resid_fine)
wr(state_res, "out_state_residuals.csv")

real_states <- state_res |> filter(state_name != "(blank)")
for (a in c("2-8", "all used")) {
  d <- real_states |> filter(age_set == a)
  cat("\n-- ages", a, ": largest net exporters (fine key) --\n")
  d |> slice_min(resid_fine, n = 10) |>
    select(state_name, n1, resid_fine, pct_fine, resid_coarse, pct_coarse, composition) |> show()
  cat("-- ages", a, ": largest net importers (fine key) --\n")
  d |> slice_max(resid_fine, n = 10) |>
    select(state_name, n1, resid_fine, pct_fine, resid_coarse, pct_coarse, composition) |> show()
  cat("-- ages", a, ": largest percent residuals (fine key) --\n")
  bind_rows(d |> slice_min(pct_fine, n = 6), d |> slice_max(pct_fine, n = 6)) |>
    select(state_name, n1, resid_fine, pct_fine, pct_coarse) |> show()
  cat("-- ages", a, ": largest composition effects (coarse minus fine) --\n")
  d |> slice_max(abs(composition), n = 10) |>
    select(state_name, n1, resid_fine, resid_coarse, composition, pct_fine, pct_coarse) |> show()
}

key_effect <- real_states |>
  summarise(
    cor_counts          = cor(resid_fine, resid_coarse),
    cor_pct             = cor(pct_fine, pct_coarse),
    half_abs_fine       = sum(abs(resid_fine)) / 2,
    half_abs_coarse     = sum(abs(resid_coarse)) / 2,
    half_abs_composition = sum(abs(composition)) / 2,
    sd_pct_fine         = sd(pct_fine),
    sd_pct_coarse       = sd(pct_coarse),
    sign_flips          = sum(sign(resid_fine) != sign(resid_coarse)),
    max_abs_pct_change  = max(abs(pct_coarse - pct_fine)),
    .by = age_set)
cat("\nHow much the make/model key changes the state picture\n"); show(key_effect)
wr(key_effect, "out_key_effect.csv")

## D. comparison with the existing class x age pipeline --------------------------------
hdr("D. coarse-key ages 2-8 vs existing pipeline (2024/25 age-mix counts)")
pipe <- read_csv(pipeline_file, show_col_types = FALSE) |>
  filter(year == 2024) |>
  mutate(state_name = if_else(statename == "District of Columbia", "Dist. Of Columbia", statename)) |>
  summarise(pipeline = sum(count_agemix), .by = state_name)

cmp <- real_states |>
  filter(age_set == "2-8") |>
  select(state_name, abb, n1, resid_fine, resid_coarse) |>
  full_join(pipe, by = join_by(state_name)) |>
  mutate(diff = resid_coarse - pipeline, flagged = state_name %in% dbl_count_states)
wr(cmp, "out_pipeline_comparison.csv")
cat("states matched:", sum(!is.na(cmp$pipeline) & !is.na(cmp$resid_coarse)),
    " unmatched:", sum(is.na(cmp$pipeline) | is.na(cmp$resid_coarse)), "\n")
cmp <- cmp |> filter(!is.na(pipeline), !is.na(resid_coarse))
cor_tbl <- bind_rows(
  cmp |> summarise(set = "all states", n = n(),
                   pearson_coarse = cor(resid_coarse, pipeline),
                   spearman_coarse = cor(resid_coarse, pipeline, method = "spearman"),
                   pearson_fine = cor(resid_fine, pipeline),
                   slope_coarse = coef(lm(resid_coarse ~ pipeline))[2],
                   sum_pipeline = sum(pipeline), sum_coarse = sum(resid_coarse)),
  cmp |> filter(!flagged) |>
    summarise(set = "excl. VA, MD, MO", n = n(),
              pearson_coarse = cor(resid_coarse, pipeline),
              spearman_coarse = cor(resid_coarse, pipeline, method = "spearman"),
              pearson_fine = cor(resid_fine, pipeline),
              slope_coarse = coef(lm(resid_coarse ~ pipeline))[2],
              sum_pipeline = sum(pipeline), sum_coarse = sum(resid_coarse)))
show(cor_tbl)
wr(cor_tbl, "out_pipeline_correlation.csv")
cat("largest disagreements (coarse residual minus pipeline)\n")
cmp |> slice_max(abs(diff), n = 12) |> select(state_name, n1, resid_coarse, pipeline, diff, flagged) |> show()

## E. scale of net redistribution by geography ---------------------------------------
hdr("E. net redistribution scale: state / county / zip")
# Half the sum of absolute residuals = vehicles that must net-move between
# units. noise_floor is what binomial scrappage alone would produce (each
# vehicle surviving independently at its unit's expected rate): it matters for
# zips and small counties, not for states.
long_geo <- function(df, keys) {
  df |>
    pivot_longer(-all_of(keys), names_to = c(".value", "age_set"),
                 names_pattern = "(.*)_(all|a2_8)$") |>
    mutate(age_set = if_else(age_set == "all", "all used", "2-8"))
}
county_l <- long_geo(county, c("state_name", "county_name"))
zip_l    <- long_geo(zip, c("state_name", "zip5"))
state_l  <- county_l |> summarise(across(all_of(sum_cols), sum), .by = c(state_name, age_set))

redistribution <- bind_rows(state = state_l, county = county_l, zip = zip_l, .id = "level") |>
  add_resid() |>
  mutate(noise_sd = sqrt(pmax(expected * (1 - expected / pmax(n1, 1)), 0))) |>
  summarise(units = n(), stock_n1 = sum(n1),
            half_abs_fine = sum(abs(resid_fine)) / 2,
            half_abs_coarse = sum(abs(resid_coarse)) / 2,
            noise_floor = sum(noise_sd * sqrt(2 / pi)) / 2,
            .by = c(age_set, level)) |>
  mutate(pct_fine = half_abs_fine / stock_n1, pct_coarse = half_abs_coarse / stock_n1,
         pct_noise = noise_floor / stock_n1,
         level = factor(level, c("state", "county", "zip"))) |>
  arrange(age_set, level)
show(redistribution)
wr(redistribution, "out_redistribution_scale.csv")

# within-state net movement: county and zip residuals after removing each
# unit's share of its state's residual rate
within_state <- bind_rows(county = county_l, zip = zip_l, .id = "level") |>
  add_resid() |>
  mutate(state_rate = sum(resid_fine) / sum(n1), .by = c(level, age_set, state_name)) |>
  mutate(within = resid_fine - state_rate * n1) |>
  summarise(half_abs_within = sum(abs(within)) / 2, stock_n1 = sum(n1), .by = c(age_set, level)) |>
  mutate(pct_within = half_abs_within / stock_n1)
cat("\nWithin-state net movement (unit residual minus its state's rate x unit stock)\n")
show(within_state)
wr(within_state, "out_within_state.csv")

cat("\nLargest county net flows, ages 2-8 (fine key)\n")
c28 <- county_l |> filter(age_set == "2-8", n1 >= 20000) |> add_resid()
bind_rows(c28 |> slice_min(resid_fine, n = 12), c28 |> slice_max(resid_fine, n = 12)) |>
  select(state_name, county_name, n1, resid_fine, pct_fine, pct_coarse) |> show()

## F. migration vs scrappage: residual rate by age ------------------------------------
hdr("F. age-profile fit: residual_rate[age] = m + d * national_hazard[age]")
prof <- state_age |>
  filter(state_name != "(blank)", between(age, 1, 25)) |>
  summarise(across(all_of(sum_cols), sum), .by = c(state_name, age)) |>
  add_resid() |>
  left_join(nat_age |> select(age, hazard), by = join_by(age))
wr(prof |> select(state_name, age, n1, hazard, pct_fine, pct_coarse), "out_state_age_profile.csv")

fit_one <- function(dat, y, ages) {
  dat <- dat |> filter(between(age, ages[1], ages[2]))
  f <- lm(reformulate("hazard", y), data = dat, weights = n1)
  co <- tidy(f)
  # stock-weighted RMS of the residual rate (about zero), and of what the
  # fitted line leaves unexplained
  rms_rate        <- sqrt(weighted.mean(dat[[y]]^2, dat$n1))
  rms_unexplained <- sqrt(weighted.mean(resid(f)^2, dat$n1))
  tibble(m = co$estimate[1], m_se = co$std.error[1],
         d = co$estimate[2], d_se = co$std.error[2],
         r2 = summary(f)$r.squared,
         rms_rate = rms_rate, rms_unexplained = rms_unexplained)
}
specs <- tribble(~spec, ~y, ~lo, ~hi,
                 "fine, ages 1-25",   "pct_fine",   1, 25,
                 "fine, ages 2-25",   "pct_fine",   2, 25,
                 "fine, ages 1-12",   "pct_fine",   1, 12,
                 "fine, ages 9-25",   "pct_fine",   9, 25,
                 "coarse, ages 1-25", "pct_coarse", 1, 25)
fits <- pmap(specs, \(spec, y, lo, hi) {
  prof |> nest(.by = state_name) |>
    mutate(res = map(data, \(d) fit_one(d, y, c(lo, hi)))) |>
    select(-data) |> unnest(res) |> mutate(spec = spec, .before = 1)
}) |> list_rbind()

main_fit <- fits |>
  filter(spec == "fine, ages 1-25") |>
  left_join(real_states |> filter(age_set == "2-8") |> select(state_name, abb, n1_2_8 = n1, resid_2_8 = resid_fine),
            by = join_by(state_name)) |>
  left_join(prof |> filter(between(age, 2, 8)) |>
              summarise(haz_stock_2_8 = sum(n1 * hazard), .by = state_name), by = join_by(state_name)) |>
  mutate(scrappage_excess = -d,                 # +0.10 = scraps 10% faster than national
         migration_2_8 = m * n1_2_8,            # age-invariant part, ages 2-8
         scrappage_2_8 = d * haz_stock_2_8,     # hazard-proportional part, ages 2-8
         m_t = m / m_se, d_t = d / d_se)
wr(fits, "out_age_profile_fits_all_specs.csv")
wr(main_fit, "out_age_profile_fit.csv")

cat("fine key, ages 1-25, weighted by stock; sorted by m\n")
main_fit |> arrange(m) |>
  select(state_name, m, m_se, d, d_se, r2, rms_rate, rms_unexplained, resid_2_8, migration_2_8, scrappage_2_8) |> show()

fit_summary <- fits |>
  summarise(median_r2 = median(r2), share_r2_over_half = mean(r2 > 0.5),
            sd_m = sd(m), median_m_se = median(m_se),
            sd_d = sd(d), median_d_se = median(d_se),
            m_signif = mean(abs(m / m_se) > 2), d_signif = mean(abs(d / d_se) > 2),
            cor_m_d = cor(m, d), .by = spec)
cat("\nFit quality by specification\n"); show(fit_summary)
cat("states with d < 0 (scrap faster than national), fine key ages 1-25:",
    sum(main_fit$d < 0), "of", nrow(main_fit), "\n")
wr(fit_summary, "out_age_profile_fit_summary.csv")

spec_wide <- fits |> select(spec, state_name, m, d) |>
  pivot_wider(names_from = spec, values_from = c(m, d))
cat("\nStability of m and d across specifications (correlation across states)\n")
cat("m: 1-25 vs 2-25 ", cor(spec_wide$`m_fine, ages 1-25`, spec_wide$`m_fine, ages 2-25`),
    "| 1-25 vs 1-12 ", cor(spec_wide$`m_fine, ages 1-25`, spec_wide$`m_fine, ages 1-12`),
    "| 1-12 vs 9-25 ", cor(spec_wide$`m_fine, ages 1-12`, spec_wide$`m_fine, ages 9-25`),
    "| fine vs coarse ", cor(spec_wide$`m_fine, ages 1-25`, spec_wide$`m_coarse, ages 1-25`), "\n")
cat("d: 1-25 vs 2-25 ", cor(spec_wide$`d_fine, ages 1-25`, spec_wide$`d_fine, ages 2-25`),
    "| 1-25 vs 1-12 ", cor(spec_wide$`d_fine, ages 1-25`, spec_wide$`d_fine, ages 1-12`),
    "| 1-12 vs 9-25 ", cor(spec_wide$`d_fine, ages 1-12`, spec_wide$`d_fine, ages 9-25`),
    "| fine vs coarse ", cor(spec_wide$`d_fine, ages 1-25`, spec_wide$`d_coarse, ages 1-25`), "\n")
cat("m x stock(2-8) vs actual fine residual, ages 2-8: cor =",
    cor(main_fit$migration_2_8, main_fit$resid_2_8),
    " | sum|scrappage part| / sum|residual| =",
    sum(abs(main_fit$scrappage_2_8)) / sum(abs(main_fit$resid_2_8)), "\n")

# residual rate at young ages (2-4), where scrappage is small, vs old (16-25)
young_old <- prof |>
  mutate(grp = case_when(between(age, 2, 4) ~ "young_2_4", between(age, 16, 25) ~ "old_16_25")) |>
  filter(!is.na(grp)) |>
  summarise(rate = sum(resid_fine) / sum(n1), .by = c(state_name, grp)) |>
  pivot_wider(names_from = grp, values_from = rate)
cat("correlation across states of residual rate at ages 2-4 with ages 16-25:",
    cor(young_old$young_2_4, young_old$old_16_25), "\n")
wr(young_old, "out_state_young_vs_old_rate.csv")

# Is a state's 2024/25 profile unusual for that state? Pooled survival in the
# existing pipeline's earlier year pairs (Car + SUV + Pickup), young and old.
hist_file <- "data/pipeline_state_survival_14to25.csv"
if (file.exists(hist_file)) {
  watch <- c("California", "Rhode Island", "New York", "Oklahoma", "Maine", "Florida")
  hist_surv <- read_csv(hist_file, show_col_types = FALSE) |>
    mutate(ages = case_when(between(Age1, 2, 8) ~ "2-8", between(Age1, 15, 22) ~ "15-22")) |>
    filter(!is.na(ages)) |>
    mutate(grp = if_else(state_name %in% watch, state_name, "all other states")) |>
    summarise(CY1 = sum(CY1, na.rm = TRUE), CY2 = sum(CY2, na.rm = TRUE), .by = c(ages, year_pair, grp)) |>
    mutate(survival = CY2 / CY1)
  wr(hist_surv, "out_pipeline_history_selected_states.csv")
  cat("\nExisting pipeline, pooled one-year survival by year pair (context for 2024/25)\n")
  hist_surv |> mutate(survival = round(survival, 3)) |>
    select(ages, year_pair, grp, survival) |>
    pivot_wider(names_from = grp, values_from = survival) |>
    arrange(ages, year_pair) |> show()
}

## G. owner type and powertrain by state -----------------------------------------------
hdr("G. state residuals by owner type and powertrain (fine key, all used ages)")
state_owner <- bind_rows(
  `1-3`      = state_age |> filter(between(age, 1, 3)),
  `2-8`      = state_age |> filter(between(age, 2, 8)),
  `all used` = state_age, .id = "age_set") |>
  filter(state_name != "(blank)") |>
  summarise(across(all_of(sum_cols), sum), .by = c(age_set, state_name, owner_type)) |>
  add_resid()
wr(state_owner, "out_state_owner_type.csv")
cat("org-or-fleet, all used ages: largest net losses / gains\n")
so <- state_owner |> filter(owner_type == "org_or_fleet", age_set == "all used")
bind_rows(so |> slice_min(resid_fine, n = 8), so |> slice_max(resid_fine, n = 5)) |>
  select(state_name, n1, resid_fine, pct_fine) |> show()

# a state's residual is the sum of its two owner-type residuals: how much of
# each state's net flow sits in org/fleet stock (rental and lease returns)
state_owner_wide <- state_owner |>
  select(age_set, state_name, owner_type, n1, resid_fine) |>
  pivot_wider(names_from = owner_type, values_from = c(n1, resid_fine)) |>
  mutate(fleet_share = n1_org_or_fleet / (n1_org_or_fleet + n1_individual_nonfleet),
         resid_total = resid_fine_org_or_fleet + resid_fine_individual_nonfleet,
         pct_total   = resid_total / (n1_org_or_fleet + n1_individual_nonfleet))
wr(state_owner_wide, "out_state_owner_type_wide.csv")
cat("\nages 2-8: state residual split by owner type, ten largest exporters and importers\n")
sw <- state_owner_wide |> filter(age_set == "2-8")
bind_rows(sw |> slice_min(resid_total, n = 10), sw |> slice_max(resid_total, n = 10)) |>
  select(state_name, fleet_share, resid_fine_individual_nonfleet, resid_fine_org_or_fleet, resid_total) |> show()
cat("\ncorrelation across states of org/fleet share of stock with the state's residual rate\n")
state_owner_wide |> summarise(cor = cor(fleet_share, pct_total), .by = age_set) |> show()

# new model years: a state's share of national registrations at each snapshot.
# A share that falls as the model year ages marks first registration in one
# state (fleets) followed by sale elsewhere.
new_share <- state_new |>
  filter(model_year %in% 2024:2026) |>
  mutate(share1 = n1 / sum(n1), share2 = n2 / sum(n2), .by = model_year) |>
  mutate(growth = n2 / n1)
wr(new_share, "out_state_new_shares.csv")
cat("\nnew model years: states whose share of MY2025 registrations moved most (points)\n")
new_share |> filter(model_year == 2025, state_name != "(blank)") |>
  slice_max(abs(share2 - share1), n = 8) |>
  select(state_name, n1, n2, share1, share2) |> show()

owner_age <- state_age |>
  summarise(across(all_of(sum_cols), sum), .by = c(owner_type, age)) |> add_resid()
cat("\nNational net transfer between owner types by age (fine key)\n")
owner_age |> filter(owner_type == "org_or_fleet", age <= 12) |>
  select(age, n1, resid_fine, pct_fine) |> show()

state_pt <- state_age |>
  filter(state_name != "(blank)") |>
  summarise(across(all_of(sum_cols), sum), .by = c(state_name, powertrain)) |>
  add_resid()
wr(state_pt, "out_state_powertrain.csv")
cat("\nBEV: largest state net exporters / importers (used, fine key)\n")
bev <- state_pt |> filter(powertrain == "BEV")
bind_rows(bev |> slice_min(resid_fine, n = 6), bev |> slice_max(resid_fine, n = 6)) |>
  select(state_name, n1, resid_fine, pct_fine) |> show()

## H. demographic net transfers ----------------------------------------------------------
hdr("H. demographic net transfers")
status_levels <- c("(NA)", "Unmatched", "Unknown", "No Group")   # match / coding status, not owner traits
N1 <- sum(totals$vehicles[totals$snapshot == "2024Q4"]); N2 <- sum(totals$vehicles[totals$snapshot == "2025Q4"])

demog_used <- demog |> filter(age_band != "new") |> add_resid()
wr(demog_used, "out_demog_by_band.csv")

# each level: used-vehicle residual (all ages) next to its overall share shift
demog_level <- demog |>
  mutate(across(c(expected, expected_coarse, appeared), \(x) coalesce(x, 0))) |>
  summarise(stock1 = sum(n1), stock2 = sum(n2 + appeared),
            n1_used = sum(n1[age_band != "new"]),
            resid_fine = sum((n2 - expected)[age_band != "new"]),
            new_net = sum((n2 - n1)[age_band == "new"]),
            .by = c(field, level)) |>
  mutate(share1 = stock1 / N1, share2 = stock2 / N2, share_shift = share2 - share1,
         shift_vehicles = stock2 - stock1 * N2 / N1,     # change beyond proportional growth
         resid_pct = resid_fine / n1_used,
         status = level %in% status_levels) |>
  arrange(field, resid_fine)
wr(demog_level, "out_demog_levels_summary.csv")
show(demog_level |> select(field, level, n1_used, resid_fine, resid_pct, share1, share2, shift_vehicles), n = 200)

# per field: gross net transfer, the part that is flow between coding-status
# levels and substantive levels, and what is left among substantive levels
# once that flow is spread over them in proportion to their stock
demog_field <- demog_level |>
  mutate(status_net = sum(resid_fine[status]), sub_n1 = sum(n1_used[!status]), .by = field) |>
  mutate(alloc = if_else(status, 0, -status_net * n1_used / sub_n1),
         resid_net_of_status = if_else(status, 0, resid_fine - alloc)) |>
  summarise(used_stock = sum(n1_used),
            half_abs = sum(abs(resid_fine)) / 2,
            status_net_flow = first(status_net),
            half_abs_substantive = sum(abs(resid_net_of_status)) / 2,
            half_abs_share_shift = sum(abs(shift_vehicles)) / 2,
            cor_resid_shift = cor(resid_fine, shift_vehicles),
            .by = field) |>
  mutate(pct_transfer = half_abs / used_stock,
         pct_status_flow = abs(status_net_flow) / used_stock,
         pct_substantive = half_abs_substantive / used_stock,
         used_resid_over_share_shift = half_abs / half_abs_share_shift) |>
  arrange(desc(pct_transfer))
cat("\nBy field: net transfer among used vehicles (half sum |residual|), all used ages\n")
show(demog_field)
wr(demog_field, "out_demog_field_summary.csv")

demog_band_field <- demog_used |>
  summarise(half_abs = sum(abs(resid_fine)) / 2, n1 = sum(n1), .by = c(field, age_band)) |>
  mutate(pct = half_abs / n1) |>
  select(-half_abs, -n1) |>
  pivot_wider(names_from = age_band, values_from = pct)
cat("\nNet transfer rate (half sum |residual| / stock) by field and age band\n")
show(demog_band_field)
wr(demog_band_field, "out_demog_field_by_band.csv")

## I. figures ----------------------------------------------------------------------------
hdr("I. figures")
lab_k <- label_number(scale = 1e-3, suffix = "k", big.mark = ",")

# 1. state residual rates, fine vs coarse
p1 <- real_states |>
  ggplot(aes(pct_coarse, pct_fine, label = abb)) +
  geom_abline(colour = "grey60", linetype = 2) + geom_hline(yintercept = 0, colour = "grey80") +
  geom_vline(xintercept = 0, colour = "grey80") +
  geom_point(aes(size = n1), colour = "#2b6cb0", alpha = 0.6) +
  geom_text_repel(size = 2.8, max.overlaps = 30) +
  facet_wrap(~age_set, labeller = as_labeller(\(x) paste("ages", x)), scales = "free") +
  scale_x_continuous(labels = label_percent(0.1)) + scale_y_continuous(labels = label_percent(0.1)) +
  scale_size_area(labels = label_number(scale = 1e-6, suffix = "M"), max_size = 8) +
  labs(title = "State net residual, 2024Q4 to 2025Q4: make/model key vs class x model-year key",
       subtitle = "Residual = actual survivors minus national-survival expectation, as % of the state's 2024Q4 stock. Dashed line: equal.",
       x = "coarse key (category x model year)", y = "fine key (make x model x model year)", size = "2024Q4 stock")
sav(p1, "fig_state_resid_fine_vs_coarse.png", 12, 6.5)

# 2. ranked state residuals, ages 2-8
p2 <- real_states |>
  filter(age_set == "2-8") |>
  select(abb, fine = resid_fine, coarse = resid_coarse) |>
  mutate(abb = fct_reorder(abb, fine)) |>
  pivot_longer(c(fine, coarse), names_to = "key", values_to = "resid") |>
  ggplot(aes(resid, abb, colour = key)) +
  geom_vline(xintercept = 0, colour = "grey70") +
  geom_line(aes(group = abb), colour = "grey75") + geom_point(size = 1.8) +
  scale_x_continuous(labels = lab_k) +
  scale_colour_manual(values = c(fine = "#2b6cb0", coarse = "#dd6b20")) +
  labs(title = "State net flows of age 2-8 vehicles, 2024Q4 to 2025Q4",
       subtitle = "Vehicles relative to national-survival expectation (positive = net importer)",
       x = "net vehicles", y = NULL, colour = "cohort key")
sav(p2, "fig_state_resid_ranked_2to8.png", 8, 9.5)

# 3. comparison with the existing pipeline
p3 <- cmp |>
  filter(!is.na(pipeline), !is.na(resid_coarse)) |>
  ggplot(aes(pipeline, resid_coarse, label = abb, colour = flagged)) +
  geom_abline(colour = "grey60", linetype = 2) +
  geom_point() + geom_text_repel(size = 2.8, max.overlaps = 30, show.legend = FALSE) +
  scale_x_continuous(labels = lab_k) + scale_y_continuous(labels = lab_k) +
  scale_colour_manual(values = c(`FALSE` = "#2b6cb0", `TRUE` = "#c53030"),
                      labels = c("other states", "VA, MD, MO (double-counted counties in pipeline inputs)")) +
  labs(title = "Ages 2-8 net flows: zip-level snapshots (coarse key) vs existing class x age pipeline, 2024/25",
       x = "existing pipeline: count_agemix, Car + SUV + Pickup", y = "this decomposition: coarse-key residual",
       colour = NULL) +
  theme(legend.position = "bottom")
sav(p3, "fig_pipeline_comparison.png", 9, 7)

# 4. redistribution scale
p4 <- redistribution |>
  select(age_set, level, `net redistribution (fine key)` = pct_fine,
         `binomial-scrappage noise floor` = pct_noise) |>
  pivot_longer(-c(age_set, level)) |>
  ggplot(aes(level, value, fill = name)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = percent(value, 0.01)), position = position_dodge(0.9), vjust = -0.3, size = 3) +
  facet_wrap(~age_set, labeller = as_labeller(\(x) paste("ages", x))) +
  scale_y_continuous(labels = label_percent(0.1), expand = expansion(c(0, 0.1))) +
  scale_fill_manual(values = c("grey70", "#2b6cb0")) +
  labs(title = "Scale of net redistribution by geographic resolution, 2024Q4 to 2025Q4",
       subtitle = "Half the sum of absolute residuals across units, as % of the used stock",
       x = NULL, y = NULL, fill = NULL) +
  theme(legend.position = "bottom")
sav(p4, "fig_redistribution_scale.png", 9, 5.5)

# 5. residual rate by age with the fitted line, selected states
sel <- main_fit |> slice_max(n1_2_8, n = 8) |> pull(state_name)
sel <- union(sel, main_fit |> slice_max(abs(m), n = 6) |> pull(state_name))
sel <- union(sel, main_fit |> slice_max(abs(d), n = 4) |> pull(state_name))
p5 <- prof |>
  filter(state_name %in% sel) |>
  left_join(main_fit |> select(state_name, m, d), by = join_by(state_name)) |>
  mutate(fitted = m + d * hazard,
         lab = sprintf("%s  (m %+.2f%%, d %+.2f)", state_name, 100 * m, d)) |>
  ggplot(aes(age)) +
  geom_hline(yintercept = 0, colour = "grey70") +
  geom_line(aes(y = fitted), colour = "#dd6b20", linewidth = 0.8) +
  geom_point(aes(y = pct_fine), colour = "#2b6cb0", size = 1) +
  facet_wrap(~lab, scales = "free_y", ncol = 4) +
  scale_y_continuous(labels = label_percent(0.1)) +
  labs(title = "State residual rate by vehicle age, with the fit m + d x national hazard",
       subtitle = "Points: (actual - expected) / stock, fine key. Line: stock-weighted fit over ages 1-25.",
       x = "age at 2024Q4 (2024 - model year)", y = "residual rate")
sav(p5, "fig_state_age_profiles.png", 14, 10)

# 6. m vs scrappage excess
p6 <- main_fit |>
  filter(state_name != "Oklahoma") |>   # m -23%, -d -281%: fleet de-registrations, off the scale
  ggplot(aes(m, scrappage_excess, label = abb)) +
  geom_hline(yintercept = 0, colour = "grey75") + geom_vline(xintercept = 0, colour = "grey75") +
  geom_linerange(aes(ymin = scrappage_excess - 2 * d_se, ymax = scrappage_excess + 2 * d_se), colour = "grey70") +
  geom_linerange(aes(xmin = m - 2 * m_se, xmax = m + 2 * m_se), colour = "grey70") +
  geom_point(colour = "#2b6cb0") + geom_text_repel(size = 2.8, max.overlaps = 30) +
  scale_x_continuous(labels = label_percent(0.1)) + scale_y_continuous(labels = label_percent(1)) +
  labs(title = "Age-profile fit by state: age-invariant net migration rate (m) vs relative scrappage excess (-d)",
       subtitle = "Fine key, ages 1-25, stock-weighted. Bars: +/- 2 standard errors. Oklahoma (fleet de-registrations) is off the scale and not shown.",
       x = "m: net migration rate per year (share of stock)",
       y = "-d: scrappage hazard relative to national (+10% = scraps 10% faster)")
sav(p6, "fig_migration_vs_scrappage_fit.png", 10, 7.5)

# 7. demographic net transfers by level and age band
plot_fields <- c("age_generation", "household_income", "ethnicity", "dwelling_type", "owner_type", "presence_of_children")
p7 <- demog_used |>
  filter(field %in% plot_fields) |>
  mutate(age_band = factor(age_band, c("1", "2-8", "9-15", "16+")),
         level = str_trunc(level, 28)) |>
  ggplot(aes(pct_fine, level, fill = age_band)) +
  geom_vline(xintercept = 0, colour = "grey60") +
  geom_col(position = position_dodge(0.8), width = 0.8) +
  facet_wrap(~field, scales = "free", ncol = 2) +
  scale_x_continuous(labels = label_percent(1)) +
  scale_fill_viridis_d(end = 0.9) +
  labs(title = "Net transfers of used vehicles between owner groups, 2024Q4 to 2025Q4",
       subtitle = "Residual as % of the level's 2024Q4 stock, by vehicle age band. Mixes real transfers with Experian's refreshed demographic append.",
       x = "net gain (+) or loss (-), % of level's stock", y = NULL, fill = "age band")
sav(p7, "fig_demog_net_transfers.png", 13, 12)

# 8. used-vehicle residual vs overall share shift by level
p8 <- demog_level |>
  filter(field != "owner_type") |>
  ggplot(aes(shift_vehicles, resid_fine, colour = status)) +
  geom_abline(colour = "grey60", linetype = 2) +
  geom_hline(yintercept = 0, colour = "grey80") + geom_vline(xintercept = 0, colour = "grey80") +
  geom_point() +
  geom_text_repel(aes(label = str_trunc(level, 18)), size = 2.4, max.overlaps = 12, show.legend = FALSE) +
  facet_wrap(~field, scales = "free", ncol = 4) +
  scale_x_continuous(labels = label_number(scale = 1e-6, suffix = "M")) +
  scale_y_continuous(labels = label_number(scale = 1e-6, suffix = "M")) +
  scale_colour_manual(values = c(`FALSE` = "#2b6cb0", `TRUE` = "#c53030"),
                      labels = c("substantive level", "coding / match status level")) +
  labs(title = "Demographic levels: used-vehicle net transfer vs the level's overall shift in fleet share",
       subtitle = "x: change in the level's vehicles beyond proportional fleet growth (all model years). y: residual among used vehicles. On the dashed line the whole shift happened in the used fleet.",
       x = "overall shift (vehicles)", y = "used-vehicle residual (vehicles)", colour = NULL) +
  theme(legend.position = "bottom")
sav(p8, "fig_demog_resid_vs_share_shift.png", 15, 9)

cat("done\n")
