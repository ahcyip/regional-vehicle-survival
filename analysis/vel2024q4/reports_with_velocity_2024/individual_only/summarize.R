# Summary of the individual-only vs all-owner comparison (reads state_table_all_vs_individual.csv)
# Run from this folder: Rscript summarize.R
suppressPackageStartupMessages(library(tidyverse))
t <- read_csv("state_table_all_vs_individual.csv", show_col_types = FALSE)
print(count(t, VehicleClass, window))
ldv <- t |> filter(VehicleClass == "LDV", window == "all_pairs") |>
  mutate(across(c(rate_mean_all, rate_mean_indiv, rate_sd_all, rate_sd_indiv, org_share_age1to5), \(x) round(100 * x, 2)),
         across(c(rms_log_ratio_2to8_all, rms_log_ratio_2to8_indiv), \(x) round(100 * x, 2)),
         dev_shrink = rms_log_ratio_2to8_all - rms_log_ratio_2to8_indiv)
cat("--- LDV, all year-pairs: states whose ages 2-8 curve moves closest to national with individual-only data\n")
ldv |> arrange(desc(dev_shrink)) |>
  select(state_name, org_share_age1to5, rate_mean_all, rate_mean_indiv, rate_sd_all, rate_sd_indiv,
         rms_log_ratio_2to8_all, rms_log_ratio_2to8_indiv, dev_shrink, sign_flip) |> print(n = 15, width = 200)
cat("--- states that barely change (smallest absolute change in mean rate)\n")
ldv |> mutate(abs_change = abs(rate_mean_indiv - rate_mean_all)) |> arrange(abs_change) |>
  select(state_name, org_share_age1to5, rate_mean_all, rate_mean_indiv, abs_change) |> print(n = 12)
cat("--- big exporters and importers: all vs individual mean rate (%/yr)\n")
ldv |> filter(state_name %in% c("New York", "New Jersey", "Florida", "California", "Massachusetts", "Illinois",
                                "Tennessee", "Indiana", "Utah", "Kentucky", "Washington", "Texas", "Delaware", "Oklahoma",
                                "Rhode Island", "Arkansas", "Michigan", "Georgia")) |>
  select(state_name, org_share_age1to5, rate_mean_all, rate_mean_indiv, rate_sd_all, rate_sd_indiv, sign_flip) |>
  arrange(rate_mean_all) |> print(n = 20)
cat("--- sign flips, LDV and by class\n")
t |> filter(window == "all_pairs", sign_flip) |> select(VehicleClass, state_name, rate_mean_all, rate_mean_indiv) |>
  mutate(across(starts_with("rate"), \(x) round(100 * x, 2))) |> print(n = 30)
cat("--- correlation of rate change with org share at ages 1-5\n")
print(cor(ldv$org_share_age1to5, ldv$rate_mean_indiv - ldv$rate_mean_all))
cat("--- volatility: states whose year-to-year sd falls most\n")
ldv |> mutate(sd_drop = rate_sd_all - rate_sd_indiv) |> arrange(desc(sd_drop)) |>
  select(state_name, rate_sd_all, rate_sd_indiv, sd_drop) |> print(n = 10)
cat("--- national: how many states see sd rise vs fall\n")
print(table(ldv$rate_sd_indiv > ldv$rate_sd_all))
